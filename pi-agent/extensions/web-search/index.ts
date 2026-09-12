/**
 * Web Search extension for pi.
 *
 * Provides a `web_search` tool adapted from oh-my-pi's unified web search
 * tool. It walks a provider chain (API-key providers first when configured,
 * then the credential-free DuckDuckGo/Mojeek scrapers), understands
 * Google-style query operators, and formats results for LLM consumption.
 *
 * Configure optional API-key providers with environment variables:
 *   BRAVE_API_KEY, TAVILY_API_KEY, EXA_API_KEY, JINA_API_KEY, KAGI_API_KEY,
 *   SEARXNG_ENDPOINT (+ optional SEARXNG_TOKEN / SEARXNG_BASIC_USERNAME+PASSWORD)
 *
 * Force a provider with PI_WEB_SEARCH_PROVIDER, or reorder with
 * PI_WEB_SEARCH_ORDER (comma-separated provider ids).
 */

import type { ExtensionAPI } from "@earendil-works/pi-coding-agent";
import { StringEnum } from "@earendil-works/pi-ai";
import { Text } from "@earendil-works/pi-tui";
import { Type } from "typebox";
import { formatForLLM, hasRenderableContent } from "./format.ts";
import {
	type SearchProviderId,
	type SearchResponse,
	getProviderLabel,
	isProviderId,
	PROVIDER_ORDER,
	runSearch,
} from "./providers.ts";
import { applyQueryConstraints, formatQuery, parseSearchQuery } from "./query.ts";

const TOOL_DESCRIPTION = `Web search: current information beyond your knowledge cutoff.

INSTRUCTIONS:
- Prefer primary sources (papers, official docs); corroborate key claims with multiple sources.
- Always link cited sources ([n] markers map to the numbered URLs in the output).
- Do NOT use for programmatically accessible content or known URLs (GitHub repos/issues, known arXiv papers, Wikipedia pages, official docs) — read the URL directly instead.
- "query" supports Google-style operators across providers: "exact phrase", -term, OR, site:, -site:, after:/before: (YYYY-MM-DD), inurl:, intitle:, filetype:. Constraints that match nothing are relaxed and reported rather than returning zero results.`;

interface SearchDetails {
	response: SearchResponse;
	error?: string;
	notes?: string[];
}

const SEARCH_PARAMS = Type.Object({
	query: Type.String({
		description:
			'Search query. Supports Google-style operators: "exact phrase", -term, OR, site:host, -site:host, after:YYYY-MM-DD, before:YYYY-MM-DD, inurl:, intitle:, filetype:.',
	}),
	recency: Type.Optional(
		StringEnum(["day", "week", "month", "year"] as const, {
			description: "Restrict results to this recent time window.",
		}),
	),
	limit: Type.Optional(Type.Number({ description: "Maximum number of results to return (1-20).", minimum: 1, maximum: 20 })),
	provider: Type.Optional(
		StringEnum(["auto", ...PROVIDER_ORDER] as const, {
			description: "Force a specific search provider. Defaults to auto (credentialed providers first, then free fallbacks).",
		}),
	),
});

export default function webSearchExtension(pi: ExtensionAPI) {
	pi.registerTool<typeof SEARCH_PARAMS, SearchDetails>({
		name: "web_search",
		label: "Web Search",
		description: TOOL_DESCRIPTION,
		promptSnippet: "Search the web for up-to-date information",
		promptGuidelines: [
			"Use web_search when the user asks about current events, recent releases, or facts beyond your knowledge cutoff.",
			"Use web_search instead of guessing URLs, then read promising results directly when you need full content.",
		],
		parameters: SEARCH_PARAMS,

		async execute(_toolCallId, params, signal, onUpdate) {
			const parsed = parseSearchQuery(params.query);
			const formattedQuery = formatQuery(parsed);
			const explicit = params.provider && params.provider !== "auto" ? params.provider : undefined;
			if (params.provider && params.provider !== "auto" && !isProviderId(params.provider)) {
				const message = `Unknown provider "${params.provider}".`;
				return { content: [{ type: "text" as const, text: `Error: ${message}` }], details: { response: { provider: "none", sources: [] }, error: message } };
			}

			const label = explicit ? getProviderLabel(explicit) : "auto";
			onUpdate?.({ content: [{ type: "text", text: `Searching (${label})…` }], details: { response: { provider: "none", sources: [] } } });

			const { response, failures } = await runSearch(
				{
					query: params.query,
					formattedQuery,
					cleanQuery: parsed.clean || params.query,
					recency: params.recency,
					limit: params.limit ?? 10,
					signal,
					timeoutMs: 30_000,
				},
				explicit,
			);

			if (response.provider === "none" || !hasRenderableContent(response)) {
				const detail = failures
					.map((f) => `- ${getProviderLabel(f.id)}: ${f.error instanceof Error ? f.error.message : String(f.error)}`)
					.join("\n");
				const message = failures.length > 0 ? `All web search providers failed:\n${detail}` : "No web search providers available.";
				return { content: [{ type: "text" as const, text: `Error: ${message}` }], details: { response, error: message } };
			}

			let finalResponse = response;
			const notes: string[] = [];
			if (parsed.hasDirectives && response.sources.length > 0) {
				const filtered = applyQueryConstraints(response.sources, parsed);
				if (filtered.sources.length !== response.sources.length) {
					finalResponse = { ...response, sources: filtered.sources };
				}
				for (const dropped of filtered.dropped) {
					notes.push(`no results matched \`${dropped}\`; the constraint was relaxed`);
				}
			}
			if (!hasRenderableContent(finalResponse)) {
				const message = "Search returned no results after applying query constraints.";
				return { content: [{ type: "text" as const, text: `Error: ${message}` }], details: { response: finalResponse, error: message, notes } };
			}

			const text = formatForLLM(finalResponse, notes);
			return { content: [{ type: "text" as const, text }], details: { response: finalResponse, notes } };
		},

		renderCall(args, theme) {
			let text = theme.fg("toolTitle", theme.bold("web_search "));
			text += theme.fg("accent", args.query);
			const extras: string[] = [];
			if (args.recency) extras.push(`recency=${args.recency}`);
			if (args.limit) extras.push(`limit=${args.limit}`);
			if (args.provider && args.provider !== "auto") extras.push(`provider=${args.provider}`);
			if (extras.length > 0) text += theme.fg("dim", ` (${extras.join(", ")})`);
			return new Text(text, 0, 0);
		},

		renderResult(result, { expanded, isPartial }, theme) {
			if (isPartial) return new Text(theme.fg("warning", "Searching…"), 0, 0);

			const details = result.details;
			if (details?.error) return new Text(theme.fg("error", details.error.split("\n")[0]), 0, 0);

			const response = details?.response;
			if (!response) return new Text(theme.fg("dim", "No results"), 0, 0);

			const count = response.sources.length;
			const providerLabel = isProviderId(String(response.provider))
				? getProviderLabel(response.provider as SearchProviderId)
				: String(response.provider);
			let text = theme.fg("success", `${count} result${count === 1 ? "" : "s"}`);
			text += theme.fg("dim", ` via ${providerLabel}`);
			if (details?.notes?.length) text += theme.fg("warning", ` (${details.notes.length} relaxed)`);

			if (expanded) {
				if (response.answer) {
					text += `\n${theme.fg("muted", "answer:")} ${response.answer.slice(0, 400)}`;
				}
				for (const [i, src] of response.sources.slice(0, 10).entries()) {
					text += `\n${theme.fg("accent", `[${i + 1}]`)} ${src.title}`;
					text += `\n    ${theme.fg("dim", src.url)}`;
					if (src.snippet) text += `\n    ${theme.fg("muted", src.snippet.slice(0, 160))}`;
				}
				if (response.sources.length > 10) {
					text += `\n${theme.fg("muted", `... ${response.sources.length - 10} more`)}`;
				}
			}

			return new Text(text, 0, 0);
		},
	});
}
