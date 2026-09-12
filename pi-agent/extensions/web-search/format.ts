/**
 * Result formatting for the web_search tool, ported from oh-my-pi's
 * web/search/render.ts / formatForLLM.
 */

import type { SearchResponse, SearchSource } from "./providers.ts";

function truncateText(text: string, maxLen: number): string {
	if (text.length <= maxLen) return text;
	return `${text.slice(0, Math.max(0, maxLen - 1))}…`;
}

function formatCount(label: string, count: number): string {
	return `${count} ${label}${count === 1 ? "" : "s"}`;
}

function formatAge(ageSeconds: number | undefined): string | undefined {
	if (ageSeconds === undefined || !Number.isFinite(ageSeconds) || ageSeconds < 0) return undefined;
	const units: Array<[number, string]> = [
		[31_536_000, "y"],
		[2_592_000, "mo"],
		[604_800, "w"],
		[86_400, "d"],
		[3_600, "h"],
		[60, "m"],
	];
	for (const [seconds, suffix] of units) {
		if (ageSeconds >= seconds) return `${Math.floor(ageSeconds / seconds)}${suffix} ago`;
	}
	return `${Math.floor(ageSeconds)}s ago`;
}

/** Format a search response for LLM consumption. `notes` lead the output. */
export function formatForLLM(response: SearchResponse, notes: readonly string[] = []): string {
	const parts: string[] = [];
	for (const note of notes) parts.push(`Note: ${note}`);

	if (response.answer) {
		parts.push(response.answer);
		if (response.sources.length > 0) {
			parts.push("\n## Sources");
			parts.push(formatCount("source", response.sources.length));
		}
	}

	for (const [i, src] of response.sources.entries()) {
		const age = formatAge(src.ageSeconds) ?? src.publishedDate;
		const agePart = age ? ` (${age})` : "";
		parts.push(`[${i + 1}] ${src.title}${agePart}\n    ${src.url}`);
		if (src.snippet) parts.push(`    ${truncateText(src.snippet, 500)}`);
	}

	if (response.relatedQuestions && response.relatedQuestions.length > 0) {
		parts.push("\n## Related");
		for (const q of response.relatedQuestions) parts.push(`- ${q}`);
	}

	if (parts.length === 0) return "No results found.";
	return parts.join("\n");
}

export function hasRenderableContent(response: SearchResponse): boolean {
	return Boolean(response.answer?.trim()) || response.sources.length > 0;
}

export { formatAge, truncateText };
export type { SearchResponse, SearchSource };
