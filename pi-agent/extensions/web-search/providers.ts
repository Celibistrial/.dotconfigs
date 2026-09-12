/**
 * Web search providers for the web_search tool.
 *
 * Ported/adapted from oh-my-pi's web/search providers. Credential-free
 * providers (DuckDuckGo, Mojeek) always work; API-key providers activate when
 * the matching environment variable is set. The tool walks the available
 * providers in order and falls back on failure.
 */

export type SearchProviderId =
	| "brave"
	| "tavily"
	| "exa"
	| "jina"
	| "kagi"
	| "searxng"
	| "duckduckgo"
	| "mojeek";

export interface SearchSource {
	title: string;
	url: string;
	snippet?: string;
	publishedDate?: string;
	ageSeconds?: number;
}

export interface SearchResponse {
	provider: SearchProviderId | "none";
	answer?: string;
	sources: SearchSource[];
	requestId?: string;
	relatedQuestions?: string[];
}

export type Recency = "day" | "week" | "month" | "year";

export interface SearchOptions {
	query: string;
	/** Provider query string with directives re-emitted (falls back to query). */
	formattedQuery: string;
	cleanQuery: string;
	recency?: Recency;
	limit: number;
	signal?: AbortSignal;
	timeoutMs: number;
}

export class SearchProviderError extends Error {
	constructor(
		public readonly provider: SearchProviderId,
		message: string,
		public readonly status?: number,
	) {
		super(message);
		this.name = "SearchProviderError";
	}
}

export interface SearchProvider {
	readonly id: SearchProviderId;
	readonly label: string;
	isAvailable(): boolean;
	search(options: SearchOptions): Promise<SearchResponse>;
}

const DEFAULT_TIMEOUT_MS = 30_000;

// ---------------------------------------------------------------------------
// Shared helpers
// ---------------------------------------------------------------------------

export function clampNumResults(value: number | undefined, def: number, max: number): number {
	if (!value || Number.isNaN(value)) return def;
	return Math.min(max, Math.max(1, Math.floor(value)));
}

export function dateToAgeSeconds(dateStr: string | null | undefined): number | undefined {
	if (!dateStr) return undefined;
	const time = Date.parse(dateStr);
	if (!Number.isFinite(time)) return undefined;
	return Math.floor((Date.now() - time) / 1000);
}

/** Combine a caller signal with a hard timeout, preserving abort reasons. */
export function withTimeout(signal: AbortSignal | undefined, ms: number = DEFAULT_TIMEOUT_MS): AbortSignal {
	const controller = new AbortController();
	const timer = setTimeout(() => controller.abort(new Error(`Timed out after ${ms}ms`)), ms);
	const onAbort = () => controller.abort(signal?.reason);
	if (signal) {
		if (signal.aborted) controller.abort(signal.reason);
		else signal.addEventListener("abort", onAbort, { once: true });
	}
	const cleanup = () => {
		clearTimeout(timer);
		signal?.removeEventListener("abort", onAbort);
	};
	controller.signal.addEventListener("abort", cleanup, { once: true });
	return controller.signal;
}

function throwIfAborted(signal: AbortSignal | undefined): void {
	if (signal?.aborted) throw signal.reason instanceof Error ? signal.reason : new Error("Aborted");
}

function classifyHttpError(provider: SearchProviderId, status: number, body: string): SearchProviderError {
	if (/credits?\s*(?:exhausted|exceeded)|quota|insufficient/i.test(body)) {
		return new SearchProviderError(provider, `${provider}: credits exhausted`, status);
	}
	if (status === 402) return new SearchProviderError(provider, `${provider}: 402 credits exhausted`, status);
	if (status === 401) return new SearchProviderError(provider, `${provider}: 401 unauthorized`, status);
	if (status === 403) return new SearchProviderError(provider, `${provider}: 403 forbidden`, status);
	return new SearchProviderError(provider, `${provider}: HTTP ${status}${body ? ` — ${body.slice(0, 300)}` : ""}`, status);
}

function normalizeText(value: unknown, maxLength = 2_000): string | undefined {
	if (typeof value !== "string") return undefined;
	const text = value
		.replace(/<[^>]*>/g, " ")
		.replace(/\s+/g, " ")
		.trim();
	if (!text) return undefined;
	return text.length <= maxLength ? text : `${text.slice(0, maxLength - 1)}…`;
}

function normalizeUrl(value: unknown): string | undefined {
	if (typeof value !== "string" || value.length > 2_048) return undefined;
	try {
		const url = new URL(value);
		if (url.protocol !== "http:" && url.protocol !== "https:") return undefined;
		return url.toString();
	} catch {
		return undefined;
	}
}

async function readTextLimited(response: Response, maxBytes: number): Promise<string> {
	const text = await response.text();
	return text.length > maxBytes ? text.slice(0, maxBytes) : text;
}

export function envKey(...names: string[]): string | undefined {
	for (const name of names) {
		const value = process.env[name];
		if (value && value.trim().length > 0) return value.trim();
	}
	return undefined;
}

// ---------------------------------------------------------------------------
// DuckDuckGo (credential-free HTML endpoint)
// ---------------------------------------------------------------------------

const DDG_HTML_URL = "https://html.duckduckgo.com/html/";
const DDG_HOME_URL = "https://html.duckduckgo.com/";
const DDG_NUM_RESULTS = 10;
const DDG_MAX_RESULTS = 20;

const DDG_RECENCY: Record<Recency, string> = { day: "d", week: "w", month: "m", year: "y" };

const BROWSER_HEADERS: Record<string, string> = {
	Accept:
		"text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,image/apng,*/*;q=0.8,application/signed-exchange;v=b3;q=0.7",
	"Accept-Language": "en-US,en;q=0.9",
	"Cache-Control": "max-age=0",
	"Sec-Ch-Ua": '"Google Chrome";v="149", "Chromium";v="149", ";Not A Brand";v="99"',
	"Sec-Ch-Ua-Mobile": "?0",
	"Sec-Ch-Ua-Platform": '"macOS"',
	"Sec-Fetch-Dest": "document",
	"Sec-Fetch-Mode": "navigate",
	"Sec-Fetch-Site": "none",
	"Sec-Fetch-User": "?1",
	"Upgrade-Insecure-Requests": "1",
	"User-Agent":
		"Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/149.0.0.0 Safari/537.36",
};

function decodeHtmlText(value: string): string {
	return value
		.replace(/<[^>]*>/g, " ")
		.replace(/&#(\d+);/g, (_, code) => String.fromCharCode(Number(code)))
		.replace(/&#x([0-9a-f]+);/gi, (_, code) => String.fromCharCode(Number.parseInt(code, 16)))
		.replace(/&nbsp;/gi, " ")
		.replace(/&amp;/gi, "&")
		.replace(/&lt;/gi, "<")
		.replace(/&gt;/gi, ">")
		.replace(/&quot;/gi, '"')
		.replace(/&#39;|&apos;/gi, "'")
		.replace(/\s+/g, " ")
		.trim();
}

function unwrapDdgUrl(href: string): string | undefined {
	if (!href) return undefined;
	const decoded = href.replace(/&amp;/gi, "&");
	const wrap = decoded.match(/[?&]uddg=([^&]+)/);
	if (wrap) {
		try {
			return decodeURIComponent(wrap[1]);
		} catch {
			return undefined;
		}
	}
	if (decoded.startsWith("//")) return `https:${decoded}`;
	if (decoded.startsWith("http://") || decoded.startsWith("https://")) return decoded;
	return undefined;
}

function extractDdgPublishedDate(block: string): string | undefined {
	const extras = /<div\b[^>]*\bclass="[^"]*\bresult__extras__url\b[^"]*"[^>]*>([\s\S]*?)<\/div>/i.exec(block)?.[1];
	if (!extras) return undefined;
	for (const match of extras.matchAll(/<span\b[^>]*>([\s\S]*?)<\/span>/gi)) {
		const text = decodeHtmlText(match[1]);
		if (/^\d{4}-\d{2}-\d{2}(?:[T ]\d{2}:\d{2}|$)/.test(text)) return text;
	}
	return undefined;
}

function parseDdgHtml(html: string): SearchSource[] {
	const results: SearchSource[] = [];
	const blockRe =
		/<div\b[^>]*\bclass="[^"]*\bresult\b[^"]*"[^>]*>([\s\S]*?)(?=<div\b[^>]*\bclass="[^"]*\bresult\b|<div\b[^>]*\bclass="[^"]*\bnav-link\b|$)/g;
	const titleRe = /<a\b[^>]*\bclass="[^"]*\bresult__a\b[^"]*"[^>]*\bhref="([^"]+)"[^>]*>([\s\S]*?)<\/a>/;
	const snippetRe = /<(?:a|div|span)\b[^>]*\bclass="[^"]*\bresult__snippet\b[^"]*"[^>]*>([\s\S]*?)<\/(?:a|div|span)>/;
	for (const match of html.matchAll(blockRe)) {
		const block = match[1];
		const title = titleRe.exec(block);
		if (!title) continue;
		const url = unwrapDdgUrl(title[1]);
		if (!url) continue;
		const titleText = decodeHtmlText(title[2]);
		if (!titleText) continue;
		const snippet = snippetRe.exec(block);
		const publishedDate = extractDdgPublishedDate(block);
		results.push({
			title: titleText,
			url,
			snippet: snippet ? decodeHtmlText(snippet[1]) || undefined : undefined,
			publishedDate,
			ageSeconds: dateToAgeSeconds(publishedDate),
		});
	}
	return results;
}

function isDdgAnomaly(html: string): boolean {
	return html.includes("anomaly-modal") || html.includes("anomaly.js");
}

const DDG_LITE_URL = "https://lite.duckduckgo.com/lite/";

/** Parse the lightweight `lite.duckduckgo.com` table layout. */
function parseDdgLiteHtml(html: string): SearchSource[] {
	const results: SearchSource[] = [];
	const links = [...html.matchAll(/<a\b[^>]*\bclass='[^']*result-link[^']*'[^>]*\bhref="([^"]+)"[^>]*>([\s\S]*?)<\/a>/gi)];
	const snippets = [...html.matchAll(/<td\b[^>]*\bclass='result-snippet'[^>]*>([\s\S]*?)<\/td>/gi)].map((m) => decodeHtmlText(m[1]));
	const timestamps = [...html.matchAll(/<span\b[^>]*\bclass='timestamp'[^>]*>([\s\S]*?)<\/span>/gi)].map((m) => decodeHtmlText(m[1]));
	for (const [i, match] of links.entries()) {
		const url = unwrapDdgUrl(match[1].replace(/&amp;/gi, "&"));
		if (!url) continue;
		const title = decodeHtmlText(match[2]);
		if (!title) continue;
		const publishedDate = timestamps[i] && /^\d{4}-\d{2}-\d{2}/.test(timestamps[i]) ? timestamps[i] : undefined;
		results.push({
			title,
			url,
			snippet: snippets[i] || undefined,
			publishedDate,
			ageSeconds: dateToAgeSeconds(publishedDate),
		});
	}
	return results;
}

async function fetchDdgPage(baseUrl: string, params: URLSearchParams, options: SearchOptions): Promise<string> {
	const signal = withTimeout(options.signal, options.timeoutMs);
	const url = new URL(baseUrl);
	for (const [key, value] of params) url.searchParams.set(key, value);
	const response = await fetch(url, { headers: { ...BROWSER_HEADERS, Referer: baseUrl }, signal });
	const html = await response.text();
	if (!response.ok) throw classifyHttpError("duckduckgo", response.status, html);
	if (isDdgAnomaly(html)) {
		throw new SearchProviderError(
			"duckduckgo",
			"DuckDuckGo blocked the request with a bot-detection challenge. Retry later or configure an API-key provider (BRAVE_API_KEY, TAVILY_API_KEY, EXA_API_KEY, JINA_API_KEY, KAGI_API_KEY).",
			429,
		);
	}
	return html;
}

const duckduckgoProvider: SearchProvider = {
	id: "duckduckgo",
	label: "DuckDuckGo",
	isAvailable: () => true,
	async search(options) {
		const numResults = clampNumResults(options.limit, DDG_NUM_RESULTS, DDG_MAX_RESULTS);
		const params = new URLSearchParams({ q: options.formattedQuery || options.query, kl: "us-en" });
		if (options.recency) params.set("df", DDG_RECENCY[options.recency]);

		const sources: SearchSource[] = [];
		const seen = new Set<string>();
		const add = (list: SearchSource[]) => {
			for (const result of list) {
				if (seen.has(result.url)) continue;
				seen.add(result.url);
				sources.push(result);
				if (sources.length >= numResults) return;
			}
		};

		let firstError: unknown;
		try {
			add(parseDdgHtml(await fetchDdgPage(DDG_HTML_URL, params, options)));
		} catch (error) {
			firstError = error;
		}
		if (sources.length === 0) {
			try {
				add(parseDdgLiteHtml(await fetchDdgPage(DDG_LITE_URL, params, options)));
			} catch (error) {
				if (!firstError) firstError = error;
			}
		}
		if (sources.length === 0 && firstError) throw firstError;
		return { provider: "duckduckgo", sources };
	},
};

// ---------------------------------------------------------------------------
// Mojeek (credential-free HTML endpoint)
// ---------------------------------------------------------------------------

const MOJEEK_SEARCH_URL = "https://www.mojeek.com/search";
const MOJEEK_HOME_URL = "https://www.mojeek.com/";

function normalizeMojeekUrl(href: string): string | undefined {
	let url: URL;
	try {
		url = new URL(href, MOJEEK_HOME_URL);
	} catch {
		return undefined;
	}
	if (url.protocol !== "http:" && url.protocol !== "https:") return undefined;
	const host = url.hostname.toLowerCase();
	if (
		host === "mojeek.com" ||
		host.endsWith(".mojeek.com") ||
		host === "mojeek.co.uk" ||
		host.endsWith(".mojeek.co.uk") ||
		host === "mojeek.de" ||
		host.endsWith(".mojeek.de") ||
		host === "mojeek.fr" ||
		host.endsWith(".mojeek.fr")
	) {
		return undefined;
	}
	return url.href;
}

function parseMojeekHtml(html: string): SearchSource[] {
	const results: SearchSource[] = [];
	// Each organic result is an <li> containing <h2><a class="title" href="...">.
	const itemRe = /<li\b[^>]*>([\s\S]*?)<\/li>/gi;
	const anchorRe = /<a\b[^>]*\bclass="[^"]*\btitle\b[^"]*"[^>]*\bhref="([^"]+)"[^>]*>([\s\S]*?)<\/a>/i;
	const snippetRe = /<p\b[^>]*\bclass="[^"]*\bs\b[^"]*"[^>]*>([\s\S]*?)<\/p>/i;
	for (const match of html.matchAll(itemRe)) {
		const block = match[1];
		const anchor = anchorRe.exec(block);
		if (!anchor) continue;
		const url = normalizeMojeekUrl(anchor[1].replace(/&amp;/gi, "&"));
		if (!url) continue;
		const title = decodeHtmlText(anchor[2]);
		if (!title) continue;
		const snippet = snippetRe.exec(block);
		results.push({
			title,
			url,
			snippet: snippet ? decodeHtmlText(snippet[1]) || undefined : undefined,
		});
	}
	return results;
}

const mojeekProvider: SearchProvider = {
	id: "mojeek",
	label: "Mojeek",
	isAvailable: () => true,
	async search(options) {
		const numResults = clampNumResults(options.limit, 10, 20);
		const url = new URL(MOJEEK_SEARCH_URL);
		url.searchParams.set("q", options.formattedQuery || options.query);
		url.searchParams.set("t", String(numResults));
		url.searchParams.set("arc", "none");
		if (options.recency) url.searchParams.set("since", options.recency);
		const signal = withTimeout(options.signal, options.timeoutMs);
		const response = await fetch(url, { headers: BROWSER_HEADERS, signal });
		const html = await response.text();
		if (!response.ok) throw classifyHttpError("mojeek", response.status, html);
		if (html.includes("altcha-widget") || html.includes("captcha-wrap")) {
			throw new SearchProviderError("mojeek", "Mojeek blocked the request with a captcha wall.", 429);
		}
		const sources: SearchSource[] = [];
		const seen = new Set<string>();
		for (const result of parseMojeekHtml(html)) {
			if (seen.has(result.url)) continue;
			seen.add(result.url);
			sources.push(result);
			if (sources.length >= numResults) break;
		}
		return { provider: "mojeek", sources };
	},
};

// ---------------------------------------------------------------------------
// Brave Search API
// ---------------------------------------------------------------------------

const braveProvider: SearchProvider = {
	id: "brave",
	label: "Brave",
	isAvailable: () => !!envKey("BRAVE_API_KEY"),
	async search(options) {
		const key = envKey("BRAVE_API_KEY");
		if (!key) throw new SearchProviderError("brave", "BRAVE_API_KEY is not set");
		const numResults = clampNumResults(options.limit, 10, 20);
		const url = new URL("https://api.search.brave.com/res/v1/web/search");
		url.searchParams.set("q", options.formattedQuery || options.query);
		url.searchParams.set("count", String(numResults));
		url.searchParams.set("extra_snippets", "true");
		url.searchParams.set("text_decorations", "false");
		if (options.recency) {
			url.searchParams.set("freshness", { day: "pd", week: "pw", month: "pm", year: "py" }[options.recency]);
		}
		const signal = withTimeout(options.signal, options.timeoutMs);
		const response = await fetch(url, {
			headers: { Accept: "application/json", "X-Subscription-Token": key },
			signal,
		});
		const text = await readTextLimited(response, 2 * 1024 * 1024);
		if (!response.ok) throw classifyHttpError("brave", response.status, text);
		let data: any;
		try {
			data = JSON.parse(text);
		} catch {
			throw new SearchProviderError("brave", "Brave API returned invalid JSON", 500);
		}
		const sources: SearchSource[] = [];
		for (const result of data?.web?.results ?? []) {
			const url = normalizeUrl(result?.url);
			if (!url) continue;
			const snippets: string[] = [];
			const description = normalizeText(result?.description);
			if (description) snippets.push(description);
			for (const extra of result?.extra_snippets ?? []) {
				const snippet = normalizeText(extra);
				if (snippet) snippets.push(snippet);
			}
			const publishedDate = normalizeText(result?.age, 100);
			sources.push({
				title: normalizeText(result?.title, 300) ?? url,
				url,
				snippet: snippets.join("\n") || undefined,
				publishedDate,
				ageSeconds: dateToAgeSeconds(publishedDate),
			});
			if (sources.length >= numResults) break;
		}
		return {
			provider: "brave",
			sources,
			requestId: response.headers.get("x-request-id") ?? undefined,
		};
	},
};

// ---------------------------------------------------------------------------
// Tavily Search API
// ---------------------------------------------------------------------------

const tavilyProvider: SearchProvider = {
	id: "tavily",
	label: "Tavily",
	isAvailable: () => !!envKey("TAVILY_API_KEY"),
	async search(options) {
		const key = envKey("TAVILY_API_KEY");
		if (!key) throw new SearchProviderError("tavily", "TAVILY_API_KEY is not set");
		const numResults = clampNumResults(options.limit, 5, 20);
		const body: Record<string, unknown> = {
			query: options.cleanQuery || options.query,
			search_depth: "basic",
			max_results: numResults,
			include_answer: "advanced",
			include_raw_content: false,
		};
		if (options.recency) body.time_range = options.recency;
		const signal = withTimeout(options.signal, options.timeoutMs);
		const response = await fetch("https://api.tavily.com/search", {
			method: "POST",
			headers: { "Content-Type": "application/json", Authorization: `Bearer ${key}` },
			body: JSON.stringify(body),
			signal,
		});
		const text = await response.text();
		if (!response.ok) throw classifyHttpError("tavily", response.status, text);
		let data: any;
		try {
			data = JSON.parse(text);
		} catch {
			throw new SearchProviderError("tavily", "Tavily API returned invalid JSON", 500);
		}
		const sources: SearchSource[] = [];
		for (const result of data?.results ?? []) {
			const url = normalizeUrl(result?.url);
			if (!url) continue;
			const publishedDate = normalizeText(result?.published_date);
			sources.push({
				title: normalizeText(result?.title, 300) ?? url,
				url,
				snippet: normalizeText(result?.content),
				publishedDate,
				ageSeconds: dateToAgeSeconds(publishedDate),
			});
			if (sources.length >= numResults) break;
		}
		return {
			provider: "tavily",
			answer: normalizeText(data?.answer, 4_000),
			sources,
			requestId: typeof data?.request_id === "string" ? data.request_id : undefined,
		};
	},
};

// ---------------------------------------------------------------------------
// Exa Search API
// ---------------------------------------------------------------------------

const exaProvider: SearchProvider = {
	id: "exa",
	label: "Exa",
	isAvailable: () => !!envKey("EXA_API_KEY"),
	async search(options) {
		const key = envKey("EXA_API_KEY");
		if (!key) throw new SearchProviderError("exa", "EXA_API_KEY is not set");
		const numResults = clampNumResults(options.limit, 10, 20);
		const body: Record<string, unknown> = {
			query: options.cleanQuery || options.query,
			numResults,
			type: "auto",
			contents: { text: { maxCharacters: 500 } },
		};
		if (options.recency) {
			const days = { day: 1, week: 7, month: 31, year: 365 }[options.recency];
			body.startPublishedDate = new Date(Date.now() - days * 86_400_000).toISOString();
		}
		const signal = withTimeout(options.signal, options.timeoutMs);
		const response = await fetch("https://api.exa.ai/search", {
			method: "POST",
			headers: { "Content-Type": "application/json", "x-api-key": key },
			body: JSON.stringify(body),
			signal,
		});
		const text = await response.text();
		if (!response.ok) throw classifyHttpError("exa", response.status, text);
		let data: any;
		try {
			data = JSON.parse(text);
		} catch {
			throw new SearchProviderError("exa", "Exa API returned invalid JSON", 500);
		}
		const sources: SearchSource[] = [];
		for (const result of data?.results ?? []) {
			const url = normalizeUrl(result?.url);
			if (!url) continue;
			const publishedDate = normalizeText(result?.publishedDate);
			sources.push({
				title: normalizeText(result?.title, 300) ?? url,
				url,
				snippet: normalizeText(result?.text ?? result?.summary),
				publishedDate,
				ageSeconds: dateToAgeSeconds(publishedDate),
			});
			if (sources.length >= numResults) break;
		}
		return { provider: "exa", sources };
	},
};

// ---------------------------------------------------------------------------
// Jina Reader Search API
// ---------------------------------------------------------------------------

const jinaProvider: SearchProvider = {
	id: "jina",
	label: "Jina",
	isAvailable: () => !!envKey("JINA_API_KEY"),
	async search(options) {
		const key = envKey("JINA_API_KEY");
		if (!key) throw new SearchProviderError("jina", "JINA_API_KEY is not set");
		const numResults = clampNumResults(options.limit, 5, 20);
		const url = new URL(`https://s.jina.ai/${encodeURIComponent(options.cleanQuery || options.query)}`);
		url.searchParams.set("count", String(numResults));
		const signal = withTimeout(options.signal, options.timeoutMs);
		const response = await fetch(url, {
			headers: {
				Accept: "application/json",
				Authorization: `Bearer ${key}`,
				"X-Respond-With": "no-content",
				"X-Retain-Images": "none",
			},
			signal,
		});
		const text = await response.text();
		if (!response.ok) throw classifyHttpError("jina", response.status, text);
		let data: any;
		try {
			data = JSON.parse(text);
		} catch {
			throw new SearchProviderError("jina", "Jina API returned invalid JSON", 500);
		}
		const items = Array.isArray(data) ? data : (data?.data ?? []);
		const sources: SearchSource[] = [];
		for (const result of items) {
			const url = normalizeUrl(result?.url);
			if (!url) continue;
			sources.push({
				title: normalizeText(result?.title, 300) ?? url,
				url,
				snippet: normalizeText(result?.description ?? result?.content),
			});
			if (sources.length >= numResults) break;
		}
		return { provider: "jina", sources };
	},
};

// ---------------------------------------------------------------------------
// Kagi Search API (v1)
// ---------------------------------------------------------------------------

function kagiRecencyDate(recency: Recency): string {
	const d = new Date();
	if (recency === "day") d.setUTCDate(d.getUTCDate() - 1);
	else if (recency === "week") d.setUTCDate(d.getUTCDate() - 7);
	else if (recency === "month") d.setUTCMonth(d.getUTCMonth() - 1);
	else d.setUTCFullYear(d.getUTCFullYear() - 1);
	return d.toISOString().slice(0, 10);
}

const kagiProvider: SearchProvider = {
	id: "kagi",
	label: "Kagi",
	isAvailable: () => !!envKey("KAGI_API_KEY"),
	async search(options) {
		const key = envKey("KAGI_API_KEY");
		if (!key) throw new SearchProviderError("kagi", "KAGI_API_KEY is not set");
		const numResults = clampNumResults(options.limit, 10, 40);
		const body: Record<string, unknown> = {
			query: options.formattedQuery || options.query,
			workflow: "search",
			limit: numResults,
		};
		if (options.recency) body.filters = { after: kagiRecencyDate(options.recency) };
		const signal = withTimeout(options.signal, options.timeoutMs);
		const response = await fetch("https://kagi.com/api/v1/search", {
			method: "POST",
			headers: { Authorization: `Bearer ${key}`, "Content-Type": "application/json", Accept: "application/json" },
			body: JSON.stringify(body),
			signal,
		});
		const text = await response.text();
		if (!response.ok) throw classifyHttpError("kagi", response.status, text);
		let data: any;
		try {
			data = JSON.parse(text);
		} catch {
			throw new SearchProviderError("kagi", "Kagi API returned invalid JSON", 500);
		}
		const sources: SearchSource[] = [];
		const collect = (items: unknown, tag?: string) => {
			if (!Array.isArray(items)) return;
			for (const item of items) {
				const url = normalizeUrl(item?.url ?? item?.href ?? item?.link);
				if (!url) continue;
				const publishedDate = normalizeText(item?.time);
				sources.push({
					title: (tag ? `${tag} ` : "") + (normalizeText(item?.title ?? item?.name, 300) ?? url),
					url,
					snippet: normalizeText(item?.snippet ?? item?.description ?? item?.summary),
					publishedDate,
					ageSeconds: dateToAgeSeconds(publishedDate),
				});
				if (sources.length >= numResults) return;
			}
		};
		collect(data?.data?.search);
		collect(data?.data?.video, "[Video]");
		collect(data?.data?.news, "[News]");
		collect(data?.data?.infobox, "[Info]");
		const related: string[] = [];
		for (const key of ["adjacent_question", "related_search"]) {
			const items = data?.data?.[key];
			if (!Array.isArray(items)) continue;
			for (const item of items) {
				const q = normalizeText(item?.props?.question ?? item?.props?.query ?? item?.title, 200);
				if (q) related.push(q);
			}
		}
		const directAnswer = normalizeText(data?.data?.direct_answer?.[0]?.snippet ?? data?.data?.direct_answer?.[0]?.title, 2_000);
		return {
			provider: "kagi",
			sources,
			relatedQuestions: related.length > 0 ? related : undefined,
			answer: directAnswer,
		};
	},
};

// ---------------------------------------------------------------------------
// SearXNG (self-hosted JSON API)
// ---------------------------------------------------------------------------

const searxngProvider: SearchProvider = {
	id: "searxng",
	label: "SearXNG",
	isAvailable: () => !!envKey("SEARXNG_ENDPOINT", "SEARXNG_URL"),
	async search(options) {
		const endpoint = envKey("SEARXNG_ENDPOINT", "SEARXNG_URL");
		if (!endpoint) throw new SearchProviderError("searxng", "SEARXNG_ENDPOINT is not set");
		const numResults = clampNumResults(options.limit, 10, 20);
		const url = new URL("/search", endpoint.endsWith("/") ? endpoint : `${endpoint}/`);
		url.searchParams.set("q", options.formattedQuery || options.query);
		url.searchParams.set("format", "json");
		if (options.recency) {
			url.searchParams.set("time_range", options.recency === "week" ? "month" : options.recency);
		}
		const headers: Record<string, string> = { Accept: "application/json" };
		const token = envKey("SEARXNG_TOKEN");
		if (token) headers.Authorization = `Bearer ${token}`;
		const basicUser = envKey("SEARXNG_BASIC_USERNAME");
		const basicPass = envKey("SEARXNG_BASIC_PASSWORD");
		if (basicUser && basicPass) headers.Authorization = `Basic ${Buffer.from(`${basicUser}:${basicPass}`).toString("base64")}`;
		const signal = withTimeout(options.signal, options.timeoutMs);
		const response = await fetch(url, { headers, signal });
		const text = await response.text();
		if (!response.ok) throw classifyHttpError("searxng", response.status, text);
		let data: any;
		try {
			data = JSON.parse(text);
		} catch {
			throw new SearchProviderError("searxng", "SearXNG returned invalid JSON (is the JSON format enabled?)", 500);
		}
		const sources: SearchSource[] = [];
		for (const result of data?.results ?? []) {
			const url = normalizeUrl(result?.url);
			if (!url) continue;
			const publishedDate = normalizeText(result?.publishedDate ?? result?.published_date);
			sources.push({
				title: normalizeText(result?.title, 300) ?? url,
				url,
				snippet: normalizeText(result?.content ?? result?.snippet),
				publishedDate,
				ageSeconds: dateToAgeSeconds(publishedDate),
			});
			if (sources.length >= numResults) break;
		}
		return {
			provider: "searxng",
			sources,
			relatedQuestions: Array.isArray(data?.suggestions) ? data.suggestions.slice(0, 8) : undefined,
		};
	},
};

// ---------------------------------------------------------------------------
// Registry / chain resolution
// ---------------------------------------------------------------------------

/** Priority order for the automatic provider chain (keyed first, then free). */
export const PROVIDER_ORDER: SearchProviderId[] = [
	"brave",
	"tavily",
	"exa",
	"kagi",
	"jina",
	"searxng",
	"duckduckgo",
	"mojeek",
];

const PROVIDERS: Record<SearchProviderId, SearchProvider> = {
	brave: braveProvider,
	tavily: tavilyProvider,
	exa: exaProvider,
	kagi: kagiProvider,
	jina: jinaProvider,
	searxng: searxngProvider,
	duckduckgo: duckduckgoProvider,
	mojeek: mojeekProvider,
};

export function getProvider(id: SearchProviderId): SearchProvider {
	return PROVIDERS[id];
}

export function getProviderLabel(id: SearchProviderId): string {
	return PROVIDERS[id].label;
}

export function isProviderId(value: string): value is SearchProviderId {
	return value in PROVIDERS;
}

/**
 * Resolve the provider chain. With an explicit provider id, returns just that
 * one (marked explicit so availability errors surface). Otherwise walks the
 * priority order, keeping only available providers, and always ends with the
 * credential-free fallbacks.
 */
export function resolveProviderChain(explicit?: string): Array<{ id: SearchProviderId; explicit: boolean }> {
	if (explicit && explicit !== "auto") {
		if (!isProviderId(explicit)) throw new Error(`Unknown web search provider: ${explicit}`);
		return [{ id: explicit, explicit: true }];
	}
	const configured = envKey("PI_WEB_SEARCH_PROVIDER");
	if (configured && configured !== "auto" && isProviderId(configured)) {
		return [{ id: configured, explicit: true }];
	}
	const order = envKey("PI_WEB_SEARCH_ORDER")
		?.split(",")
		.map((s) => s.trim())
		.filter((s): s is SearchProviderId => isProviderId(s));
	const ids = order && order.length > 0 ? order : PROVIDER_ORDER;
	const chain = ids.filter((id) => PROVIDERS[id].isAvailable()).map((id) => ({ id, explicit: false }));
	return chain.length > 0 ? chain : [{ id: "duckduckgo", explicit: false }];
}

/**
 * Run a search across the provider chain, returning the first successful
 * response. Aborts propagate immediately; other failures advance the chain.
 */
export async function runSearch(
	options: SearchOptions,
	explicit?: string,
): Promise<{ response: SearchResponse; failures: Array<{ id: SearchProviderId; error: unknown }> }> {
	throwIfAborted(options.signal);
	const chain = resolveProviderChain(explicit);
	const failures: Array<{ id: SearchProviderId; error: unknown }> = [];
	for (const candidate of chain) {
		const provider = PROVIDERS[candidate.id];
		try {
			if (!provider.isAvailable()) {
				if (candidate.explicit) {
					throw new SearchProviderError(
						candidate.id,
						`${provider.label} is not configured (missing credentials or endpoint).`,
					);
				}
				continue;
			}
			const response = await provider.search(options);
			if (!response.answer?.trim() && response.sources.length === 0) {
				throw new SearchProviderError(candidate.id, `${provider.label} returned no results.`, 204);
			}
			return { response, failures };
		} catch (error) {
			throwIfAborted(options.signal);
			failures.push({ id: candidate.id, error });
		}
	}
	return {
		response: { provider: "none", sources: [] },
		failures,
	};
}

export { DEFAULT_TIMEOUT_MS };
