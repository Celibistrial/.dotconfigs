/**
 * Query parsing / constraint handling for the web_search tool.
 *
 * Ported and simplified from oh-my-pi's web/search/query.ts. It understands
 * the Google-style operator set (quoted phrases, `site:`, `-site:`,
 * `filetype:`, `intitle:`, `inurl:`, `after:`/`before:`), rebuilds a provider
 * query from the parsed structure, and applies the constraints leniently to
 * whatever the provider returned (relaxing a dimension rather than returning
 * an empty result set).
 */

export interface StructuredQuery {
	/** Original query text, untouched. */
	raw: string;
	/** Free-text portion with directives removed. */
	clean: string;
	/** Quoted phrases. */
	phrases: string[];
	/** Included hosts from `site:` / `domain:`. */
	sites: string[];
	/** Excluded hosts from `-site:`. */
	excludedSites: string[];
	/** Extensions from `filetype:` / `ext:`. */
	filetypes: string[];
	/** Values from `intitle:`. */
	inTitle: string[];
	/** Values from `inurl:`. */
	inUrl: string[];
	/** Inclusive lower bound from `after:` (YYYY-MM-DD). */
	after?: string;
	/** Exclusive upper bound from `before:` (YYYY-MM-DD). */
	before?: string;
	/** True when at least one operator was present. */
	hasDirectives: boolean;
}

const TOKEN_RE = /"([^"]*)"|(\S+)/g;
const DATE_RE = /^\d{4}-\d{2}-\d{2}$/;

function strip(value: string, prefix: string): string | undefined {
	if (!value.toLowerCase().startsWith(prefix)) return undefined;
	const rest = value.slice(prefix.length).trim();
	return rest.length > 0 ? rest : undefined;
}

/** Parse a raw query string into its structured form. */
export function parseSearchQuery(raw: string): StructuredQuery {
	const q: StructuredQuery = {
		raw,
		clean: "",
		phrases: [],
		sites: [],
		excludedSites: [],
		filetypes: [],
		inTitle: [],
		inUrl: [],
		hasDirectives: false,
	};

	const terms: string[] = [];
	for (const match of raw.matchAll(TOKEN_RE)) {
		const phrase = match[1];
		const token = match[2];
		if (phrase !== undefined) {
			if (phrase.trim().length > 0) q.phrases.push(phrase.trim());
			continue;
		}
		if (!token) continue;

		let handled = true;
		let value: string | undefined;

		if ((value = strip(token, "-site:")) || (value = strip(token, "-domain:"))) {
			q.excludedSites.push(value);
		} else if ((value = strip(token, "site:")) || (value = strip(token, "domain:"))) {
			q.sites.push(value);
		} else if ((value = strip(token, "filetype:")) || (value = strip(token, "ext:"))) {
			q.filetypes.push(value.replace(/^\./, ""));
		} else if ((value = strip(token, "intitle:"))) {
			q.inTitle.push(value);
		} else if ((value = strip(token, "inurl:"))) {
			q.inUrl.push(value);
		} else if ((value = strip(token, "after:")) || (value = strip(token, "since:"))) {
			if (DATE_RE.test(value)) q.after = value;
			else handled = false;
		} else if ((value = strip(token, "before:")) || (value = strip(token, "until:"))) {
			if (DATE_RE.test(value)) q.before = value;
			else handled = false;
		} else {
			handled = false;
		}

		if (handled) q.hasDirectives = true;
		else terms.push(token);
	}

	q.clean = terms.join(" ").trim();
	return q;
}

export interface QuerySyntax {
	phrases?: boolean;
	negation?: boolean;
	site?: boolean;
	inUrl?: boolean;
	inTitle?: boolean;
	filetype?: boolean;
	dateRange?: boolean;
}

const ALL_SYNTAX: Required<QuerySyntax> = {
	phrases: true,
	negation: true,
	site: true,
	inUrl: true,
	inTitle: true,
	filetype: true,
	dateRange: true,
};

function quote(value: string): string {
	return `"${value.replace(/"/g, "")}"`;
}

/** Rebuild a query string from its structured form for a provider's syntax. */
export function formatQuery(q: StructuredQuery, syntax: QuerySyntax = {}): string {
	const s = { ...ALL_SYNTAX, ...syntax };
	const parts: string[] = [];
	if (q.clean) parts.push(q.clean);
	if (s.phrases) for (const phrase of q.phrases) parts.push(quote(phrase));
	if (s.site) for (const site of q.sites) parts.push(`site:${site}`);
	for (const site of q.excludedSites) parts.push(`-site:${site}`);
	if (s.filetype) for (const ft of q.filetypes) parts.push(`filetype:${ft}`);
	if (s.inTitle) for (const value of q.inTitle) parts.push(`intitle:${value}`);
	if (s.inUrl) for (const value of q.inUrl) parts.push(`inurl:${value}`);
	if (s.dateRange) {
		if (q.after) parts.push(`after:${q.after}`);
		if (q.before) parts.push(`before:${q.before}`);
	}
	return parts.join(" ").trim() || q.raw;
}

function hostnameOf(url: string): string | undefined {
	try {
		return new URL(url).hostname.toLowerCase().replace(/^www\./, "");
	} catch {
		return undefined;
	}
}

function hostMatches(host: string, pattern: string): boolean {
	const p = pattern.toLowerCase().replace(/^www\./, "").replace(/\/.*$/, "");
	return host === p || host.endsWith(`.${p}`);
}

export interface ConstraintCandidate {
	title: string;
	url: string;
	publishedDate?: string;
	ageSeconds?: number;
}

export interface ConstraintResult<T> {
	sources: T[];
	/** Human-readable labels of constraints that were relaxed. */
	dropped: string[];
}

/**
 * Apply parsed constraints to provider results. Each dimension is applied
 * independently; a dimension that would eliminate every remaining result is
 * skipped and reported in `dropped` (best-effort search beats an empty one).
 */
export function applyQueryConstraints<T extends ConstraintCandidate>(
	sources: T[],
	q: StructuredQuery,
): ConstraintResult<T> {
	const dropped: string[] = [];
	let result = sources.slice();

	const apply = (label: string, predicate: (s: T) => boolean) => {
		if (result.length === 0) return;
		const filtered = result.filter(predicate);
		if (filtered.length === 0) dropped.push(label);
		else result = filtered;
	};

	if (q.sites.length > 0) {
		apply(`site:${q.sites.join(",")}`, (s) => {
			const host = hostnameOf(s.url);
			return host ? q.sites.some((pattern) => hostMatches(host, pattern)) : false;
		});
	}
	if (q.excludedSites.length > 0) {
		result = result.filter((s) => {
			const host = hostnameOf(s.url);
			return host ? !q.excludedSites.some((pattern) => hostMatches(host, pattern)) : true;
		});
	}
	if (q.filetypes.length > 0) {
		apply(`filetype:${q.filetypes.join(",")}`, (s) => {
			const path = s.url.split(/[?#]/)[1] ?? s.url.split(/[?#]/)[0];
			const ext = path.split(".").pop()?.toLowerCase();
			return ext ? q.filetypes.some((ft) => ext === ft.toLowerCase()) : false;
		});
	}
	if (q.inTitle.length > 0) {
		apply(`intitle:${q.inTitle.join(",")}`, (s) =>
			q.inTitle.every((value) => s.title.toLowerCase().includes(value.toLowerCase())),
		);
	}
	if (q.inUrl.length > 0) {
		apply(`inurl:${q.inUrl.join(",")}`, (s) =>
			q.inUrl.every((value) => s.url.toLowerCase().includes(value.toLowerCase())),
		);
	}
	if (q.after) {
		apply(`after:${q.after}`, (s) => {
			const time = s.publishedDate ? Date.parse(s.publishedDate) : NaN;
			return Number.isFinite(time) ? time >= Date.parse(q.after!) : true;
		});
	}
	if (q.before) {
		apply(`before:${q.before}`, (s) => {
			const time = s.publishedDate ? Date.parse(s.publishedDate) : NaN;
			return Number.isFinite(time) ? time < Date.parse(q.before!) : true;
		});
	}

	return { sources: result, dropped };
}
