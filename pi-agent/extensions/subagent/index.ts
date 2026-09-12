/**
 * Subagent Tool - Delegate tasks to specialized agents
 *
 * Spawns a separate `pi` process for each subagent invocation,
 * giving it an isolated context window.
 *
 * Supports three modes:
 *   - Single: { agent: "name", task: "..." }
 *   - Parallel: { tasks: [{ agent: "name", task: "..." }, ...] }
 *   - Chain: { chain: [{ agent: "name", task: "... {previous} ..." }, ...] }
 *
 * Uses JSON mode to capture structured output from subagents.
 */

import { spawn, type ChildProcess } from "node:child_process";
import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import type { AgentToolResult, ThinkingLevel } from "@earendil-works/pi-agent-core";
import type { Message } from "@earendil-works/pi-ai";
import { StringEnum } from "@earendil-works/pi-ai";
import {
	AssistantMessageComponent,
	CONFIG_DIR_NAME,
	DynamicBorder,
	type ExtensionAPI,
	type ExtensionCommandContext,
	getAgentDir,
	getMarkdownTheme,
	parseFrontmatter,
	UserMessageComponent,
	withFileMutationQueue,
} from "@earendil-works/pi-coding-agent";
import {
	Container,
	Key,
	Markdown,
	matchesKey,
	MouseRegion,
	ScrollView,
	type SelectItem,
	SelectList,
	Spacer,
	Text,
} from "@earendil-works/pi-tui";
import { Type } from "typebox";
import { type AgentConfig, type AgentScope, discoverAgents } from "./agents.ts";

const MAX_PARALLEL_TASKS = 8;
const MAX_CONCURRENCY = 4;
const COLLAPSED_ITEM_COUNT = 10;
const PER_TASK_OUTPUT_CAP = 50 * 1024;

function formatTokens(count: number): string {
	if (count < 1000) return count.toString();
	if (count < 10000) return `${(count / 1000).toFixed(1)}k`;
	if (count < 1000000) return `${Math.round(count / 1000)}k`;
	return `${(count / 1000000).toFixed(1)}M`;
}

function formatUsageStats(
	usage: {
		input: number;
		output: number;
		cacheRead: number;
		cacheWrite: number;
		cost: number;
		contextTokens?: number;
		turns?: number;
	},
	model?: string,
	thinking?: string,
): string {
	const parts: string[] = [];
	if (usage.turns) parts.push(`${usage.turns} turn${usage.turns > 1 ? "s" : ""}`);
	if (usage.input) parts.push(`↑${formatTokens(usage.input)}`);
	if (usage.output) parts.push(`↓${formatTokens(usage.output)}`);
	if (usage.cacheRead) parts.push(`R${formatTokens(usage.cacheRead)}`);
	if (usage.cacheWrite) parts.push(`W${formatTokens(usage.cacheWrite)}`);
	if (usage.cost) parts.push(`$${usage.cost.toFixed(4)}`);
	if (usage.contextTokens && usage.contextTokens > 0) {
		parts.push(`ctx:${formatTokens(usage.contextTokens)}`);
	}
	if (model || thinking) parts.push([model, thinking].filter(Boolean).join(":"));
	return parts.join(" ");
}

function formatToolCall(
	toolName: string,
	args: Record<string, unknown>,
	themeFg: (color: any, text: string) => string,
): string {
	const shortenPath = (p: string) => {
		const home = os.homedir();
		return p.startsWith(home) ? `~${p.slice(home.length)}` : p;
	};

	switch (toolName) {
		case "bash": {
			const command = (args.command as string) || "...";
			const preview = command.length > 60 ? `${command.slice(0, 60)}...` : command;
			return themeFg("muted", "$ ") + themeFg("toolOutput", preview);
		}
		case "read": {
			const rawPath = (args.file_path || args.path || "...") as string;
			const filePath = shortenPath(rawPath);
			const offset = args.offset as number | undefined;
			const limit = args.limit as number | undefined;
			let text = themeFg("accent", filePath);
			if (offset !== undefined || limit !== undefined) {
				const startLine = offset ?? 1;
				const endLine = limit !== undefined ? startLine + limit - 1 : "";
				text += themeFg("warning", `:${startLine}${endLine ? `-${endLine}` : ""}`);
			}
			return themeFg("muted", "read ") + text;
		}
		case "write": {
			const rawPath = (args.file_path || args.path || "...") as string;
			const filePath = shortenPath(rawPath);
			const content = (args.content || "") as string;
			const lines = content.split("\n").length;
			let text = themeFg("muted", "write ") + themeFg("accent", filePath);
			if (lines > 1) text += themeFg("dim", ` (${lines} lines)`);
			return text;
		}
		case "edit": {
			const rawPath = (args.file_path || args.path || "...") as string;
			return themeFg("muted", "edit ") + themeFg("accent", shortenPath(rawPath));
		}
		case "ls": {
			const rawPath = (args.path || ".") as string;
			return themeFg("muted", "ls ") + themeFg("accent", shortenPath(rawPath));
		}
		case "find": {
			const pattern = (args.pattern || "*") as string;
			const rawPath = (args.path || ".") as string;
			return themeFg("muted", "find ") + themeFg("accent", pattern) + themeFg("dim", ` in ${shortenPath(rawPath)}`);
		}
		case "grep": {
			const pattern = (args.pattern || "") as string;
			const rawPath = (args.path || ".") as string;
			return (
				themeFg("muted", "grep ") +
				themeFg("accent", `/${pattern}/`) +
				themeFg("dim", ` in ${shortenPath(rawPath)}`)
			);
		}
		default: {
			const argsStr = JSON.stringify(args);
			const preview = argsStr.length > 50 ? `${argsStr.slice(0, 50)}...` : argsStr;
			return themeFg("accent", toolName) + themeFg("dim", ` ${preview}`);
		}
	}
}

interface UsageStats {
	input: number;
	output: number;
	cacheRead: number;
	cacheWrite: number;
	cost: number;
	contextTokens: number;
	turns: number;
}

interface SingleResult {
	agent: string;
	agentSource: "user" | "project" | "unknown";
	task: string;
	exitCode: number;
	messages: Message[];
	stderr: string;
	usage: UsageStats;
	model?: string;
	thinkingLevel?: ThinkingLevel;
	stopReason?: string;
	errorMessage?: string;
	step?: number;
}

interface SubagentDetails {
	mode: "single" | "parallel" | "chain";
	agentScope: AgentScope;
	projectAgentsDir: string | null;
	results: SingleResult[];
}

function getFinalOutput(messages: Message[]): string {
	for (let i = messages.length - 1; i >= 0; i--) {
		const msg = messages[i];
		if (msg.role === "assistant") {
			for (const part of msg.content) {
				if (part.type === "text") return part.text;
			}
		}
	}
	return "";
}

function isFailedResult(result: SingleResult): boolean {
	return result.exitCode !== 0 || result.stopReason === "error" || result.stopReason === "aborted";
}

function getResultOutput(result: SingleResult): string {
	if (isFailedResult(result)) {
		return result.errorMessage || result.stderr || getFinalOutput(result.messages) || "(no output)";
	}
	return getFinalOutput(result.messages) || "(no output)";
}

function truncateParallelOutput(output: string): string {
	const byteLength = Buffer.byteLength(output, "utf8");
	if (byteLength <= PER_TASK_OUTPUT_CAP) return output;

	let truncated = output.slice(0, PER_TASK_OUTPUT_CAP);
	while (Buffer.byteLength(truncated, "utf8") > PER_TASK_OUTPUT_CAP) {
		truncated = truncated.slice(0, -1);
	}
	return `${truncated}\n\n[Output truncated: ${byteLength - Buffer.byteLength(truncated, "utf8")} bytes omitted. Full output preserved in tool details.]`;
}

type DisplayItem =
	| { type: "text"; text: string }
	| { type: "thinking"; text: string }
	| { type: "toolCall"; name: string; args: Record<string, any> };

function getDisplayItems(messages: Message[]): DisplayItem[] {
	const items: DisplayItem[] = [];
	for (const msg of messages) {
		if (msg.role === "assistant") {
			for (const part of msg.content) {
				if (part.type === "text") items.push({ type: "text", text: part.text });
				else if (part.type === "thinking" && part.thinking.trim())
					items.push({ type: "thinking", text: part.thinking });
				else if (part.type === "toolCall") items.push({ type: "toolCall", name: part.name, args: part.arguments });
			}
		}
	}
	return items;
}

function getThinkingBlocks(messages: Message[]): string[] {
	return getDisplayItems(messages).filter((i): i is { type: "thinking"; text: string } => i.type === "thinking").map((i) => i.text);
}

async function mapWithConcurrencyLimit<TIn, TOut>(
	items: TIn[],
	concurrency: number,
	fn: (item: TIn, index: number) => Promise<TOut>,
): Promise<TOut[]> {
	if (items.length === 0) return [];
	const limit = Math.max(1, Math.min(concurrency, items.length));
	const results: TOut[] = new Array(items.length);
	let nextIndex = 0;
	const workers = new Array(limit).fill(null).map(async () => {
		while (true) {
			const current = nextIndex++;
			if (current >= items.length) return;
			results[current] = await fn(items[current], current);
		}
	});
	await Promise.all(workers);
	return results;
}

async function writePromptToTempFile(agentName: string, prompt: string): Promise<{ dir: string; filePath: string }> {
	const tmpDir = await fs.promises.mkdtemp(path.join(os.tmpdir(), "pi-subagent-"));
	const safeName = agentName.replace(/[^\w.-]+/g, "_");
	const filePath = path.join(tmpDir, `prompt-${safeName}.md`);
	await withFileMutationQueue(filePath, async () => {
		await fs.promises.writeFile(filePath, prompt, { encoding: "utf-8", mode: 0o600 });
	});
	return { dir: tmpDir, filePath };
}

function getPiInvocation(args: string[]): { command: string; args: string[] } {
	const currentScript = process.argv[1];
	const isBunVirtualScript = currentScript?.startsWith("/$bunfs/root/");
	if (currentScript && !isBunVirtualScript && fs.existsSync(currentScript)) {
		return { command: process.execPath, args: [currentScript, ...args] };
	}

	const execName = path.basename(process.execPath).toLowerCase();
	const isGenericRuntime = /^(node|bun)(\.exe)?$/.test(execName);
	if (!isGenericRuntime) {
		return { command: process.execPath, args };
	}

	return { command: "pi", args };
}

type OnUpdateCallback = (partial: AgentToolResult<SubagentDetails>) => void;

interface ModelOverride {
	model?: string;
	thinking?: ThinkingLevel;
}

// ---- Live subagent list (Claude-Code-style, below the editor) ----

interface LiveEntry {
	id: number;
	agent: string;
	preview: string;
	model?: string;
	thinking?: string;
	status: "running" | "done" | "error" | "stopped";
	startedAt: number;
}

const VALID_THINKING_LEVELS = new Set(["off", "minimal", "low", "medium", "high", "xhigh", "max"]);

function asThinkingLevel(value: unknown): ThinkingLevel | undefined {
	return typeof value === "string" && VALID_THINKING_LEVELS.has(value)
		? (value as ThinkingLevel)
		: undefined;
}

const liveEntries: LiveEntry[] = [];
let liveCounter = 0;
let widgetSink: { setWidget: (...args: any[]) => void; setStatus: (...args: any[]) => void } | undefined;
let widgetUI: any = null;
let extApi: ExtensionAPI | null = null;

// ---- Attach mode: talk to a worker in the main chat ----
// Click a running worker, Alt+S, or /subagents -> Chat to attach. While
// attached, everything you type goes to the worker and its replies render
// with pi's own message components — the exact same interface. Worker chat
// uses custom entries, so it never pollutes the main agent's context.
const chatBase = new Map<string, Message[]>();
interface AttachedChat {
	key: string;
	agent: string;
	task: string;
	sessionKey: string;
}
let attached: AttachedChat | null = null;
let attachBusy = false;
let attachAbort: AbortController | null = null;
let escUnsub: (() => void) | null = null;

// ---- Interactive chat state (click a worker, or /subagents → Chat) ----
const chatExtra = new Map<string, Message[]>();
interface ChatDispatchContext {
	cwd: string;
	model?: string;
	thinkingLevel?: ThinkingLevel;
}
let lastDispatchCtx: ChatDispatchContext | null = null;

function noteDispatchContext(ctx: any): void {
	try {
		lastDispatchCtx = {
			cwd: ctx.cwd,
			model: ctx.model ? `${ctx.model.provider}/${ctx.model.id}` : undefined,
			thinkingLevel: ctx.thinkingLevel,
		};
	} catch {
		// Never break dispatch for bookkeeping.
	}
}

function attachToRun(run: BrowserRun): void {
	attached = { key: run.key, agent: run.agent, task: run.task, sessionKey: sessionKeyNow() };
	chatBase.set(run.key, [...run.getMessages()]);
	if (!chatExtra.has(run.key)) chatExtra.set(run.key, []);
	refreshAttachStatus();
	injectChatEntry({
		kind: "notice",
		agent: run.agent,
		text: `Now talking to ${run.agent} — type here like normal. Alt+S to switch back. Esc stops a running worker.`,
	});
}

function detachChat(notice?: string): void {
	if (!attached) return;
	const agent = attached.agent;
	attached = null;
	attachBusy = false;
	attachAbort = null;
	refreshAttachStatus();
	injectChatEntry({ kind: "notice", agent, text: notice ?? "Back with the main agent." });
}

function toggleAttachFromWidget(key: string): void {
	if (attached && attached.key === key) {
		detachChat();
		return;
	}
	const run = collectBrowserRuns().find((r) => r.key === key);
	if (!run) {
		try {
			widgetUI?.notify("That run just finished — press Alt+S to pick another.", "info");
		} catch {
		// ignore
		}
		return;
	}
	attachToRun(run);
}

interface ChatEntryData {
	kind: "user" | "worker" | "notice";
	agent: string;
	text?: string;
	messages?: Message[];
	usage?: string;
	imageCount?: number;
}

function injectChatEntry(data: ChatEntryData): void {
	try {
		extApi?.appendEntry("subagent-chat", data);
	} catch {
	// ignore — chat stays usable, just less visible
	}
}

function refreshAttachStatus(): void {
	if (!widgetSink) return;
	try {
		if (attached) widgetSink.setStatus("subagent-attached", `\uD83D\uDCAC ${attached.agent} — Alt+S to return`);
		else widgetSink.setStatus("subagent-attached", undefined);
	} catch {
	// ignore
	}
}

function renderChatEntry(entry: any, _options: any, theme: any): any {
	const data = (entry?.data ?? {}) as ChatEntryData;
	try {
		if (data.kind === "user") {
			if (!data.imageCount) return new UserMessageComponent(data.text ?? "", getMarkdownTheme());
			const userBox = new Container();
			userBox.addChild(new UserMessageComponent(data.text ?? "", getMarkdownTheme()));
			userBox.addChild(new Text(theme.fg("dim", `(${data.imageCount} attached image${data.imageCount === 1 ? "" : "s"})`), 1, 0));
			return userBox;
		}
		if (data.kind === "notice") return new Text(theme.fg("dim", data.text ?? ""), 1, 0);
		const container = new Container();
		for (const m of data.messages ?? []) {
			if ((m as any).role === "assistant") {
				container.addChild(new AssistantMessageComponent(m as any, undefined, getMarkdownTheme()));
			} else if ((m as any).role === "toolResult") {
				const parts = ((m as any).content ?? []).map((p: any) => (p?.type === "text" ? p.text : "[image]")).join("\n");
				const first = ((parts as string).split("\n")[0] ?? "").slice(0, 120);
				const label = (m as any).isError
					? theme.fg("error", `\u2717 ${(m as any).toolName} failed`)
					: theme.fg("success", `\u2713 ${(m as any).toolName}`);
				container.addChild(new Text(`${label} ${theme.fg("toolOutput", first)}`, 0, 0));
			}
		}
		if (data.usage) container.addChild(new Text(theme.fg("dim", data.usage), 0, 0));
		return container;
	} catch {
		return undefined;
	}
}

// ---- Live streaming + image attachments for attach mode ----
// The --mode json wire is delta-only (see docs/json.md): message_update carries
// {contentIndex, delta} without the cumulative message, so this accumulator
// rebuilds the in-progress assistant message. message_end is authoritative.

interface StreamBlock {
	kind: "text" | "thinking" | "toolcall";
	text: string;
	id?: string;
	name?: string;
	argsText?: string;
	toolCall?: any;
}

interface ChatStreamer {
	onEvent: (e: any) => void;
	latestAssistant: () => any;
	toolLines: () => string[];
	hasContent: () => boolean;
}

function createChatStreamer(): ChatStreamer {
	let open: any | null = null;
	let blocks: StreamBlock[] = [];
	const done: any[] = [];
	const runningTools = new Map<string, string>();

	const ensureBlock = (idx: number, kind: StreamBlock["kind"]): StreamBlock => {
		let b = blocks[idx];
		if (!b || b.kind !== kind) {
			b = { kind, text: "" };
			blocks[idx] = b;
		}
		return b;
	};

	const ensureOpen = () => {
		if (!open) {
			open = { role: "assistant", content: [], timestamp: Date.now() };
			blocks = [];
		}
	};

	const syncOpenContent = () => {
		if (!open) return;
		const content: any[] = [];
		for (const b of blocks) {
			if (!b) continue;
			if (b.kind === "text") content.push({ type: "text", text: b.text });
			else if (b.kind === "thinking") {
				if (b.text) content.push({ type: "thinking", thinking: b.text });
			} else if (b.kind === "toolcall") {
				if (b.toolCall) {
					content.push({
						type: "toolCall",
						id: b.toolCall.id ?? b.id ?? "",
						name: b.toolCall.name ?? b.name ?? "tool",
						arguments: b.toolCall.arguments ?? {},
					});
				} else {
					content.push({ type: "toolCall", id: b.id ?? "", name: b.name ?? "tool", arguments: {} });
				}
			}
		}
		open.content = content;
	};

	const onEvent = (e: any) => {
		if (!e || typeof e.type !== "string") return;
		if (e.type === "message_start" && e.message && (e.message as any).role === "assistant") {
			open = { role: "assistant", content: [], timestamp: Date.now() };
			blocks = [];
			return;
		}
		if (e.type === "message_update" && (e as any).assistantMessageEvent) {
			const u = (e as any).assistantMessageEvent;
			if (u.type === "start") {
				ensureOpen();
			return;
			}
			if (u.type === "done" || u.type === "error") {
				// Full message included; adopt it until message_end confirms.
				const full = u.type === "done" ? u.message : u.error;
				if (full) {
					open = { ...(full as any) };
					blocks = [];
				}
				return;
			}
			ensureOpen();
			const idx = typeof u.contentIndex === "number" ? u.contentIndex : 0;
			switch (u.type) {
				case "text_start":
					ensureBlock(idx, "text");
					break;
				case "thinking_start":
					ensureBlock(idx, "thinking");
					break;
				case "toolcall_start": {
					const b = ensureBlock(idx, "toolcall");
					if (typeof u.id === "string") b.id = u.id;
					if (typeof u.toolName === "string") b.name = u.toolName;
					break;
				}
				case "text_delta":
					ensureBlock(idx, "text").text += typeof u.delta === "string" ? u.delta : "";
					break;
				case "thinking_delta":
					ensureBlock(idx, "thinking").text += typeof u.delta === "string" ? u.delta : "";
					break;
				case "toolcall_delta": {
					const b = ensureBlock(idx, "toolcall");
					b.argsText = (b.argsText ?? "") + (typeof u.delta === "string" ? u.delta : "");
					break;
				}
				case "text_end":
					if (typeof u.content === "string") ensureBlock(idx, "text").text = u.content;
					break;
				case "thinking_end":
					if (typeof u.content === "string") ensureBlock(idx, "thinking").text = u.content;
					break;
				case "toolcall_end": {
					const b = ensureBlock(idx, "toolcall");
					if (u.toolCall) b.toolCall = u.toolCall;
					break;
				}
			}
			syncOpenContent();
			return;
		}
		if (e.type === "message_end" && e.message) {
			if ((e.message as any).role === "assistant") done.push(e.message);
			// Authoritative copy is in the result; drop the partial to avoid doubling.
			open = null;
			blocks = [];
			return;
		}
		if (e.type === "tool_result_end" && e.message) {
			done.push(e.message);
			const nm = (e.message as any).toolName;
			if (typeof nm === "string") {
				for (const [id, name] of [...runningTools]) if (name === nm) runningTools.delete(id);
			}
			return;
		}
		if (e.type === "tool_execution_start" && (e as any).toolCallId) {
			runningTools.set(String((e as any).toolCallId), String((e as any).toolName ?? "tool"));
			return;
		}
		if (e.type === "tool_execution_end" && (e as any).toolCallId) {
			runningTools.delete(String((e as any).toolCallId));
		}
	};

	const latestAssistant = () => {
		if (open && Array.isArray(open.content) && open.content.length > 0) return open;
		for (let i = done.length - 1; i >= 0; i--) {
			if ((done[i] as any).role === "assistant") return done[i];
		}
		return open ?? { role: "assistant", content: [], timestamp: Date.now() };
	};

	const toolLines = (): string[] => {
		const lines: string[] = [];
		for (const name of runningTools.values()) lines.push(`... ${name} (running)`);
		for (const m of done) {
			if ((m as any).role === "toolResult") {
				lines.push(`${(m as any).isError ? "x" : "v"} ${(m as any).toolName}`);
			}
		}
		return lines;
	};

	const hasContent = () => done.length > 0 || (open && Array.isArray(open.content) && open.content.length > 0);

	return { onEvent, latestAssistant, toolLines, hasContent };
}

const IMAGE_EXT_BY_MIME: Record<string, string> = {
	"image/png": "png",
	"image/jpeg": "jpg",
	"image/jpg": "jpg",
	"image/gif": "gif",
	"image/webp": "webp",
};

interface PreparedImages {
	files: { path: string; mimeType: string }[];
	dir: string | null;
	skipped: number;
}

function writeInputImagesToTemp(images: any): PreparedImages {
	const list = Array.isArray(images) ? images : [];
	const usable = list.filter(
		(im: any) =>
			im && im.type === "image" && typeof im.data === "string" && im.data.length > 0 && typeof im.mimeType === "string" && IMAGE_EXT_BY_MIME[im.mimeType],
	);
	if (usable.length === 0) return { files: [], dir: null, skipped: list.length };
	let dir: string;
	try {
		dir = fs.mkdtempSync(path.join(os.tmpdir(), "pi-subagent-img-"));
	} catch {
		return { files: [], dir: null, skipped: list.length };
	}
	try {
		fs.chmodSync(dir, 0o700);
	} catch {
		// ignore
	}
	const files: PreparedImages["files"] = [];
	let skipped = list.length - usable.length;
	usable.forEach((im: any, i: number) => {
		try {
			const p = path.join(dir, `img-${i}.${IMAGE_EXT_BY_MIME[im.mimeType]}`);
			fs.writeFileSync(p, Buffer.from(im.data, "base64"), { mode: 0o600 });
			files.push({ path: p, mimeType: im.mimeType });
		} catch {
			skipped++;
		}
	});
	if (files.length === 0) {
		try {
			fs.rmSync(dir, { recursive: true, force: true });
		} catch {
			// ignore
		}
		return { files, dir: null, skipped };
	}
	return { files, dir, skipped };
}

function workerModelSupportsImages(ctx: any, modelStr: string | undefined): boolean | null {
	try {
		const avail = ctx?.modelRegistry?.getAvailable?.();
		if (!Array.isArray(avail)) return null;
		const want = String(modelStr ?? "");
		const wantId = want.includes("/") ? want.split("/").pop() ?? want : want;
		const hit = (avail as any[]).find((m: any) => {
			const full = `${m?.provider}/${m?.id}`;
			return full === want || String(m?.id ?? "") === wantId;
		});
		if (!hit || !Array.isArray((hit as any).input)) return null;
		return ((hit as any).input as string[]).includes("image");
	} catch {
		return null;
	}
}

// Esc aborts an in-flight worker turn (like Esc aborts the main agent).
// Never consumes: core Esc behavior (clear editor, abort main turn) still applies.
function onTerminalKeyForAbort(data: string): { consume?: boolean } | undefined {
	try {
		if (!attached || !attachBusy || !attachAbort) return undefined;
		if (!matchesKey(data, Key.escape)) return undefined;
		try {
			attachAbort.abort();
		} catch {
		// ignore
		}
	} catch {
	// ignore
	}
	return undefined;
}

async function onSubagentInput(event: any, ctx: any): Promise<any> {
	if (!attached) return;
	if (!event || event.source === "extension") return;
	if (attached.sessionKey !== sessionKeyNow()) {
		detachChat();
		return;
	}
	const rawText = typeof event.text === "string" ? event.text : "";
	const prepared = writeInputImagesToTemp((event as any).images);
	let text = rawText;
	if (!text.trim() && prepared.files.length === 0) {
		if (prepared.skipped > 0) {
			try {
				ctx.ui.notify(`${prepared.skipped} image(s) could not be used (unsupported type).`, "warning");
			} catch {
			// ignore
			}
		}
		return { action: "handled" };
	}
	if (!text.trim()) text = "Please describe the attached image(s) and answer any question about them.";
	noteDispatchContext(ctx);
	if (attachBusy) {
		try {
			ctx.ui.setEditorText(text);
			ctx.ui.notify("Worker is still thinking — your message is back in the editor.", "info");
		} catch {
		// ignore
		}
		return { action: "handled" };
	}
	const att = attached;
	attachBusy = true;
	const ctrl = new AbortController();
	attachAbort = ctrl;
	try {
		try {
			widgetSink?.setStatus("subagent-attached", `\uD83D\uDCAC ${att.agent} thinking… (esc stops)`);
		} catch {
		// ignore
		}
		injectChatEntry({ kind: "user", agent: att.agent, text, imageCount: prepared.files.length > 0 ? prepared.files.length : undefined });
		const base = chatBase.get(att.key) ?? [];
		const extra = chatExtra.get(att.key) ?? [];
		const discovery = discoverAgents(ctx.cwd, "both");
		const agents = discovery.agents;
		const cfg = agents.find((a) => a.name === att.agent);
		if (!cfg) {
			injectChatEntry({ kind: "notice", agent: att.agent, text: `Unknown agent "${att.agent}". Detaching.` });
			detachChat();
			return { action: "handled" };
		}
		let trusted = true;
		try {
			trusted = ctx.isProjectTrusted();
		} catch {
			trusted = true;
		}
		if (cfg.source === "project" && !trusted) {
			injectChatEntry({ kind: "notice", agent: att.agent, text: "Project-local agent is not trusted here. Detaching." });
			detachChat();
			return { action: "handled" };
		}
		if (prepared.skipped > 0) {
			injectChatEntry({ kind: "notice", agent: att.agent, text: `${prepared.skipped} image(s) skipped (unsupported type).` });
		}
		const modelStr = cfg.model ?? lastDispatchCtx?.model;
		const imgCapable = prepared.files.length > 0 ? workerModelSupportsImages(ctx, modelStr) : null;
		const canRead = !cfg.tools || cfg.tools.includes("read");
		if (prepared.files.length > 0 && imgCapable === false && !canRead) {
			injectChatEntry({ kind: "notice", agent: att.agent, text: "This worker model may not see images, and it has no read tool — describing them may fail." });
		}
		const streamer = createChatStreamer();
		const liveBox = new Container();
		const liveAssistant = new AssistantMessageComponent(undefined, undefined, getMarkdownTheme());
		const liveTools = new Text("", 0, 0);
		liveBox.addChild(liveAssistant);
		liveBox.addChild(liveTools);
		let lastFlush = 0;
		const flushLive = (force: boolean) => {
			const now = Date.now();
			if (!force && now - lastFlush < 125) return;
			lastFlush = now;
			try {
				liveAssistant.updateContent(streamer.latestAssistant(), true);
			} catch {
			// ignore
			}
			try {
				liveTools.setText(streamer.toolLines().join("\n"));
			} catch {
			// ignore
			}
			try {
				liveBox.invalidate();
			} catch {
			// ignore
			}
			try {
				ctx.ui.setWidget("subagent-live", () => liveBox, { placement: "belowEditor" });
			} catch {
			// ignore
			}
		};
		const clearLive = () => {
			try {
				ctx.ui.setWidget("subagent-live", undefined);
			} catch {
			// ignore
			}
		};
		const onJsonEvent = (e: any) => {
			try {
				streamer.onEvent(e);
			} catch {
			// ignore
			}
			if (e && (e.type === "message_end" || e.type === "tool_result_end" || e.type === "turn_end" || e.type === "agent_end")) flushLive(true);
			else flushLive(false);
		};
		let result;
		try {
			result = await runSingleAgent(
				ctx.cwd,
				{ model: lastDispatchCtx?.model, thinkingLevel: lastDispatchCtx?.thinkingLevel },
				{},
				agents,
				att.agent,
				buildChatFollowupPrompt({ task: att.task, getMessages: () => [...base, ...extra] } as BrowserRun, extra, text, prepared.files),
				undefined,
				undefined,
				ctrl.signal,
				undefined,
				(results) => ({
					mode: "single" as const,
					agentScope: "both" as const,
					projectAgentsDir: discovery.projectAgentsDir,
					results,
				}),
				{ onJsonEvent, imageAtArgs: prepared.files.map((f) => `@${f.path}`), imageTmpDir: prepared.dir },
			);
		} catch (e) {
			if (ctrl.signal.aborted) {
				injectChatEntry({ kind: "notice", agent: att.agent, text: "Worker stopped." });
				return { action: "handled" };
			}
			throw e;
		} finally {
			clearLive();
		}
		chatExtra.set(att.key, [...extra, { role: "user", content: text, timestamp: Date.now() } as unknown as Message, ...result.messages]);
		if (result.exitCode !== 0 && result.messages.length === 0) {
			injectChatEntry({ kind: "notice", agent: att.agent, text: `Worker failed: ${((result.errorMessage || result.stderr || "error") as string).slice(0, 300)}` });
		} else {
			injectChatEntry({
				kind: "worker",
				agent: att.agent,
				messages: result.messages,
				usage: formatUsageStats(result.usage, result.model, result.thinkingLevel),
			});
		}
	} finally {
		attachBusy = false;
		if (attachAbort === ctrl) attachAbort = null;
		refreshAttachStatus();
	}
	return { action: "handled" };
}

function shortModelName(model: string | undefined): string {
	if (!model) return "";
	const base = model.includes("/") ? (model.split("/").pop() ?? model) : model;
	return base.length > 28 ? `${base.slice(0, 28)}…` : base;
}

function pruneLiveEntries(): void {
	clearFinishedEntries();
}

function clearFinishedEntries(): void {
	for (let i = liveEntries.length - 1; i >= 0; i--) {
		if (liveEntries[i].status !== "running") liveEntries.splice(i, 1);
	}
}

// ---- Foreground run history (powers the /subagents browser) ----

interface HistoryRecord {
	result: SingleResult;
	sessionKey: string;
	finishedAt: number;
}

const MAX_HISTORY = 20;
const runHistory: HistoryRecord[] = [];
// In-flight foreground runs (liveId -> result object mutated by streaming updates).
const inflightForeground = new Map<number, { result: SingleResult; sessionKey: string; startedAt: number }>();

function sessionKeyNow(): string {
	return currentSubagentSessionKey ?? "_unscoped";
}

function recordHistory(result: SingleResult, sessionKey?: string): void {
	runHistory.push({ result, sessionKey: sessionKey ?? sessionKeyNow(), finishedAt: Date.now() });
	while (runHistory.length > MAX_HISTORY) runHistory.shift();
}

function refreshSubagentWidget(): void {
	if (!widgetSink) return;
	try {
		// Auto-dismiss: only running workers stay visible. Finished ones remain
		// in runHistory (/subagents) and bgHandles (subagent_tasks) but leave the command line.
		// Rows are clickable in fullscreen mode: click opens a chat with that worker.
		const rows: WidgetRow[] = [
			...liveEntries.filter((e) => e.status === "running").map((e): WidgetRow => ({
				key: `live-${e.id}`,
				agent: e.agent,
				preview: e.preview,
				model: e.model,
				thinking: e.thinking,
				startedAt: e.startedAt,
			})),
			...[...bgHandles.values()]
				.filter((h) => h.status === "running")
				.map((h): WidgetRow => ({
					key: `detached-${h.handle}`,
					agent: h.agent,
					preview: `${h.preview} [${h.handle}]`,
					model: h.model,
					thinking: h.thinking,
					startedAt: h.startedAt,
				})),
		].slice(-8);
		if (rows.length === 0) {
			widgetSink.setWidget("subagent", undefined);
			widgetSink.setStatus("subagent", undefined);
			return;
		}
		widgetSink.setWidget("subagent", (_tui: unknown, theme: any) => buildSubagentWidget(rows, theme), { placement: "belowEditor" });
		widgetSink.setStatus(
			"subagent",
			`▶ ${rows.length} subagent${rows.length > 1 ? "s" : ""}`,
		);
	} catch {
		// The widget must never break a dispatch.
	}
}

interface WidgetRow {
	key: string;
	agent: string;
	preview: string;
	model?: string;
	thinking?: string;
	startedAt: number;
}

function buildSubagentWidget(rows: WidgetRow[], theme: any): any {
	const container = new Container();
	for (const r of rows) {
		const spec = shortModelName(r.model) + (r.thinking ? `:${r.thinking}` : "");
		const elapsed = `${Math.round((Date.now() - r.startedAt) / 1000)}s`;
		const line =
			`${theme.fg("success", "▶")} ${theme.fg("toolTitle", theme.bold(r.agent))}` +
			`${spec ? theme.fg("dim", ` (${spec})`) : ""} ${theme.fg("toolOutput", r.preview)}` +
			` ${theme.fg("dim", `· ${elapsed}`)}`;
		const key = r.key;
		container.addChild(
			new MouseRegion(new Text(line, 0, 0), (event: any) => {
				if (event.type !== "click" || event.button !== "left") return undefined;
				toggleAttachFromWidget(key);
				return { handled: true };
			}),
		);
	}
	return {
		render: (w: number) => container.render(w),
		invalidate: () => container.invalidate(),
		handleMouse: (e: any) => {
			try {
				return (container as any).handleMouse?.(e);
			} catch {
				return undefined;
			}
		},
	};
}

function markLiveEntry(id: number, status: LiveEntry["status"]): void {
	const idx = liveEntries.findIndex((e) => e.id === id);
	if (idx >= 0) {
		if (status === "running") liveEntries[idx].status = status;
		else liveEntries.splice(idx, 1);
	}
	pruneLiveEntries();
	refreshSubagentWidget();
}

function attachWidgetSink(ui: unknown, hasUI: boolean): void {
	if (!hasUI) return;
	const sink = ui as { setWidget: (...args: any[]) => void; setStatus: (...args: any[]) => void } | undefined;
	if (sink && typeof sink.setWidget === "function") {
		widgetSink = sink;
		widgetUI = ui;
	}
}

// ---- Async (detached) subagents: dispatch returns handles, poll via subagent_tasks ----

interface BgHandle {
	handle: string;
	agent: string;
	agentSource: "user" | "project" | "unknown";
	preview: string;
	task: string;
	model?: string;
	thinking?: string;
	status: "running" | "done" | "error" | "stopped";
	startedAt: number;
	endedAt?: number;
	exitCode?: number;
	messages: Message[];
	stderr: string;
	usage: UsageStats;
	stopReason?: string;
	errorMessage?: string;
	proc?: ChildProcess;
	pid?: number;
	stopRequested: boolean;
	tmpPromptDir: string | null;
	tmpPromptPath: string | null;
	// Pinned at dispatch so a finish after a session switch still persists
	// into the owning session's dir, not the newly active one.
	sessionKey: string;
	notified: boolean;
}

const bgHandles = new Map<string, BgHandle>();
let bgCounter = 0;
// Per-session isolation: detached subagent handles are scoped to the pi session
// that spawned them. Legacy global dir (~/.pi/agent/subagent-bg/handles) is
// intentionally ignored so sessions never see each other's handles.
let currentSubagentSessionKey: string | undefined = undefined;

function getCtxSessionId(ctx: unknown): string | null {
	try {
		const c = ctx as { sessionManager?: { getSessionId?: () => string } };
		const id = c?.sessionManager?.getSessionId?.();
		return typeof id === "string" && id.length > 0 ? id : null;
	} catch {
		return null;
	}
}

function resolveModelThinking(
	agent: AgentConfig,
	override: ModelOverride,
	dispatchDefaults: DispatchDefaults,
): { model: string | undefined; thinking: ThinkingLevel | undefined } {
	const model = override.model ?? agent.model ?? dispatchDefaults.model;
	const modelPinned = !override.model && !!agent.model;
	const explicitThinking = override.thinking ?? asThinkingLevel(agent.thinking);
	return { model, thinking: explicitThinking ?? (!modelPinned ? dispatchDefaults.thinkingLevel : undefined) };
}

function bgFailed(h: BgHandle): boolean {
	return h.status === "error" || h.status === "stopped" || (h.exitCode !== undefined && h.exitCode !== 0);
}

function bgSummary(h: BgHandle): object {
	return {
		handle: h.handle,
		agent: h.agent,
		preview: h.preview,
		model: h.model,
		thinking: h.thinking,
		status: h.status,
		exitCode: h.exitCode,
		elapsedMs: (h.endedAt ?? Date.now()) - h.startedAt,
		turns: h.usage.turns,
	};
}

function notifyBgDone(label: string, status: string): void {
	try {
		process.stdout.write(`\x1b]777;notify;pi subagent;${label}: ${status}\x07`);
	} catch {
		// Best effort only.
	}
}

// Detached completions notify the main session — unlike foreground runs,
// nobody is awaiting them. Steer + triggerTurn interrupts an idle agent but
// queues politely behind a running turn. Exactly-once per handle per process;
// returning to a session with finished workers announces the missed ones.
function notifyMainAgent(h: BgHandle): void {
	if (h.notified) return;
	h.notified = true;
	try {
		if (!extApi) return;
		if (h.sessionKey !== sessionKeyNow()) return;
		const elapsed = `${Math.max(0, Math.round(((h.endedAt ?? Date.now()) - h.startedAt) / 1000))}s`;
		const out = getFinalOutput(h.messages) || h.errorMessage || h.stderr || "(no output)";
		const excerpt = out.length > 800 ? `${out.slice(0, 800)}…` : out;
		const icon = h.status === "done" ? "✓" : h.status === "stopped" ? "■" : "✗";
		extApi.sendMessage(
			{
				customType: "subagent-done",
				content:
					`${icon} Detached subagent finished: ${h.agent} (${h.handle}) — ${h.status} after ${elapsed}, ${h.usage.turns} turn${h.usage.turns === 1 ? "" : "s"}.\n` +
					`Output:\n${excerpt}\n` +
					`(Full output: subagent_tasks { action: "logs" | "collect", handle: "${h.handle}" }.)`,
				display: true,
				details: { handle: h.handle, agent: h.agent, status: h.status },
			},
			{ triggerTurn: true },
		);
	} catch {
	// Notification must never break finalization.
	}
}

async function startDetached(
	defaultCwd: string,
	dispatchDefaults: DispatchDefaults,
	agents: AgentConfig[],
	agentName: string,
	task: string,
	cwd: string | undefined,
	override: ModelOverride,
): Promise<BgHandle> {
	const handle = `sa-${process.pid}-${++bgCounter}`;
	const sessionKey = currentSubagentSessionKey ?? "_unscoped";
	const h: BgHandle = {
		handle,
		agent: agentName,
		agentSource: "unknown",
		preview: task.length > 48 ? `${task.slice(0, 48)}…` : task,
		task,
		status: "running",
		startedAt: Date.now(),
		messages: [],
		stderr: "",
		usage: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0, cost: 0, contextTokens: 0, turns: 0 },
		stopRequested: false,
		tmpPromptDir: null,
		tmpPromptPath: null,
		sessionKey,
		notified: false,
	};
	const agent = agents.find((a) => a.name === agentName);
	if (!agent) {
		h.status = "error";
		h.endedAt = Date.now();
		h.errorMessage = `Unknown agent: "${agentName}".`;
		writeHandleState(h);
		bgHandles.set(handle, h);
		refreshSubagentWidget();
		return h;
	}
	h.agentSource = agent.source;
	const { model, thinking } = resolveModelThinking(agent, override, dispatchDefaults);
	h.model = model;
	h.thinking = thinking;
	const args: string[] = ["--mode", "json", "-p", "--no-session"];
	if (model) args.push("--model", model);
	if (thinking) args.push("--thinking", thinking);
	if (agent.tools && agent.tools.length > 0) args.push("--tools", agent.tools.join(","));
	const hdir = handleDirFor(handle, h.sessionKey);
	try {
		if (!hdir) throw new Error("state dir unavailable");
		fs.mkdirSync(hdir, { recursive: true });
		if (agent.systemPrompt.trim()) {
			const promptPath = path.join(hdir, "system-prompt.md");
			fs.writeFileSync(promptPath, agent.systemPrompt, { encoding: "utf-8", mode: 0o600 });
			args.push("--append-system-prompt", promptPath);
		}
	} catch (e) {
		h.status = "error";
		h.endedAt = Date.now();
		h.errorMessage = e instanceof Error ? e.message : String(e);
		writeHandleState(h);
		bgHandles.set(handle, h);
		refreshSubagentWidget();
		return h;
	}
	args.push(`Task: ${task}`);
	writeHandleState(h);
	bgHandles.set(handle, h);
	const invocation = getPiInvocation(args);
	const outPath = hdir ? path.join(hdir, "out.jsonl") : null;
	const errPath = hdir ? path.join(hdir, "err.log") : null;
	let outFd: number | null = null;
	let errFd: number | null = null;
	try {
		if (outPath) outFd = fs.openSync(outPath, "a");
		if (errPath) errFd = fs.openSync(errPath, "a");
	} catch {
		outFd = null;
		errFd = null;
	}
	let proc: ChildProcess;
	let buffer = "";
	if (outFd !== null && errFd !== null) {
		// File-backed: the child survives our exit and a later session reattaches by pid.
		proc = spawn(invocation.command, invocation.args, {
			cwd: cwd ?? defaultCwd,
			shell: false,
			stdio: ["ignore", outFd, errFd],
			detached: true,
		});
		for (const fd of [outFd, errFd]) {
			try {
				fs.closeSync(fd);
			} catch {
				/* the child holds its own fds */
			}
		}
		try {
			proc.unref();
		} catch {
			/* ignore */
		}
	} else {
		// No state dir: pipe fallback, in-memory only (dies with us).
		proc = spawn(invocation.command, invocation.args, {
			cwd: cwd ?? defaultCwd,
			shell: false,
			stdio: ["ignore", "pipe", "pipe"],
		});
		proc.stdout.on("data", (data) => {
			buffer += data.toString();
			const lines = buffer.split("\n");
			buffer = lines.pop() || "";
			for (const line of lines) processBgLine(h, line);
		});
		proc.stderr.on("data", (data) => {
			h.stderr += data.toString();
		});
	}
	h.proc = proc;
	h.pid = proc.pid;
	writeHandleState(h);
	if (outFd !== null) {
		replayLog(h);
		startWatcher(h);
	}
	proc.on("close", (code) => {
		if (buffer.trim()) processBgLine(h, buffer);
		drainTail(h);
		stopTailer(h.handle);
		h.endedAt = Date.now();
		h.exitCode = code ?? 1;
		h.status = h.stopRequested ? "stopped" : code === 0 ? "done" : "error";
		writeHandleState(h);
		notifyBgDone(`${h.agent} (${h.handle})`, h.status);
		refreshSubagentWidget();
		notifyMainAgent(h);
	});
	proc.on("error", () => {
		drainTail(h);
		stopTailer(h.handle);
		h.endedAt = Date.now();
		h.status = "error";
		writeHandleState(h);
		refreshSubagentWidget();
		notifyMainAgent(h);
	});
	refreshSubagentWidget();
	return h;
}

function stateRootFor(key: string | undefined): string | null {
	try {
		const base = path.join(getAgentDir(), "subagent-bg", "sessions");
		return path.join(base, key ?? "_unscoped");
	} catch {
		return null;
	}
}

function stateRoot(): string | null {
	return stateRootFor(currentSubagentSessionKey);
}

function handlesDirFor(key: string | undefined): string | null {
	const r = stateRootFor(key);
	return r ? path.join(r, "handles") : null;
}

function handlesDir(): string | null {
	return handlesDirFor(currentSubagentSessionKey);
}

function handleDirFor(handle: string, key: string | undefined): string | null {
	const d = handlesDirFor(key);
	return d ? path.join(d, handle) : null;
}

function handleDir(handle: string): string | null {
	return handleDirFor(handle, currentSubagentSessionKey);
}

function writeHandleState(h: BgHandle): void {
	const dir = handleDirFor(h.handle, h.sessionKey);
	if (!dir) return;
	try {
		fs.mkdirSync(dir, { recursive: true });
		fs.writeFileSync(
			path.join(dir, "handle.json"),
			JSON.stringify({
				version: 1,
				handle: h.handle,
				agent: h.agent,
				agentSource: h.agentSource,
				preview: h.preview,
				task: h.task,
				model: h.model ?? null,
				thinking: h.thinking ?? null,
				status: h.status,
				startedAt: h.startedAt,
				endedAt: h.endedAt ?? null,
				exitCode: h.exitCode ?? null,
				pid: h.pid ?? null,
			}),
			"utf8",
		);
	} catch {
		// Persistence is best-effort; dispatch still works in-memory.
	}
}

function readHandleState(handle: string): any | null {
	const dir = handleDir(handle);
	if (!dir) return null;
	try {
		const raw = fs.readFileSync(path.join(dir, "handle.json"), "utf8");
		const st = JSON.parse(raw);
		if (!st || st.handle !== handle) return null;
		return st;
	} catch {
		return null;
	}
}

function pidAlive(pid: number): boolean {
	try {
		process.kill(pid, 0);
		return true;
	} catch {
		return false;
	}
}

function processBgLine(h: BgHandle, line: string): void {
	if (!line.trim()) return;
	let event: any;
	try {
		event = JSON.parse(line);
	} catch {
		return;
	}
	if (event.type === "message_end" && event.message) {
		const msg = event.message as Message;
		h.messages.push(msg);
		if (msg.role === "assistant") {
			h.usage.turns++;
			const usage = msg.usage;
			if (usage) {
				h.usage.input += usage.input || 0;
				h.usage.output += usage.output || 0;
				h.usage.cacheRead += usage.cacheRead || 0;
				h.usage.cacheWrite += usage.cacheWrite || 0;
				h.usage.cost += usage.cost?.total || 0;
				h.usage.contextTokens = usage.totalTokens || 0;
			}
			if (!h.model && msg.model) h.model = msg.model;
			if (msg.stopReason) h.stopReason = msg.stopReason;
			if (msg.errorMessage) h.errorMessage = msg.errorMessage;
		}
		refreshSubagentWidget();
	}
	if (event.type === "tool_result_end" && event.message) {
		h.messages.push(event.message as Message);
		refreshSubagentWidget();
	}
}

interface TailState {
	fd: number;
	offset: number;
	leftover: string;
	timer?: ReturnType<typeof setInterval>;
}

const tailers = new Map<string, TailState>();

function stopTailer(handle: string): void {
	const t = tailers.get(handle);
	if (!t) return;
	tailers.delete(handle);
	if (t.timer) {
		try {
			clearInterval(t.timer);
		} catch {
			/* gone */
		}
	}
	try {
		fs.closeSync(t.fd);
	} catch {
		/* gone */
	}
}

function readNew(t: TailState, h: BgHandle): void {
	let size = 0;
	try {
		size = fs.fstatSync(t.fd).size;
	} catch {
		return;
	}
	if (size < t.offset) t.offset = 0;
	if (size === t.offset) return;
	const buf = Buffer.alloc(size - t.offset);
	let n = 0;
	try {
		n = fs.readSync(t.fd, buf, 0, buf.length, t.offset);
	} catch {
		return;
	}
	t.offset += n;
	const text = t.leftover + buf.slice(0, n).toString("utf8");
	const parts = text.split("\n");
	t.leftover = parts.pop() ?? "";
	for (const line of parts) processBgLine(h, line);
}

function drainTail(h: BgHandle): void {
	const t = tailers.get(h.handle);
	if (!t) return;
	readNew(t, h);
	if (t.leftover.trim()) {
		processBgLine(h, t.leftover);
		t.leftover = "";
	}
}

function replayLog(h: BgHandle): void {
	const dir = handleDirFor(h.handle, h.sessionKey);
	if (!dir) return;
	let fd = -1;
	try {
		fd = fs.openSync(path.join(dir, "out.jsonl"), "r");
		const size = fs.fstatSync(fd).size;
		const cap = 8 * 1024 * 1024;
		let start = 0;
		if (size > cap) start = size - cap;
		const buf = Buffer.alloc(Math.max(0, size - start));
		if (buf.length > 0) fs.readSync(fd, buf, 0, buf.length, start);
		let chunkText = buf.toString("utf8");
		if (start > 0) chunkText = chunkText.slice(chunkText.indexOf("\n") + 1);
		for (const line of chunkText.split("\n")) processBgLine(h, line);
	} catch {
		// Partial replay is fine.
	} finally {
		if (fd >= 0) {
			try {
				fs.closeSync(fd);
			} catch {
				/* ignore */
			}
		}
	}
}

function startWatcher(h: BgHandle): void {
	stopTailer(h.handle);
	const dir = handleDirFor(h.handle, h.sessionKey);
	if (!dir) return;
	let fd = -1;
	try {
		fd = fs.openSync(path.join(dir, "out.jsonl"), "r");
	} catch {
		return;
	}
	let size = 0;
	try {
		size = fs.fstatSync(fd).size;
	} catch {
		try {
			fs.closeSync(fd);
		} catch {
			/* ignore */
		}
		return;
	}
	const st: TailState = { fd, offset: size, leftover: "" };
	try {
		st.timer = setInterval(() => readNew(st, h), 250);
		st.timer.unref();
	} catch {
		/* timers must never break dispatch */
	}
	tailers.set(h.handle, st);
}

const livenessTimers = new Map<string, ReturnType<typeof setInterval>>();

function stopLiveness(handle: string): void {
	const t = livenessTimers.get(handle);
	if (!t) return;
	livenessTimers.delete(handle);
	try {
		clearInterval(t);
	} catch {
		/* gone */
	}
}

function clearSubagentSessionState(): void {
	for (const handle of [...bgHandles.keys()]) stopTailer(handle);
	for (const handle of [...livenessTimers.keys()]) stopLiveness(handle);
	// Do not kill procs: detached children keep running. Their state stays in
	// the old session dir and reattaches when that session becomes active again.
	bgHandles.clear();
}

function stopDetached(h: BgHandle): void {
	h.stopRequested = true;
	try {
		if (h.proc) h.proc.kill("SIGTERM");
		else if (h.pid !== undefined) process.kill(h.pid, "SIGTERM");
		const proc = h.proc;
		const pid = h.pid;
		const timer = setTimeout(() => {
			try {
				const cur = bgHandles.get(h.handle);
				if (cur && cur.status === "running") {
					if (proc) proc.kill("SIGKILL");
					else if (pid !== undefined) process.kill(pid, "SIGKILL");
				}
			} catch {
				/* already gone */
			}
		}, 3000);
		try {
			timer.unref();
		} catch {
			/* ignore */
		}
	} catch {
		/* already gone; close handler finalizes */
		writeHandleState(h);
	}
	refreshSubagentWidget();
}

function forgetDetached(h: BgHandle): void {
	bgHandles.delete(h.handle);
	stopTailer(h.handle);
	stopLiveness(h.handle);
	try {
		const dir = handleDirFor(h.handle, h.sessionKey);
		if (dir) fs.rmSync(dir, { recursive: true, force: true });
	} catch {
		/* best effort */
	}
	pruneLiveEntries();
	refreshSubagentWidget();
}

function switchSubagentSession(sessionId: string | null): void {
	const next = sessionId ?? "_unscoped";
	if (currentSubagentSessionKey === next) return;
	if (currentSubagentSessionKey !== undefined) clearSubagentSessionState();
	currentSubagentSessionKey = next;
	reconcileBgHandles();
	refreshSubagentWidget();
}

function startLiveness(h: BgHandle, pid: number): void {
	stopLiveness(h.handle);
	let timer: ReturnType<typeof setInterval>;
	timer = setInterval(() => {
		if (pidAlive(pid)) return;
		stopLiveness(h.handle);
		// Final sync read before closing: the child may have written after our last tick.
		const t = tailers.get(h.handle);
		if (t) {
			readNew(t, h);
			if (t.leftover.trim()) processBgLine(h, t.leftover);
		}
		stopTailer(h.handle);
		if (h.status === "running") {
			h.endedAt = Date.now();
			h.status = "done";
			h.errorMessage = (h.errorMessage ? h.errorMessage + "\n" : "") + "[process exited while the session was away; exit code unknown]";
			writeHandleState(h);
			refreshSubagentWidget();
			notifyMainAgent(h);
		}
	}, 2000);
	try {
		timer.unref();
	} catch {
		/* ignore */
	}
	livenessTimers.set(h.handle, timer);
}

function reconcileBgHandles(): void {
	const dir = handlesDir();
	if (!dir) return;
	let names: string[] = [];
	try {
		names = fs.readdirSync(dir);
	} catch {
		return;
	}
	for (const name of names) {
		if (bgHandles.has(name)) continue;
		const st = readHandleState(name);
		if (!st) continue;
		const h: BgHandle = {
			handle: st.handle,
			agent: st.agent ?? "worker",
			agentSource: st.agentSource ?? "unknown",
			preview: st.preview ?? st.task ?? name,
			task: st.task ?? "",
			model: st.model ?? undefined,
			thinking: st.thinking ?? undefined,
			status: "running",
			startedAt: st.startedAt ?? Date.now(),
			endedAt: st.endedAt ?? undefined,
			exitCode: st.exitCode ?? undefined,
			messages: [],
			stderr: "",
			usage: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0, cost: 0, contextTokens: 0, turns: 0 },
			stopRequested: false,
			tmpPromptDir: null,
			tmpPromptPath: null,
			pid: st.pid ?? undefined,
			sessionKey: currentSubagentSessionKey ?? "_unscoped",
			notified: false,
		};
		try {
			const errText = fs.readFileSync(path.join(dir, name, "err.log"), "utf8");
			h.stderr = errText.length > 65536 ? errText.slice(-65536) : errText;
		} catch {
			/* no stderr captured */
		}
		bgHandles.set(name, h);
		if (st.status === "running" && h.pid !== undefined && pidAlive(h.pid)) {
			replayLog(h);
			startWatcher(h);
			startLiveness(h, h.pid);
		} else if (st.status === "running") {
			replayLog(h);
			h.endedAt = h.endedAt ?? Date.now();
			h.status = "done";
			h.errorMessage = "[process exited while the session was away; exit code unknown]";
			writeHandleState(h);
			notifyMainAgent(h);
		} else {
			h.status = st.status;
			h.endedAt = st.endedAt ?? undefined;
			h.exitCode = st.exitCode ?? undefined;
			replayLog(h);
			notifyMainAgent(h);
	}
	}
	pruneLiveEntries();
	refreshSubagentWidget();
}

interface DispatchDefaults {
	model?: string;
	thinkingLevel?: ThinkingLevel;
}

async function runSingleAgent(
	defaultCwd: string,
	dispatchDefaults: DispatchDefaults,
	override: ModelOverride,
	agents: AgentConfig[],
	agentName: string,
	task: string,
	cwd: string | undefined,
	step: number | undefined,
	signal: AbortSignal | undefined,
	onUpdate: OnUpdateCallback | undefined,
	makeDetails: (results: SingleResult[]) => SubagentDetails,
	runOpts?: { onJsonEvent?: (e: any) => void; imageAtArgs?: string[]; imageTmpDir?: string | null },
): Promise<SingleResult> {
	const agent = agents.find((a) => a.name === agentName);

	if (!agent) {
		const available = agents.map((a) => `"${a.name}"`).join(", ") || "none";
		const missing: SingleResult = {
			agent: agentName,
			agentSource: "unknown",
			task,
			exitCode: 1,
			messages: [],
			stderr: `Unknown agent: "${agentName}". Available agents: ${available}.`,
			usage: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0, cost: 0, contextTokens: 0, turns: 0 },
			step,
		};
		recordHistory(missing);
		return missing;
	}

	// Model/thinking precedence: per-item > call-level > agent-file pin > parent session.
	const { model, thinking } = resolveModelThinking(agent, override, dispatchDefaults);
	const args: string[] = ["--mode", "json", "-p", "--no-session"];
	if (model) args.push("--model", model);
	if (thinking) args.push("--thinking", thinking);
	if (agent.tools && agent.tools.length > 0) args.push("--tools", agent.tools.join(","));

	const liveId = ++liveCounter;
	liveEntries.push({
		id: liveId,
		agent: agentName,
		preview: task.length > 48 ? `${task.slice(0, 48)}…` : task,
		model,
		thinking,
		status: "running",
		startedAt: Date.now(),
	});
	pruneLiveEntries();
	refreshSubagentWidget();
	const runSessionKey = sessionKeyNow();

	let tmpPromptDir: string | null = null;
	let tmpPromptPath: string | null = null;

	const currentResult: SingleResult = {
		agent: agentName,
		agentSource: agent.source,
		task,
		exitCode: 0,
		messages: [],
		stderr: "",
		usage: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0, cost: 0, contextTokens: 0, turns: 0 },
		model,
		thinkingLevel: thinking,
		step,
	};

	const emitUpdate = () => {
		if (onUpdate) {
			onUpdate({
				content: [{ type: "text", text: getFinalOutput(currentResult.messages) || "(running...)" }],
				details: makeDetails([currentResult]),
			});
		}
		refreshSubagentWidget();
	};
	inflightForeground.set(liveId, { result: currentResult, sessionKey: runSessionKey, startedAt: Date.now() });

	try {
		if (agent.systemPrompt.trim()) {
			const tmp = await writePromptToTempFile(agent.name, agent.systemPrompt);
			tmpPromptDir = tmp.dir;
			tmpPromptPath = tmp.filePath;
			args.push("--append-system-prompt", tmpPromptPath);
		}

		if (runOpts?.imageAtArgs && runOpts.imageAtArgs.length > 0) args.push(...runOpts.imageAtArgs);
		args.push(`Task: ${task}`);
		let wasAborted = false;

		const exitCode = await new Promise<number>((resolve) => {
			const invocation = getPiInvocation(args);
			const proc = spawn(invocation.command, invocation.args, {
				cwd: cwd ?? defaultCwd,
				shell: false,
				stdio: ["ignore", "pipe", "pipe"],
			});
			let buffer = "";

			const processLine = (line: string) => {
				if (!line.trim()) return;
				let event: any;
				try {
					event = JSON.parse(line);
				} catch {
					return;
				}

				if (event.type === "message_end" && event.message) {
					const msg = event.message as Message;
					currentResult.messages.push(msg);

					if (msg.role === "assistant") {
						currentResult.usage.turns++;
						const usage = msg.usage;
						if (usage) {
							currentResult.usage.input += usage.input || 0;
							currentResult.usage.output += usage.output || 0;
							currentResult.usage.cacheRead += usage.cacheRead || 0;
							currentResult.usage.cacheWrite += usage.cacheWrite || 0;
							currentResult.usage.cost += usage.cost?.total || 0;
							currentResult.usage.contextTokens = usage.totalTokens || 0;
						}
						if (!currentResult.model && msg.model) currentResult.model = msg.model;
						if (msg.stopReason) currentResult.stopReason = msg.stopReason;
						if (msg.errorMessage) currentResult.errorMessage = msg.errorMessage;
					}
					emitUpdate();
				}

				if (event.type === "tool_result_end" && event.message) {
					currentResult.messages.push(event.message as Message);
					emitUpdate();
				}

				try {
					runOpts?.onJsonEvent?.(event);
				} catch {
					// A streaming consumer must never break parsing.
				}
			};

			proc.stdout.on("data", (data) => {
				buffer += data.toString();
				const lines = buffer.split("\n");
				buffer = lines.pop() || "";
				for (const line of lines) processLine(line);
			});

			proc.stderr.on("data", (data) => {
				currentResult.stderr += data.toString();
			});

			proc.on("close", (code) => {
				if (buffer.trim()) processLine(buffer);
				resolve(code ?? 0);
			});

			proc.on("error", () => {
				resolve(1);
			});

			if (signal) {
				const killProc = () => {
					wasAborted = true;
					proc.kill("SIGTERM");
					setTimeout(() => {
						if (!proc.killed) proc.kill("SIGKILL");
					}, 5000);
				};
				if (signal.aborted) killProc();
				else signal.addEventListener("abort", killProc, { once: true });
			}
		});

		currentResult.exitCode = exitCode;
		markLiveEntry(liveId, signal?.aborted || exitCode !== 0 ? "error" : "done");
		if (wasAborted) throw new Error("Subagent was aborted");
		return currentResult;
	} finally {
		inflightForeground.delete(liveId);
		recordHistory(currentResult, runSessionKey);
		if (runOpts?.imageTmpDir)
			try {
				fs.rmSync(runOpts.imageTmpDir, { recursive: true, force: true });
			} catch {
				/* ignore */
			}
		if (tmpPromptPath)
			try {
				fs.unlinkSync(tmpPromptPath);
			} catch {
				/* ignore */
			}
		if (tmpPromptDir)
			try {
				fs.rmdirSync(tmpPromptDir);
			} catch {
				/* ignore */
			}
	}
}

const ThinkingSchema = StringEnum(["off", "minimal", "low", "medium", "high", "xhigh", "max"] as const, {
	description: "Thinking level for the subagent. Beats the agent-file pin and the parent session.",
});

const TaskItem = Type.Object({
	agent: Type.String({ description: "Name of the agent to invoke" }),
	task: Type.String({ description: "Task to delegate to the agent" }),
	cwd: Type.Optional(Type.String({ description: "Working directory for the agent process" })),
	model: Type.Optional(Type.String({ description: "Model for this subagent (provider/id). Precedence: item > call > agent-file pin > parent." })),
	thinking: Type.Optional(ThinkingSchema),
});

const ChainItem = Type.Object({
	agent: Type.String({ description: "Name of the agent to invoke" }),
	task: Type.String({ description: "Task with optional {previous} placeholder for prior output" }),
	cwd: Type.Optional(Type.String({ description: "Working directory for the agent process" })),
	model: Type.Optional(Type.String({ description: "Model for this step (provider/id). Precedence: item > call > agent-file pin > parent." })),
	thinking: Type.Optional(ThinkingSchema),
});

const AgentScopeSchema = StringEnum(["user", "project", "both"] as const, {
	description: 'Which agent directories to use. Default: "user". Use "both" to include project-local agents.',
	default: "user",
});

const SubagentParams = Type.Object({
	agent: Type.Optional(Type.String({ description: "Name of the agent to invoke (for single mode)" })),
	task: Type.Optional(Type.String({ description: "Task to delegate (for single mode)" })),
	tasks: Type.Optional(Type.Array(TaskItem, { description: "Array of {agent, task} for parallel execution" })),
	chain: Type.Optional(Type.Array(ChainItem, { description: "Array of {agent, task} for sequential execution" })),
	agentScope: Type.Optional(AgentScopeSchema),
	confirmProjectAgents: Type.Optional(
		Type.Boolean({ description: "Prompt before running project-local agents. Default: true.", default: true }),
	),
	cwd: Type.Optional(Type.String({ description: "Working directory for the agent process (single mode)" })),
	model: Type.Optional(Type.String({ description: "Default model for all subagents in this call (provider/id). Per-item model wins; both beat the agent-file pin." })),
	thinking: Type.Optional(ThinkingSchema),
	background: Type.Optional(Type.Boolean({ description: "Detach: return handles immediately instead of blocking. Poll with subagent_tasks (status/logs/collect/stop). Single + tasks only." })),
});

// ---- /subagents interactive browser ----
// Browse runs from this session, read full thought process + transcript,
// draft follow-ups, and stop/collect detached subagents.

interface BrowserRun {
	key: string;
	kind: "live" | "history" | "detached";
	agent: string;
	preview: string;
	task: string;
	status: "running" | "done" | "error" | "stopped";
	startedAt: number;
	turns: number;
	model?: string;
	getMessages: () => Message[];
	handle?: string;
	error?: string;
}

function browserStatusIcon(status: BrowserRun["status"]): string {
	return status === "running" ? "▶" : status === "done" ? "✓" : status === "stopped" ? "■" : "✗";
}

function browserElapsed(startedAt: number): string {
	return `${Math.max(0, Math.round((Date.now() - startedAt) / 1000))}s`;
}

function collectBrowserRuns(): BrowserRun[] {
	const key = sessionKeyNow();
	const runs: BrowserRun[] = [];
	for (const [id, inf] of inflightForeground) {
		if (inf.sessionKey !== key) continue;
		runs.push({
			key: `live-${id}`,
			kind: "live",
			agent: inf.result.agent,
			preview: inf.result.task.length > 60 ? `${inf.result.task.slice(0, 60)}…` : inf.result.task,
			task: inf.result.task,
			status: "running",
			startedAt: inf.startedAt,
			turns: inf.result.usage.turns,
			model: inf.result.model,
			getMessages: () => inf.result.messages,
		});
	}
	for (const h of bgHandles.values()) {
		runs.push({
			key: `detached-${h.handle}`,
			kind: "detached",
			agent: h.agent,
			preview: h.preview,
			task: h.task,
			status: h.status,
			startedAt: h.startedAt,
			turns: h.usage.turns,
			model: h.model,
			getMessages: () => h.messages,
			handle: h.handle,
			error: (h.errorMessage || h.stderr || "").slice(0, 1500) || undefined,
		});
	}
	for (let i = runHistory.length - 1; i >= 0; i--) {
		const rec = runHistory[i];
		if (rec.sessionKey !== key) continue;
		const r = rec.result;
		runs.push({
			key: `history-${rec.finishedAt}-${i}`,
			kind: "history",
			agent: r.agent,
			preview: r.task.length > 60 ? `${r.task.slice(0, 60)}…` : r.task,
			task: r.task,
			status: isFailedResult(r) ? "error" : "done",
			startedAt: rec.finishedAt,
			turns: r.usage.turns,
			model: r.model,
			getMessages: () => r.messages,
			error: (r.errorMessage || r.stderr || "").slice(0, 1500) || undefined,
		});
	}
	runs.sort((a, b) => b.startedAt - a.startedAt);
	return runs;
}

const TRANSCRIPT_TOOL_RESULT_LINES = 25;

function buildTranscriptBody(theme: any, mdTheme: any, messages: Message[]): Container {
	const body = new Container();
	if (messages.length === 0) {
		body.addChild(new Text(theme.fg("muted", "(no transcript yet — the subagent hasn't produced output)"), 1, 0));
		return body;
	}
	for (const msg of messages) {
		if (msg.role === "user") {
			const text = typeof msg.content === "string" ? msg.content : msg.content.map((p) => (p.type === "text" ? p.text : "[image]")).join("\n");
			body.addChild(new Text(theme.fg("muted", "🧑 ") + theme.fg("text", text.length > 800 ? text.slice(0, 800) + "…" : text), 1, 0));
		} else if (msg.role === "assistant") {
			for (const part of msg.content) {
				if (part.type === "thinking") {
					if (!part.thinking.trim()) continue;
					body.addChild(new Text(theme.fg("dim", `💭 thinking:\n${part.thinking}`), 1, 0));
				} else if (part.type === "text") {
					body.addChild(new Markdown(part.text, 1, 0, mdTheme));
				} else if (part.type === "toolCall") {
					body.addChild(new Text(theme.fg("muted", "→ ") + formatToolCall(part.name, part.arguments, theme.fg.bind(theme)), 1, 0));
				}
			}
		} else if (msg.role === "toolResult") {
			const text = msg.content.map((p) => (p.type === "text" ? p.text : "[image]")).join("\n");
			const lines = text.split("\n");
			const shown = lines.slice(0, TRANSCRIPT_TOOL_RESULT_LINES).join("\n") || "(empty result)";
			const more = lines.length > TRANSCRIPT_TOOL_RESULT_LINES ? theme.fg("dim", `\n… (${lines.length - TRANSCRIPT_TOOL_RESULT_LINES} more lines)`) : "";
			const label = msg.isError ? theme.fg("error", `✗ ${msg.toolName} failed`) : theme.fg("success", `✓ ${msg.toolName}`);
			body.addChild(new Text(`${label}\n${theme.fg("toolOutput", shown)}${more}`, 1, 0));
		}
	}
	return body;
}

async function pickDialog(ctx: ExtensionCommandContext, title: string, items: SelectItem[]): Promise<SelectItem | null> {
	return ctx.ui.custom<SelectItem | null>((tui, theme, _kb, done) => {
		const container = new Container();
		container.addChild(new DynamicBorder((s: string) => theme.fg("accent", s)));
		container.addChild(new Text(theme.fg("accent", theme.bold(title)), 1, 0));
		const list = new SelectList(items, Math.min(Math.max(items.length, 1), 12), {
			selectedPrefix: (t) => theme.fg("accent", t),
			selectedText: (t) => theme.fg("accent", t),
			description: (t) => theme.fg("muted", t),
			scrollInfo: (t) => theme.fg("dim", t),
			noMatch: (t) => theme.fg("warning", t),
		});
		list.onSelect = (item) => done(item);
		list.onCancel = () => done(null);
		container.addChild(list);
		container.addChild(new Text(theme.fg("dim", "↑↓ navigate • enter select • esc back"), 1, 0));
		container.addChild(new DynamicBorder((s: string) => theme.fg("accent", s)));
		return {
			render: (w) => container.render(w),
			invalidate: () => container.invalidate(),
			handleInput: (data) => {
				list.handleInput(data);
				tui.requestRender();
			},
		};
	});
}

async function showTranscriptDialog(ctx: ExtensionCommandContext, title: string, messages: Message[], error?: string): Promise<void> {
	await ctx.ui.custom<void>((tui, theme, _kb, done) => {
		const mdTheme = getMarkdownTheme();
		const container = new Container();
		container.addChild(new DynamicBorder((s: string) => theme.fg("accent", s)));
		container.addChild(new Text(theme.fg("accent", theme.bold(title)), 1, 0));
		if (error) container.addChild(new Text(theme.fg("error", "Error: " + error), 1, 0));
		const scroll = new ScrollView(buildTranscriptBody(theme, mdTheme, messages), { scrollbar: "auto" });
		container.addChild(scroll);
		container.addChild(new Text(theme.fg("dim", "↑↓ scroll • PgUp/PgDn page • Home/End • esc back"), 1, 0));
		container.addChild(new DynamicBorder((s: string) => theme.fg("accent", s)));
		return {
			render: (w) => container.render(w),
			invalidate: () => container.invalidate(),
			handleInput: (data) => {
				if (matchesKey(data, Key.up)) scroll.scrollBy(-1);
				else if (matchesKey(data, Key.down)) scroll.scrollBy(1);
				else if (matchesKey(data, Key.pageUp)) scroll.scrollBy(-Math.max(1, scroll.viewportHeight - 1));
				else if (matchesKey(data, Key.pageDown)) scroll.scrollBy(Math.max(1, scroll.viewportHeight - 1));
				else if (matchesKey(data, Key.home)) scroll.scrollToStart();
				else if (matchesKey(data, Key.end)) scroll.scrollToEnd();
				else if (matchesKey(data, Key.escape) || data === "q") {
					done();
					return;
				} else return;
				tui.requestRender();
			},
		};
	});
}

// ---- Interactive chat with a subagent run ----
// Click a running worker below the editor, or /subagents → Chat, to talk to
// it like the main agent. Each message dispatches a follow-up run with the
// conversation so far; the transcript (including thought process) accumulates.

function buildChatFollowupPrompt(run: BrowserRun, extra: Message[], text: string, images?: { path: string; mimeType: string }[]): string {
	const parts: string[] = [`Original task: ${run.task}`];
	const prior = getFinalOutput(run.getMessages());
	if (prior) parts.push(`Your last output on the original task:\n${prior.slice(0, 4000)}`);
	for (const m of extra) {
		if (m.role === "user") {
			const t = typeof m.content === "string" ? m.content : m.content.map((p) => (p.type === "text" ? p.text : "[image]")).join("\n");
			parts.push(`User: ${t.slice(0, 2000)}`);
		} else if (m.role === "assistant") {
			const t = getFinalOutput([m]);
			if (t) parts.push(`You: ${t.slice(0, 4000)}`);
		}
	}
	if (images && images.length > 0) {
		parts.push(
			`Attached image(s) sent with the new message (also provided as native image inputs, in order):\n${images.map((im, i) => `${i + 1}. ${im.path}`).join("\n")}\nLook at them and answer about them directly. If you cannot see an image, read its path with the read tool and say what you found; state plainly what you can and cannot see.`,
		);
	}
	parts.push(`New message from the user:\n${text}\n\nReply to the new message directly. Match your previous output style unless asked otherwise.`);
	return parts.join("\n\n");
}

async function runSubagentsBrowser(ctx: ExtensionCommandContext): Promise<void> {
	if (!ctx.hasUI || ctx.mode !== "tui") {
		ctx.ui.notify("The /subagents browser needs interactive mode.", "warning");
		return;
	}
	switchSubagentSession(getCtxSessionId(ctx));
	noteDispatchContext(ctx);
	while (true) {
		const runs = collectBrowserRuns();
		if (runs.length === 0) {
			ctx.ui.notify("No subagent runs in this session yet.", "info");
			return;
		}
		const picked = await pickDialog(
			ctx,
			`Subagents — ${runs.length} run${runs.length === 1 ? "" : "s"} (this session)`,
			runs.map((r) => ({
				value: r.key,
				label: `${browserStatusIcon(r.status)} ${r.agent} — ${r.preview}`,
				description: `${r.kind}${r.turns ? ` • ${r.turns} turns` : ""} • ${browserElapsed(r.startedAt)}`,
			})),
		);
		if (!picked) return;
		const run = collectBrowserRuns().find((r) => r.key === picked.value);
		if (!run) continue;
		const actions: SelectItem[] = [
			{ value: "view", label: "View thought process & transcript", description: "thinking, tool calls, output" },
			{ value: "chat", label: "Talk to this subagent here", description: "attach it to this chat" },
			{ value: "followup", label: "Follow up", description: "draft a follow-up in the editor" },
		];
		if (run.handle) {
			const h = bgHandles.get(run.handle);
			if (h && h.status === "running") actions.push({ value: "stop", label: "Stop subagent", description: run.handle });
			else actions.push({ value: "collect", label: "Collect & remove", description: run.handle });
		}
		actions.push({ value: "back", label: "Back to runs" });
		const action = await pickDialog(ctx, `${browserStatusIcon(run.status)} ${run.agent} — ${run.preview}`, actions);
		if (!action || action.value === "back") continue;
		if (action.value === "chat") {
			attachToRun(run);
			return;
		}
		if (action.value === "view") {
			const live = run.kind === "live" ? " (live snapshot)" : "";
			await showTranscriptDialog(ctx, `${browserStatusIcon(run.status)} ${run.agent} — ${run.preview}${live}`, run.getMessages(), run.error);
			continue;
		}
		if (action.value === "followup") {
			const text = await ctx.ui.input(`Follow up on ${run.agent}`, "What should it do next?");
			if (!text) continue;
			const prevOut = getFinalOutput(run.getMessages()) || "(no output yet)";
			ctx.ui.setEditorText(
				`Follow up on ${run.agent} (${run.preview}):\nOriginal task: ${run.task}\nPrevious output:\n${prevOut.slice(0, 2000)}\n\nFollow-up: ${text}`,
			);
			ctx.ui.notify("Follow-up drafted in the editor — review and send.", "info");
			return;
		}
		if (action.value === "stop" && run.handle) {
			const h = bgHandles.get(run.handle);
			if (!h) {
				ctx.ui.notify("Handle is gone.", "warning");
				continue;
			}
			if (h.status !== "running") {
				ctx.ui.notify(`Already ${h.status}.`, "info");
				continue;
			}
			stopDetached(h);
			ctx.ui.notify(`Stopping ${h.handle}.`, "info");
			continue;
		}
		if (action.value === "collect" && run.handle) {
			const h = bgHandles.get(run.handle);
			if (!h) {
				ctx.ui.notify("Handle is gone.", "warning");
				continue;
			}
			if (h.status === "running") {
				ctx.ui.notify("Still running — stop it first.", "warning");
				continue;
			}
			const ok = await ctx.ui.confirm("Collect subagent?", `${run.agent} — ${run.preview}\nThis removes the handle.`);
			if (!ok) continue;
			forgetDetached(h);
			ctx.ui.notify(`Collected ${run.handle}.`, "info");
			continue;
		}
	}
}

// ---- /agents manager: model/thinking pins + create new agents ----

const AGENT_NAME_RE = /^[A-Za-z0-9][A-Za-z0-9_-]*$/;
const AGENT_THINKING_LEVELS = ["off", "minimal", "low", "medium", "high", "xhigh", "max"];

function userAgentsDir(): string | null {
	try {
		return path.join(getAgentDir(), "agents");
	} catch {
		return null;
	}
}

function quoteYamlScalar(value: string): string {
	if (value === "" || /[:#\[\]{}&*!|>'"%@`\n]/.test(value) || /^\s|\s$/.test(value)) return JSON.stringify(value);
	return value;
}

function loadAgentDoc(filePath: string): { data: Record<string, unknown>; body: string } | null {
	try {
		const content = fs.readFileSync(filePath, "utf-8");
		const parsed = parseFrontmatter<Record<string, unknown>>(content);
		return { data: { ...(parsed.frontmatter as Record<string, unknown>) }, body: parsed.body ?? "" };
	} catch {
		return null;
	}
}

function saveAgentDoc(filePath: string, data: Record<string, unknown>, body: string): void {
	const cleaned: Record<string, unknown> = {};
	for (const [k, v] of Object.entries(data)) {
		if (v === undefined || v === null) continue;
		if (typeof v === "string" && v.trim() === "" && (k === "model" || k === "thinking" || k === "thinkingLevel")) continue;
		cleaned[k] = v;
	}
	if (cleaned.thinking === undefined && typeof cleaned.thinkingLevel === "string") cleaned.thinking = cleaned.thinkingLevel;
	delete cleaned.thinkingLevel;
	const order = ["name", "description", "tools", "model", "thinking"];
	const keys = [...order.filter((k) => k in cleaned), ...Object.keys(cleaned).filter((k) => !order.includes(k))];
	const fm = keys
		.map((k) => {
			const v = cleaned[k];
			if (Array.isArray(v)) return `${k}: ${v.map((x) => String(x)).join(", ")}`;
			return `${k}: ${quoteYamlScalar(String(v))}`;
		})
		.join("\n");
	const normalizedBody = body.replace(/\s+$/, "") + "\n";
	fs.mkdirSync(path.dirname(filePath), { recursive: true });
	fs.writeFileSync(filePath, `---\n${fm}\n---\n\n${normalizedBody}`, "utf8");
}

function describePin(a: AgentConfig): string {
	return `model: ${a.model ?? "inherit"} \u2022 thinking: ${a.thinking ?? "inherit"}`;
}

function agentScopeDirFor(ctx: ExtensionCommandContext, source: "user" | "project", projectDir: string | null): string | null {
	if (source === "user") return userAgentsDir();
	return projectDir ?? path.join(ctx.cwd, CONFIG_DIR_NAME, "agents");
}

async function agentActionsFlow(ctx: ExtensionCommandContext, agent: AgentConfig): Promise<"deleted" | void> {
	while (true) {
		const fresh = discoverAgents(ctx.cwd, "both").agents.find((a) => a.source === agent.source && a.name === agent.name);
		if (!fresh) return "deleted";
		const action = await pickDialog(ctx, `${fresh.name} [${fresh.source}] \u2014 ${describePin(fresh)}`, [
			{ value: "model", label: `Set model (now: ${fresh.model ?? "inherit"})`, description: "empty clears the pin" },
			{ value: "thinking", label: `Set thinking (now: ${fresh.thinking ?? "inherit"})` },
			{ value: "tools", label: `Set tools (now: ${fresh.tools?.join(", ") ?? "all"})`, description: "empty = all tools" },
			{ value: "view", label: "View system prompt", description: fresh.filePath },
			{ value: "delete", label: "Delete agent", description: fresh.filePath },
			{ value: "back", label: "Back to agents" },
		]);
		if (!action || action.value === "back") return;
		if (action.value === "view") {
			await showTranscriptDialog(ctx, `${fresh.name} \u2014 system prompt`, [
				{ role: "user", content: fresh.systemPrompt || "(empty)", timestamp: Date.now() } as unknown as Message,
			]);
			continue;
		}
		if (action.value === "model") {
			const input = await ctx.ui.input(`Model for ${fresh.name} (empty = inherit parent session)`, "provider/model-id");
			if (input === undefined) continue;
			const value = input.trim();
			if (value !== "" && !value.includes("/")) {
				ctx.ui.notify("Model must look like provider/model-id.", "warning");
				continue;
			}
			const doc = loadAgentDoc(fresh.filePath);
			if (!doc) {
				ctx.ui.notify("Could not read agent file.", "error");
				continue;
			}
			if (value === "") delete doc.data.model;
			else doc.data.model = value;
			saveAgentDoc(fresh.filePath, doc.data, doc.body);
			ctx.ui.notify(value === "" ? `${fresh.name} now inherits the session model.` : `${fresh.name} pinned to ${value}.`, "info");
			continue;
		}
		if (action.value === "thinking") {
			const pick = await pickDialog(ctx, `Thinking pin for ${fresh.name}`, [
				{ value: "", label: "Inherit parent session", description: "no pin" },
				...AGENT_THINKING_LEVELS.map((l) => ({ value: l, label: l })),
			]);
			if (!pick) continue;
			const doc = loadAgentDoc(fresh.filePath);
			if (!doc) {
				ctx.ui.notify("Could not read agent file.", "error");
				continue;
			}
			if (pick.value === "") delete doc.data.thinking;
			else doc.data.thinking = pick.value;
			saveAgentDoc(fresh.filePath, doc.data, doc.body);
			ctx.ui.notify(pick.value === "" ? `${fresh.name} now inherits session thinking.` : `${fresh.name} thinking pinned to ${pick.value}.`, "info");
			continue;
		}
		if (action.value === "tools") {
			const input = await ctx.ui.input(`Tools for ${fresh.name} (comma-separated, empty = all tools)`, "read, grep, find, ls, bash");
			if (input === undefined) continue;
			const doc = loadAgentDoc(fresh.filePath);
			if (!doc) {
				ctx.ui.notify("Could not read agent file.", "error");
				continue;
			}
			const list = input.split(",").map((t) => t.trim()).filter(Boolean);
			if (list.length === 0) delete doc.data.tools;
			else doc.data.tools = list.join(", ");
			saveAgentDoc(fresh.filePath, doc.data, doc.body);
			ctx.ui.notify(list.length === 0 ? `${fresh.name} now has all tools.` : `${fresh.name} tools: ${list.join(", ")}.`, "info");
			continue;
		}
		if (action.value === "delete") {
			const ok = await ctx.ui.confirm("Delete agent?", `${fresh.name} [${fresh.source}]\n${fresh.filePath}`);
			if (!ok) continue;
			try {
				fs.rmSync(fresh.filePath);
			} catch {
				ctx.ui.notify("Could not delete agent file.", "error");
				continue;
			}
			ctx.ui.notify(`Deleted ${fresh.name}.`, "info");
			return "deleted";
		}
	}
}

async function createAgentFlow(ctx: ExtensionCommandContext, projectDir: string | null): Promise<void> {
	const scopePick = await pickDialog(ctx, "New agent \u2014 scope", [
		{ value: "user", label: "User scope", description: "~/.pi/agent/agents \u2014 all projects" },
		{ value: "project", label: "Project scope", description: (projectDir ?? "new .pi/agents here") + " \u2014 trusted repos only" },
	]);
	if (!scopePick) return;
	const dir = agentScopeDirFor(ctx, scopePick.value as "user" | "project", projectDir);
	if (!dir) {
		ctx.ui.notify("State dir unavailable.", "error");
		return;
	}
	const nameRaw = await ctx.ui.input("Agent name", "my-agent");
	if (nameRaw === undefined) return;
	const name = nameRaw.trim();
	if (!AGENT_NAME_RE.test(name)) {
		ctx.ui.notify("Name must match [A-Za-z0-9_-]+.", "warning");
		return;
	}
	if (fs.existsSync(path.join(dir, `${name}.md`))) {
		ctx.ui.notify(`${name} already exists in ${scopePick.value} scope.`, "warning");
		return;
	}
	const description = (await ctx.ui.input("One-line description", "What this agent does"))?.trim();
	if (description === undefined || description === "") {
		ctx.ui.notify("Description is required.", "warning");
		return;
	}
	const toolsRaw = (await ctx.ui.input("Tools (comma-separated, empty = all tools)", "read, grep, find, ls, bash")) ?? "";
	const modelRaw = ((await ctx.ui.input("Model pin (empty = inherit parent session)", "provider/model-id")) ?? "").trim();
	if (modelRaw !== "" && !modelRaw.includes("/")) {
		ctx.ui.notify("Model must look like provider/model-id.", "warning");
		return;
	}
	const thinkingPick = await pickDialog(ctx, `Thinking pin for ${name}`, [
		{ value: "", label: "Inherit parent session", description: "no pin" },
		...AGENT_THINKING_LEVELS.map((l) => ({ value: l, label: l })),
	]);
	if (!thinkingPick) return;
	const prompt = await ctx.ui.editor(`System prompt for ${name}`, `You are a ${name} agent.\n\nTask:\n\nOutput format:\n`);
	if (prompt === undefined) return;
	const data: Record<string, unknown> = { name, description };
	const toolsList = toolsRaw.split(",").map((t) => t.trim()).filter(Boolean);
	if (toolsList.length > 0) data.tools = toolsList.join(", ");
	if (modelRaw !== "") data.model = modelRaw;
	if (thinkingPick.value !== "") data.thinking = thinkingPick.value;
	saveAgentDoc(path.join(dir, `${name}.md`), data, prompt);
	ctx.ui.notify(`Created ${name} [${scopePick.value}]. No reload needed.`, "info");
}

// ---- Goal evaluator pin (shared contract with the goal extension) ----
// The goal extension reads ~/.pi/agent/goal-evaluator.json {model?: string}
// (plus PI_GOAL_MODEL env, which wins). /agents is the only writer.
function goalEvaluatorFile(): string | null {
	try {
		return path.join(getAgentDir(), "goal-evaluator.json");
	} catch {
		return null;
	}
}

function readGoalEvaluatorPin(): string {
	try {
		const file = goalEvaluatorFile();
		if (!file) return "";
		const parsed = JSON.parse(fs.readFileSync(file, "utf8")) as { model?: unknown };
		return typeof parsed.model === "string" ? parsed.model.trim() : "";
	} catch {
		return "";
	}
}

function writeGoalEvaluatorPin(id: string): void {
	const file = goalEvaluatorFile();
	if (!file) throw new Error("agent directory unavailable");
	fs.mkdirSync(path.dirname(file), { recursive: true });
	fs.writeFileSync(file, JSON.stringify({ model: id }, null, 2), "utf8");
}

function clearGoalEvaluatorPin(): void {
	try {
		const file = goalEvaluatorFile();
		if (file) fs.rmSync(file, { force: true });
	} catch {
		// ignore
	}
}

function goalEvaluatorEnv(): string {
	try {
		return (process.env.PI_GOAL_MODEL ?? "").trim();
	} catch {
		return "";
	}
}

function currentGoalEvaluatorLabel(): string {
	const env = goalEvaluatorEnv();
	if (env) return `${env} (env)`;
	const pin = readGoalEvaluatorPin();
	return pin ? `${pin} (pinned)` : "auto";
}

interface EvaluatorCandidate {
	id: string;
	reasoning: boolean;
	free: boolean;
}

function listEvaluatorCandidates(ctx: ExtensionCommandContext): EvaluatorCandidate[] {
	// Same ranking as the goal extension's automatic selection.
	try {
		const reg = (ctx as any).modelRegistry;
		const available = (reg?.getAvailable?.() ?? []) as any[];
		const pool = available.filter(
			(m: any) => !/:batch$/i.test(String(m?.id ?? "")) && reg?.hasConfiguredAuth?.(m),
		);
		const cheap = pool.filter((m: any) => /haiku|flash-lite|flash|mini/i.test(m?.id ?? ""));
		const rank = (m: any) => (m?.reasoning ? 2 : 0) + (/:free$/i.test(String(m?.id ?? "")) ? 1 : 0);
		cheap.sort((a: any, b: any) => rank(a) - rank(b));
		return cheap.slice(0, 12).map((m: any) => ({
			id: String(m?.id ?? ""),
			reasoning: Boolean(m?.reasoning),
			free: /:free$/i.test(String(m?.id ?? "")),
		}));
	} catch {
		return [];
	}
}

function resolveGoalEvaluatorId(ctx: ExtensionCommandContext, id: string): boolean {
	try {
		const reg = (ctx as any).modelRegistry;
		const slash = id.indexOf("/");
		if (slash > 0) {
			const found = reg.find(id.slice(0, slash), id.slice(slash + 1));
			return Boolean(found && reg.hasConfiguredAuth(found));
		}
		const available = (reg?.getAvailable?.() ?? []) as any[];
		return available.some((m: any) => m?.id === id && reg?.hasConfiguredAuth?.(m));
	} catch {
		return false;
	}
}

async function goalEvaluatorFlow(ctx: ExtensionCommandContext): Promise<void> {
	while (true) {
		const env = goalEvaluatorEnv();
		const pin = readGoalEvaluatorPin();
		const current = env ? `${env} (PI_GOAL_MODEL env)` : pin ? `${pin} (pinned)` : "auto (cheap model)";
		const action = await pickDialog(ctx, `Goal evaluator — now: ${current}`, [
			{ value: "pick", label: "Pick from cheap models", description: "ranked: non-reasoning, paid first" },
			{ value: "custom", label: "Set custom model id…", description: "provider/id or catalogue id" },
			{ value: "clear", label: "Clear pin (auto)", description: pin || env ? "back to automatic" : "already auto" },
			{ value: "back", label: "Back to agents" },
		]);
		if (!action || action.value === "back") return;
		if (action.value === "clear") {
			clearGoalEvaluatorPin();
			ctx.ui.notify(
				env ? "Pin cleared — but PI_GOAL_MODEL env is set and still wins. Unset it to go fully auto." : "Goal evaluator pin cleared — back to auto.",
				"info",
			);
			continue;
		}
		if (action.value === "custom") {
			const input = await ctx.ui.input("Evaluator model id", "provider/model-id or catalogue id");
			if (input === undefined) continue;
			const id = input.trim();
			if (!id) {
				ctx.ui.notify("Empty — pin unchanged.", "warning");
				continue;
			}
			if (!resolveGoalEvaluatorId(ctx, id)) {
				ctx.ui.notify(`Unknown model "${id}" (not in catalogue or no auth). Pin unchanged.`, "warning");
				continue;
			}
			try {
				writeGoalEvaluatorPin(id);
			} catch (error) {
				ctx.ui.notify(`Could not save: ${error instanceof Error ? error.message : String(error)}`, "error");
				continue;
			}
			ctx.ui.notify(
				`Goal evaluator pinned to ${id}.` + (env ? " Note: PI_GOAL_MODEL env still wins — unset it to use this." : ""),
				"info",
			);
			continue;
		}
		const candidates = listEvaluatorCandidates(ctx);
		if (candidates.length === 0) {
			ctx.ui.notify("No cheap models with configured auth found.", "warning");
			continue;
		}
		const choice = await pickDialog(ctx, "Pick evaluator model", [
			...candidates.map((c) => ({
				value: c.id,
				label: c.id,
				description: `${c.reasoning ? "reasoning · " : ""}${c.free ? "free" : "paid"}`,
			})),
			{ value: "__back__", label: "Back" },
		]);
		if (!choice || choice.value === "__back__") continue;
		try {
			writeGoalEvaluatorPin(choice.value);
		} catch (error) {
			ctx.ui.notify(`Could not save: ${error instanceof Error ? error.message : String(error)}`, "error");
			continue;
		}
		ctx.ui.notify(
			`Goal evaluator pinned to ${choice.value}.` + (env ? " Note: PI_GOAL_MODEL env still wins — unset it to use this." : ""),
			"info",
		);
	}
}

async function runAgentsManager(ctx: ExtensionCommandContext): Promise<void> {
	if (!ctx.hasUI || ctx.mode !== "tui") {
		ctx.ui.notify("The /agents manager needs interactive mode.", "warning");
		return;
	}
	while (true) {
		const discovery = discoverAgents(ctx.cwd, "both");
		const agents = [...discovery.agents].sort((a, b) => a.name.localeCompare(b.name));
		const items: SelectItem[] = [
			{ value: "__new__", label: "+ New agent", description: "create a subagent" },
			{ value: "__goal__", label: `⚙ Goal evaluator — ${currentGoalEvaluatorLabel()}`, description: "pin the /goal evaluator model" },
			...agents.map((a) => {
				const shortDesc = a.description.length > 40 ? a.description.slice(0, 40) + "\u2026" : a.description;
				return {
					value: `${a.source}:${a.name}`,
					label: `${a.name} [${a.source}]`,
					description: `${describePin(a)} \u2014 ${shortDesc}`,
				};
			}),
		];
		const picked = await pickDialog(ctx, `Agents \u2014 ${agents.length} (pins override the session model)`, items);
		if (!picked) return;
		if (picked.value === "__new__") {
			await createAgentFlow(ctx, discovery.projectAgentsDir);
			continue;
		}
		if (picked.value === "__goal__") {
			await goalEvaluatorFlow(ctx);
			continue;
		}
		const sep = picked.value.indexOf(":");
		const agent = discovery.agents.find((a) => `${a.source}:${a.name}` === picked.value);
		if (!agent || sep < 0) continue;
		await agentActionsFlow(ctx, agent);
	}
}

export default function (pi: ExtensionAPI) {
	extApi = pi;
	try {
		pi.registerEntryRenderer("subagent-chat", renderChatEntry as any);
	} catch {
	// ignore — entries fall back to the default renderer
	}
	try {
		pi.on("input", onSubagentInput as any);
	} catch {
	// ignore — attach mode unavailable, /subagents still works
	}
	pi.on("session_start", async (_event, ctx) => {
		attachWidgetSink(ctx.ui, ctx.hasUI);
		noteDispatchContext(ctx);
		clearFinishedEntries();
		switchSubagentSession(getCtxSessionId(ctx));
		refreshSubagentWidget();
		if (attached && attached.sessionKey !== sessionKeyNow()) {
			attached = null;
			attachBusy = false;
			attachAbort = null;
		}
		refreshAttachStatus();
		try {
			if (escUnsub) {
				escUnsub();
				escUnsub = null;
			}
			const tui = (ctx as any).ui;
			if (ctx.hasUI && typeof tui?.onTerminalInput === "function") {
				escUnsub = tui.onTerminalInput(onTerminalKeyForAbort) ?? null;
			}
		} catch {
		// ignore
		}
	});
	pi.registerTool({
		name: "subagent",
		label: "Subagent",
		description: [
			"Delegate tasks to specialized subagents with isolated context.",
			"Modes: single (agent + task), parallel (tasks array), chain (sequential with {previous} placeholder).",
			"Model/thinking: per-item model/thinking > call-level model/thinking > agent-file model:/thinking: pin > parent session. " +
			"Explicit overrides always win (cheap models: pass model + thinking low). thinking is off|minimal|low|medium|high|xhigh|max.",
			"background:true detaches (single/tasks): returns handles like sa-1 instantly; the list below the editor tracks them; collect with subagent_tasks. Finished workers notify this session on their own.",
			"Detached handles are scoped per pi session: they reattach on resume but sessions never see each other's handles.",
			"Talk to a worker in this chat: click a running worker, press Alt+S, or /subagents → Chat (Alt+S to switch back). Click a result row (or Ctrl+O) to expand the full thought process.",
			`Default agent scope is "user" (from ${path.join(getAgentDir(), "agents")}).`,
			`To enable project-local agents in ${CONFIG_DIR_NAME}/agents, set agentScope: "both" (or "project").`,
		].join(" "),
		parameters: SubagentParams,

		async execute(_toolCallId, params, signal, onUpdate, ctx) {
			switchSubagentSession(getCtxSessionId(ctx));
			const agentScope: AgentScope = params.agentScope ?? "user";
			const dispatchDefaults: DispatchDefaults = {
				model: ctx.model ? `${ctx.model.provider}/${ctx.model.id}` : undefined,
				thinkingLevel: ctx.thinkingLevel,
			};
			const discovery = discoverAgents(ctx.cwd, agentScope);
			const agents = discovery.agents;
			attachWidgetSink(ctx.ui, ctx.hasUI);
			noteDispatchContext(ctx);
			clearFinishedEntries();
			refreshSubagentWidget();
			const confirmProjectAgents = params.confirmProjectAgents ?? true;

			const hasChain = (params.chain?.length ?? 0) > 0;
			const hasTasks = (params.tasks?.length ?? 0) > 0;
			const hasSingle = Boolean(params.agent && params.task);
			const modeCount = Number(hasChain) + Number(hasTasks) + Number(hasSingle);

			const makeDetails =
				(mode: "single" | "parallel" | "chain") =>
				(results: SingleResult[]): SubagentDetails => ({
					mode,
					agentScope,
					projectAgentsDir: discovery.projectAgentsDir,
					results,
				});

			if (modeCount !== 1) {
				const available = agents.map((a) => `${a.name} (${a.source})`).join(", ") || "none";
				return {
					content: [
						{
							type: "text",
							text: `Invalid parameters. Provide exactly one mode.\nAvailable agents: ${available}`,
						},
					],
					details: makeDetails("single")([]),
				};
			}

			if (
				(agentScope === "project" || agentScope === "both") &&
				confirmProjectAgents &&
				ctx.hasUI &&
				!ctx.isProjectTrusted()
			) {
				const requestedAgentNames = new Set<string>();
				if (params.chain) for (const step of params.chain) requestedAgentNames.add(step.agent);
				if (params.tasks) for (const t of params.tasks) requestedAgentNames.add(t.agent);
				if (params.agent) requestedAgentNames.add(params.agent);

				const projectAgentsRequested = Array.from(requestedAgentNames)
					.map((name) => agents.find((a) => a.name === name))
					.filter((a): a is AgentConfig => a?.source === "project");

				if (projectAgentsRequested.length > 0) {
					const names = projectAgentsRequested.map((a) => a.name).join(", ");
					const dir = discovery.projectAgentsDir ?? "(unknown)";
					const ok = await ctx.ui.confirm(
						"Run project-local agents?",
						`Agents: ${names}\nSource: ${dir}\n\nProject agents are repo-controlled. Only continue for trusted repositories.`,
					);
					if (!ok)
						return {
							content: [{ type: "text", text: "Canceled: project-local agents not approved." }],
							details: makeDetails(hasChain ? "chain" : hasTasks ? "parallel" : "single")([]),
						};
				}
			}

			if (params.background) {
				if (hasChain) {
					return {
						content: [{ type: "text", text: "background with chain is not supported yet \u2014 use single or tasks." }],
						details: makeDetails("single")([]),
						isError: true,
					};
				}
				const jobs: Array<{ agent: string; task: string; cwd?: string; model?: string; thinking?: ThinkingLevel }> = [];
				if (params.agent && params.task) {
					jobs.push({ agent: params.agent, task: params.task, cwd: params.cwd, model: params.model, thinking: params.thinking as ThinkingLevel | undefined });
				}
				for (const t of params.tasks ?? []) {
					jobs.push({ agent: t.agent, task: t.task, cwd: t.cwd, model: t.model ?? params.model, thinking: (t.thinking ?? params.thinking) as ThinkingLevel | undefined });
				}
				const handles: BgHandle[] = [];
				for (const j of jobs) {
					handles.push(await startDetached(ctx.cwd, dispatchDefaults, agents, j.agent, j.task, j.cwd, { model: j.model, thinking: j.thinking }));
				}
				clearFinishedEntries();
				refreshSubagentWidget();
				return {
					content: [{ type: "text", text: `Detached ${handles.length} subagent(s):\n${handles.map((h) => `${h.handle} [${h.status}]: ${h.agent} ${h.preview}`).join("\n")}\nPoll with subagent_tasks {action: "status"|"logs"|"collect", handle}.` }],
					details: makeDetails(hasTasks ? "parallel" : "single")(
						handles.filter((h) => h.status === "error").map((h) => ({
							agent: h.agent,
							agentSource: h.agentSource,
							task: h.task,
							exitCode: 1,
							messages: [],
							stderr: h.errorMessage ?? "",
							usage: h.usage,
							model: h.model,
							thinkingLevel: h.thinking as ThinkingLevel | undefined,
							errorMessage: h.errorMessage,
						})),
					),
				};
			}

			if (params.chain && params.chain.length > 0) {
				const results: SingleResult[] = [];
				let previousOutput = "";

				for (let i = 0; i < params.chain.length; i++) {
					const step = params.chain[i];
					const taskWithContext = step.task.replace(/\{previous\}/g, previousOutput);

					// Create update callback that includes all previous results
					const chainUpdate: OnUpdateCallback | undefined = onUpdate
						? (partial) => {
								// Combine completed results with current streaming result
								const currentResult = partial.details?.results[0];
								if (currentResult) {
									const allResults = [...results, currentResult];
									onUpdate({
										content: partial.content,
										details: makeDetails("chain")(allResults),
									});
								}
							}
						: undefined;

					const result = await runSingleAgent(
						ctx.cwd,
						dispatchDefaults,
						{ model: step.model ?? params.model, thinking: (step.thinking ?? params.thinking) as ThinkingLevel | undefined },
						agents,
						step.agent,
						taskWithContext,
						step.cwd,
						i + 1,
						signal,
						chainUpdate,
						makeDetails("chain"),
					);
					results.push(result);

					const isError = isFailedResult(result);
					if (isError) {
						const errorMsg = getResultOutput(result);
						return {
							content: [{ type: "text", text: `Chain stopped at step ${i + 1} (${step.agent}): ${errorMsg}` }],
							details: makeDetails("chain")(results),
							isError: true,
						};
					}
					previousOutput = getFinalOutput(result.messages);
				}
				return {
					content: [{ type: "text", text: getFinalOutput(results[results.length - 1].messages) || "(no output)" }],
					details: makeDetails("chain")(results),
				};
			}

			if (params.tasks && params.tasks.length > 0) {
				if (params.tasks.length > MAX_PARALLEL_TASKS)
					return {
						content: [
							{
								type: "text",
								text: `Too many parallel tasks (${params.tasks.length}). Max is ${MAX_PARALLEL_TASKS}.`,
							},
						],
						details: makeDetails("parallel")([]),
					};

				// Track all results for streaming updates
				const allResults: SingleResult[] = new Array(params.tasks.length);

				// Initialize placeholder results
				for (let i = 0; i < params.tasks.length; i++) {
					allResults[i] = {
						agent: params.tasks[i].agent,
						agentSource: "unknown",
						task: params.tasks[i].task,
						exitCode: -1, // -1 = still running
						messages: [],
						stderr: "",
						usage: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0, cost: 0, contextTokens: 0, turns: 0 },
					};
				}

				const emitParallelUpdate = () => {
					if (onUpdate) {
						const running = allResults.filter((r) => r.exitCode === -1).length;
						const done = allResults.filter((r) => r.exitCode !== -1).length;
						onUpdate({
							content: [
								{ type: "text", text: `Parallel: ${done}/${allResults.length} done, ${running} running...` },
							],
							details: makeDetails("parallel")([...allResults]),
						});
					}
				};

				const results = await mapWithConcurrencyLimit(params.tasks, MAX_CONCURRENCY, async (t, index) => {
					const result = await runSingleAgent(
						ctx.cwd,
						dispatchDefaults,
						{ model: t.model ?? params.model, thinking: (t.thinking ?? params.thinking) as ThinkingLevel | undefined },
						agents,
						t.agent,
						t.task,
						t.cwd,
						undefined,
						signal,
						// Per-task update callback
						(partial) => {
							if (partial.details?.results[0]) {
								allResults[index] = partial.details.results[0];
								emitParallelUpdate();
							}
						},
						makeDetails("parallel"),
					);
					allResults[index] = result;
					emitParallelUpdate();
					return result;
				});

				const successCount = results.filter((r) => !isFailedResult(r)).length;
				const summaries = results.map((r) => {
					const output = truncateParallelOutput(getResultOutput(r));
					const status = isFailedResult(r)
						? `failed${r.stopReason && r.stopReason !== "end" ? ` (${r.stopReason})` : ""}`
						: "completed";
					return `### [${r.agent}] ${status}\n\n${output}`;
				});
				return {
					content: [
						{
							type: "text",
							text: `Parallel: ${successCount}/${results.length} succeeded\n\n${summaries.join("\n\n---\n\n")}`,
						},
					],
					details: makeDetails("parallel")(results),
				};
			}

			if (params.agent && params.task) {
				const result = await runSingleAgent(
					ctx.cwd,
					dispatchDefaults,
					{ model: params.model, thinking: params.thinking as ThinkingLevel | undefined },
					agents,
					params.agent,
					params.task,
					params.cwd,
					undefined,
					signal,
					onUpdate,
					makeDetails("single"),
				);
				const isError = isFailedResult(result);
				if (isError) {
					const errorMsg = getResultOutput(result);
					return {
						content: [{ type: "text", text: `Agent ${result.stopReason || "failed"}: ${errorMsg}` }],
						details: makeDetails("single")([result]),
						isError: true,
					};
				}
				return {
					content: [{ type: "text", text: getFinalOutput(result.messages) || "(no output)" }],
					details: makeDetails("single")([result]),
				};
			}

			const available = agents.map((a) => `${a.name} (${a.source})`).join(", ") || "none";
			return {
				content: [{ type: "text", text: `Invalid parameters. Available agents: ${available}` }],
				details: makeDetails("single")([]),
			};
		},

		renderCall(args, theme, _context) {
			const scope: AgentScope = args.agentScope ?? "user";
			const callOv = [args.model, args.thinking].filter(Boolean).join(":");
			if (args.chain && args.chain.length > 0) {
				let text =
					theme.fg("toolTitle", theme.bold("subagent ")) +
					theme.fg("accent", `chain (${args.chain.length} steps)`) +
					theme.fg("muted", ` [${scope}]`) + (callOv ? theme.fg("accent", ` → ${callOv}`) : "");
				for (let i = 0; i < Math.min(args.chain.length, 3); i++) {
					const step = args.chain[i];
					// Clean up {previous} placeholder for display
					const cleanTask = step.task.replace(/\{previous\}/g, "").trim();
					const preview = cleanTask.length > 40 ? `${cleanTask.slice(0, 40)}...` : cleanTask;
					const stepOv = [step.model, step.thinking].filter(Boolean).join(":");
					text +=
						"\n  " +
						theme.fg("muted", `${i + 1}.`) +
						" " +
						theme.fg("accent", step.agent) +
						(theme.fg("dim", ` ${preview}`) + (stepOv ? theme.fg("accent", ` (${stepOv})`) : ""));
				}
				if (args.chain.length > 3) text += `\n  ${theme.fg("muted", `... +${args.chain.length - 3} more`)}`;
				return new Text(text, 0, 0);
			}
			if (args.tasks && args.tasks.length > 0) {
				let text =
					theme.fg("toolTitle", theme.bold("subagent ")) +
					theme.fg("accent", `parallel (${args.tasks.length} tasks)`) +
					theme.fg("muted", ` [${scope}]`) + (callOv ? theme.fg("accent", ` → ${callOv}`) : "");
				for (const t of args.tasks.slice(0, 3)) {
					const preview = t.task.length > 40 ? `${t.task.slice(0, 40)}...` : t.task;
				const tOv = [t.model, t.thinking].filter(Boolean).join(":");
					text += `\n  ${theme.fg("accent", t.agent)}${theme.fg("dim", ` ${preview}`)}` + (tOv ? theme.fg("accent", ` (${tOv})`) : "");
				}
				if (args.tasks.length > 3) text += `\n  ${theme.fg("muted", `... +${args.tasks.length - 3} more`)}`;
				return new Text(text, 0, 0);
			}
			const agentName = args.agent || "...";
			const preview = args.task ? (args.task.length > 60 ? `${args.task.slice(0, 60)}...` : args.task) : "...";
			let text =
				theme.fg("toolTitle", theme.bold("subagent ")) +
				theme.fg("accent", agentName) +
				theme.fg("muted", ` [${scope}]`) + (callOv ? theme.fg("accent", ` → ${callOv}`) : "");
			text += `\n  ${theme.fg("dim", preview)}`;
			return new Text(text, 0, 0);
		},

		renderResult(result, { expanded }, theme, _context) {
			const details = result.details as SubagentDetails | undefined;
			if (!details || details.results.length === 0) {
				const text = result.content[0];
				return new Text(text?.type === "text" ? text.text : "(no output)", 0, 0);
			}

			const mdTheme = getMarkdownTheme();

			const renderDisplayItems = (items: DisplayItem[], limit?: number) => {
				const toShow = limit ? items.slice(-limit) : items;
				const skipped = limit && items.length > limit ? items.length - limit : 0;
				const thinkingTotal = toShow.filter((i) => i.type === "thinking").length;
				let seenThinking = 0;
				let text = "";
				if (skipped > 0) text += theme.fg("muted", `... ${skipped} earlier items\n`);
				for (const item of toShow) {
					if (item.type === "text") {
						const preview = expanded ? item.text : item.text.split("\n").slice(0, 3).join("\n");
						text += `${theme.fg("toolOutput", preview)}\n`;
					} else if (item.type === "thinking") {
						seenThinking++;
						// Collapsed: only the latest thought + a hint (click row / Ctrl+O for full).
						if (!expanded && seenThinking < thinkingTotal) continue;
						const lines = item.text.split("\n");
						const preview = expanded ? item.text : lines.slice(0, 2).join("\n");
						const more = !expanded && lines.length > 2 ? theme.fg("dim", ` … (${lines.length - 2} more)`): "";
						text += `${theme.fg("dim", "💭 " + preview)}${more}\n`;
						if (!expanded && thinkingTotal > 0)
							text += `${theme.fg("muted", `💭 ${thinkingTotal} thinking block${thinkingTotal === 1 ? "" : "s"} — click row or Ctrl+O for full thought process`)}\n`;
					} else {
						text += `${theme.fg("muted", "→ ") + formatToolCall(item.name, item.args, theme.fg.bind(theme))}\n`;
					}
				}
				return text.trimEnd();
			};

			if (details.mode === "single" && details.results.length === 1) {
				const r = details.results[0];
				const isError = isFailedResult(r);
				const icon = isError ? theme.fg("error", "✗") : theme.fg("success", "✓");
				const displayItems = getDisplayItems(r.messages);
				const finalOutput = getFinalOutput(r.messages);

				if (expanded) {
					const container = new Container();
					let header = `${icon} ${theme.fg("toolTitle", theme.bold(r.agent))}${theme.fg("muted", ` (${r.agentSource})`)}`;
					if (isError && r.stopReason) header += ` ${theme.fg("error", `[${r.stopReason}]`)}`;
					container.addChild(new Text(header, 0, 0));
					if (isError && r.errorMessage)
						container.addChild(new Text(theme.fg("error", `Error: ${r.errorMessage}`), 0, 0));
					container.addChild(new Spacer(1));
					container.addChild(new Text(theme.fg("muted", "─── Task ───"), 0, 0));
					container.addChild(new Text(theme.fg("dim", r.task), 0, 0));
					container.addChild(new Spacer(1));
					container.addChild(new Text(theme.fg("muted", "─── Output ───"), 0, 0));
					if (displayItems.length === 0 && !finalOutput) {
						container.addChild(new Text(theme.fg("muted", "(no output)"), 0, 0));
					} else {
						for (const item of displayItems) {
							if (item.type === "toolCall")
								container.addChild(
									new Text(
										theme.fg("muted", "→ ") + formatToolCall(item.name, item.args, theme.fg.bind(theme)),
										0,
										0,
									),
								);
							else if (item.type === "thinking")
								container.addChild(new Text(theme.fg("dim", "thinking: " + item.text), 0, 0));
							else if (item.type === "text" && item.text !== finalOutput)
								container.addChild(new Text(theme.fg("toolOutput", item.text), 0, 0));
						}
						if (finalOutput) {
							container.addChild(new Spacer(1));
							container.addChild(new Markdown(finalOutput.trim(), 0, 0, mdTheme));
						}
					}
					const usageStr = formatUsageStats(r.usage, r.model, r.thinkingLevel);
					if (usageStr) {
						container.addChild(new Spacer(1));
						container.addChild(new Text(theme.fg("dim", usageStr), 0, 0));
					}
					return container;
				}

				let text = `${icon} ${theme.fg("toolTitle", theme.bold(r.agent))}${theme.fg("muted", ` (${r.agentSource})`)}`;
				if (isError && r.stopReason) text += ` ${theme.fg("error", `[${r.stopReason}]`)}`;
				if (isError && r.errorMessage) text += `\n${theme.fg("error", `Error: ${r.errorMessage}`)}`;
				else if (displayItems.length === 0) text += `\n${theme.fg("muted", "(no output)")}`;
				else {
					text += `\n${renderDisplayItems(displayItems, COLLAPSED_ITEM_COUNT)}`;
					if (displayItems.length > COLLAPSED_ITEM_COUNT) text += `\n${theme.fg("muted", "(Ctrl+O to expand)")}`;
				}
				const usageStr = formatUsageStats(r.usage, r.model, r.thinkingLevel);
				if (usageStr) text += `\n${theme.fg("dim", usageStr)}`;
				return new Text(text, 0, 0);
			}

			const aggregateUsage = (results: SingleResult[]) => {
				const total = { input: 0, output: 0, cacheRead: 0, cacheWrite: 0, cost: 0, turns: 0 };
				for (const r of results) {
					total.input += r.usage.input;
					total.output += r.usage.output;
					total.cacheRead += r.usage.cacheRead;
					total.cacheWrite += r.usage.cacheWrite;
					total.cost += r.usage.cost;
					total.turns += r.usage.turns;
				}
				return total;
			};

			if (details.mode === "chain") {
				const successCount = details.results.filter((r) => r.exitCode === 0).length;
				const icon = successCount === details.results.length ? theme.fg("success", "✓") : theme.fg("error", "✗");

				if (expanded) {
					const container = new Container();
					container.addChild(
						new Text(
							icon +
								" " +
								theme.fg("toolTitle", theme.bold("chain ")) +
								theme.fg("accent", `${successCount}/${details.results.length} steps`),
							0,
							0,
						),
					);

					for (const r of details.results) {
						const rIcon = r.exitCode === 0 ? theme.fg("success", "✓") : theme.fg("error", "✗");
						const displayItems = getDisplayItems(r.messages);
						const finalOutput = getFinalOutput(r.messages);

						container.addChild(new Spacer(1));
						container.addChild(
							new Text(
								`${theme.fg("muted", `─── Step ${r.step}: `) + theme.fg("accent", r.agent)} ${rIcon}`,
								0,
								0,
							),
						);
						container.addChild(new Text(theme.fg("muted", "Task: ") + theme.fg("dim", r.task), 0, 0));

						// Show thinking, tool calls, and intermediate text
						for (const item of displayItems) {
							if (item.type === "toolCall") {
								container.addChild(
									new Text(
										theme.fg("muted", "→ ") + formatToolCall(item.name, item.args, theme.fg.bind(theme)),
										0,
										0,
									),
								);
							} else if (item.type === "thinking") {
								container.addChild(new Text(theme.fg("dim", "thinking: " + item.text), 0, 0));
							} else if (item.type === "text" && item.text !== finalOutput) {
								container.addChild(new Text(theme.fg("toolOutput", item.text), 0, 0));
							}
						}

						// Show final output as markdown
						if (finalOutput) {
							container.addChild(new Spacer(1));
							container.addChild(new Markdown(finalOutput.trim(), 0, 0, mdTheme));
						}

						const stepUsage = formatUsageStats(r.usage, r.model, r.thinkingLevel);
						if (stepUsage) container.addChild(new Text(theme.fg("dim", stepUsage), 0, 0));
					}

					const usageStr = formatUsageStats(aggregateUsage(details.results));
					if (usageStr) {
						container.addChild(new Spacer(1));
						container.addChild(new Text(theme.fg("dim", `Total: ${usageStr}`), 0, 0));
					}
					return container;
				}

				// Collapsed view
				let text =
					icon +
					" " +
					theme.fg("toolTitle", theme.bold("chain ")) +
					theme.fg("accent", `${successCount}/${details.results.length} steps`);
				for (const r of details.results) {
					const rIcon = r.exitCode === 0 ? theme.fg("success", "✓") : theme.fg("error", "✗");
					const displayItems = getDisplayItems(r.messages);
					text += `\n\n${theme.fg("muted", `─── Step ${r.step}: `)}${theme.fg("accent", r.agent)} ${rIcon}`;
					if (displayItems.length === 0) text += `\n${theme.fg("muted", "(no output)")}`;
					else text += `\n${renderDisplayItems(displayItems, 5)}`;
				}
				const usageStr = formatUsageStats(aggregateUsage(details.results));
				if (usageStr) text += `\n\n${theme.fg("dim", `Total: ${usageStr}`)}`;
				text += `\n${theme.fg("muted", "(Ctrl+O to expand)")}`;
				return new Text(text, 0, 0);
			}

			if (details.mode === "parallel") {
				const running = details.results.filter((r) => r.exitCode === -1).length;
				const successCount = details.results.filter((r) => r.exitCode !== -1 && !isFailedResult(r)).length;
				const failCount = details.results.filter((r) => r.exitCode !== -1 && isFailedResult(r)).length;
				const isRunning = running > 0;
				const icon = isRunning
					? theme.fg("warning", "⏳")
					: failCount > 0
						? theme.fg("warning", "◐")
						: theme.fg("success", "✓");
				const status = isRunning
					? `${successCount + failCount}/${details.results.length} done, ${running} running`
					: `${successCount}/${details.results.length} tasks`;

				if (expanded && !isRunning) {
					const container = new Container();
					container.addChild(
						new Text(
							`${icon} ${theme.fg("toolTitle", theme.bold("parallel "))}${theme.fg("accent", status)}`,
							0,
							0,
						),
					);

					for (const r of details.results) {
						const rIcon = isFailedResult(r) ? theme.fg("error", "✗") : theme.fg("success", "✓");
						const displayItems = getDisplayItems(r.messages);
						const finalOutput = getFinalOutput(r.messages);

						container.addChild(new Spacer(1));
						container.addChild(
							new Text(`${theme.fg("muted", "─── ") + theme.fg("accent", r.agent)} ${rIcon}`, 0, 0),
						);
						container.addChild(new Text(theme.fg("muted", "Task: ") + theme.fg("dim", r.task), 0, 0));

						// Show thinking, tool calls, and intermediate text
						for (const item of displayItems) {
							if (item.type === "toolCall") {
								container.addChild(
									new Text(
										theme.fg("muted", "→ ") + formatToolCall(item.name, item.args, theme.fg.bind(theme)),
										0,
										0,
									),
								);
							} else if (item.type === "thinking") {
								container.addChild(new Text(theme.fg("dim", "thinking: " + item.text), 0, 0));
							} else if (item.type === "text" && item.text !== finalOutput) {
								container.addChild(new Text(theme.fg("toolOutput", item.text), 0, 0));
							}
						}

						// Show final output as markdown
						if (finalOutput) {
							container.addChild(new Spacer(1));
							container.addChild(new Markdown(finalOutput.trim(), 0, 0, mdTheme));
						}

						const taskUsage = formatUsageStats(r.usage, r.model, r.thinkingLevel);
						if (taskUsage) container.addChild(new Text(theme.fg("dim", taskUsage), 0, 0));
					}

					const usageStr = formatUsageStats(aggregateUsage(details.results));
					if (usageStr) {
						container.addChild(new Spacer(1));
						container.addChild(new Text(theme.fg("dim", `Total: ${usageStr}`), 0, 0));
					}
					return container;
				}

				// Collapsed view (or still running)
				let text = `${icon} ${theme.fg("toolTitle", theme.bold("parallel "))}${theme.fg("accent", status)}`;
				for (const r of details.results) {
					const rIcon =
						r.exitCode === -1
							? theme.fg("warning", "⏳")
							: isFailedResult(r)
								? theme.fg("error", "✗")
								: theme.fg("success", "✓");
					const displayItems = getDisplayItems(r.messages);
					text += `\n\n${theme.fg("muted", "─── ")}${theme.fg("accent", r.agent)} ${rIcon}`;
					if (displayItems.length === 0)
						text += `\n${theme.fg("muted", r.exitCode === -1 ? "(running...)" : "(no output)")}`;
					else text += `\n${renderDisplayItems(displayItems, 5)}`;
				}
				if (!isRunning) {
					const usageStr = formatUsageStats(aggregateUsage(details.results));
					if (usageStr) text += `\n\n${theme.fg("dim", `Total: ${usageStr}`)}`;
				}
				if (!expanded) text += `\n${theme.fg("muted", "(Ctrl+O to expand)")}`;
				return new Text(text, 0, 0);
			}

			const text = result.content[0];
			return new Text(text?.type === "text" ? text.text : "(no output)", 0, 0);
		},
	});

	pi.registerCommand("subagents", {
		description: "Browse subagent runs: view thought process, follow up, stop/collect detached.",
		handler: async (_args, ctx) => {
			await runSubagentsBrowser(ctx);
		},
	});

	pi.registerShortcut("alt+s", {
		description: "Talk to a subagent in this chat (Alt+S to switch back)",
		handler: async (ctx) => {
			try {
				if (attached && attached.sessionKey === sessionKeyNow()) {
					detachChat();
					return;
				}
				attached = null;
				switchSubagentSession(getCtxSessionId(ctx));
				noteDispatchContext(ctx);
				const runs = collectBrowserRuns();
				if (runs.length === 0) {
					ctx.ui.notify("No subagent runs in this session yet.", "info");
					return;
				}
				const picked = await pickDialog(
					ctx,
					`Talk to a subagent (${runs.length}) — Alt+S to switch back`,
					runs.map((r) => ({
						value: r.key,
						label: `${browserStatusIcon(r.status)} ${r.agent} — ${r.preview}`,
						description: `${r.kind}${r.turns ? ` · ${r.turns} turns` : ""} · ${browserElapsed(r.startedAt)}`,
					})),
				);
				if (!picked) return;
				const run = collectBrowserRuns().find((r) => r.key === picked.value);
				if (run) attachToRun(run);
			} catch {
			// Never break the editor for a shortcut.
			}
		},
	});

	pi.registerCommand("agents", {
		description: "Manage subagents: set model/thinking pins, create new agents.",
		handler: async (_args, ctx) => {
			await runAgentsManager(ctx);
		},
	});

	pi.registerTool({
		name: "subagent_tasks",
		label: "Subagent tasks",
		description: "Poll detached subagents started with subagent background:true. list/status/logs never block; collect returns the final output once (removes the handle); stop kills a running handle. Scoped per pi session.",
		parameters: Type.Object({
			action: StringEnum(["list", "status", "logs", "stop", "collect"] as const, {
				description: "list all handles; status/logs/stop/collect act on one handle.",
			}),
			handle: Type.Optional(Type.String({ description: "Handle like sa-1 (not needed for list)." })),
			tailLines: Type.Optional(Type.Number({ description: "Log tail lines. Default 30." })),
		}),
		async execute(_toolCallId, params, _signal, _onUpdate, ctx) {
			switchSubagentSession(getCtxSessionId(ctx));
			attachWidgetSink(ctx.ui, ctx.hasUI);
			const details = () => ({ handles: [...bgHandles.values()].map(bgSummary) });
			const unknown = () => ({
				content: [{ type: "text", text: `Unknown handle: ${params.handle ?? "(none)"}.` }],
				details: details(),
				isError: true as const,
			});
			switch (params.action) {
				case "list": {
					const lines = [...bgHandles.values()].map((h) => `${h.handle} [${h.status}]: ${h.agent} ${h.preview}`);
					return { content: [{ type: "text", text: lines.join("\n") || "No detached subagents." }], details: details() };
				}
				case "status": {
					const h = params.handle ? bgHandles.get(params.handle) : undefined;
					if (!h) return unknown();
					const spec = h.model ? ` (${shortModelName(h.model)}${h.thinking ? `:${h.thinking}` : ""})` : "";
					return {
						content: [{ type: "text", text: `${h.handle} [${h.status}]: ${h.agent}${spec} ${h.preview} \u00b7 ${h.usage.turns} turns` }],
						details: details(),
				};
				}
				case "logs": {
					const h = params.handle ? bgHandles.get(params.handle) : undefined;
					if (!h) return unknown();
					const out = getFinalOutput(h.messages) || "(no output yet)";
					const tail = out.split("\n").slice(-(params.tailLines ?? 30)).join("\n");
					const err = bgFailed(h) && h.errorMessage ? `\nError: ${h.errorMessage}` : "";
					const thoughts = getThinkingBlocks(h.messages);
					const latestThought = thoughts.length > 0 ? thoughts[thoughts.length - 1].split("\n").slice(0, 12).join("\n") : "";
					const thoughtSection = latestThought
						? `\n--- latest thinking (${thoughts.length} block${thoughts.length === 1 ? "" : "s"}, /subagents for full) ---\n${latestThought}`
						: "";
					return { content: [{ type: "text", text: `${h.handle} [${h.status}]:\n${tail}${err}${thoughtSection}` }], details: details() };
				}
				case "stop": {
					const h = params.handle ? bgHandles.get(params.handle) : undefined;
					if (!h) return unknown();
					if (h.status !== "running") return { content: [{ type: "text", text: `${h.handle} already ${h.status}.` }], details: details() };
					stopDetached(h);
					return { content: [{ type: "text", text: `Stopping ${h.handle}.` }], details: details() };
				}
				case "collect": {
					const h = params.handle ? bgHandles.get(params.handle) : undefined;
					if (!h) return unknown();
					if (h.status === "running")
						return { content: [{ type: "text", text: `${h.handle} still running (${h.usage.turns} turns). Try again later.` }], details: details() };
					const out = bgFailed(h)
						? h.errorMessage || h.stderr || getFinalOutput(h.messages) || "(no output)"
						: getFinalOutput(h.messages) || "(no output)";
					forgetDetached(h);
					return {
						content: [{ type: "text", text: `${h.handle} [${h.status}]:\n${out}` }],
						details: { handles: [...bgHandles.values()].map(bgSummary) },
						isError: bgFailed(h),
				};
				}
				default: {
					return { content: [{ type: "text", text: `Unknown action: ${String(params.action)}.` }], details: details(), isError: true };
				}
			}
		},
		renderCall(args, theme, _context) {
			let text = theme.fg("toolTitle", theme.bold("subagent_tasks ")) + theme.fg("accent", String(args.action));
			if (args.handle) text += theme.fg("dim", ` ${args.handle}`);
			return new Text(text, 0, 0);
		},
		renderResult(result, _opts, theme, _context) {
			const details = result.details as { handles: any[] } | undefined;
			const first = result.content[0];
			let text = first?.type === "text" ? first.text : "(no output)";
			for (const h of details?.handles ?? []) {
				text += `\n${theme.fg("muted", `${h.handle} [${h.status}] ${h.agent}`)}`;
			}
			return new Text(text, 0, 0);
		},
	});
}
