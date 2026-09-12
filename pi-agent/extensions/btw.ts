/**
 * /btw — side questions for pi (a from-scratch port of Claude Code's /btw).
 *
 * Ask a quick question about the current session without derailing it: the
 * answer is generated from a read-only snapshot of the conversation and is
 * shown in a panel. Nothing is added to the main conversation, so it costs a
 * single isolated model call and never pollutes the agent's context.
 *
 *   /btw <question>   ask a side question
 *   /btw             reopen the most recent side question
 *
 * Panel keys:
 *   [ or Shift+←      previous side question
 *   ] or Shift+→      next side question
 *   c                 copy the raw markdown answer
 *   Enter / Esc       close
 */

import { spawnSync } from "node:child_process";
import type { AgentMessage } from "@earendil-works/pi-agent-core";
import { type Message, type UserMessage, uuidv7 } from "@earendil-works/pi-ai";
import type { ExtensionAPI, ExtensionCommandContext, ExtensionContext, SessionEntry } from "@earendil-works/pi-coding-agent";
import {
	BorderedLoader,
	convertToLlm,
	DynamicBorder,
	getMarkdownTheme,
	serializeConversation,
} from "@earendil-works/pi-coding-agent";
import {
	Container,
	Key,
	Markdown,
	matchesKey,
	sliceByColumn,
	stripTerminalSequences,
	Text,
	type TUI,
	type TuiMouseEvent,
	visibleWidth,
} from "@earendil-works/pi-tui";

const ENTRY_TYPE = "btw-exchange";
const MAX_CONTEXT_CHARS = 120_000;

const SYSTEM_PROMPT = `You are answering a "by the way" side question about an ongoing coding session. You are given the conversation so far and a single side question.

Rules:
- Answer ONLY the side question. It is an aside, not a new task.
- Be direct and concise: start with the answer, then add only the context that is needed. Prefer a short paragraph or a tight list.
- Use the conversation as context, but do NOT continue the main task, do NOT propose or make edits, and do NOT call tools.
- If the answer is not present in the conversation, say so briefly instead of guessing.
- No filler openers ("Great question", "Sure"). No restating the question.`;

interface BtwExchange {
	question: string;
	answer: string;
	timestamp: number;
}

/** Convert a session entry to an AgentMessage, honoring compaction summaries. */
function entryToMessage(entry: SessionEntry): AgentMessage | undefined {
	if (entry.type === "message") return entry.message;
	if (entry.type === "compaction") {
		return {
			role: "compactionSummary",
			summary: entry.summary,
			tokensBefore: entry.tokensBefore,
			timestamp: new Date(entry.timestamp).getTime(),
		};
	}
	return undefined;
}

function branchMessages(branch: SessionEntry[]): AgentMessage[] {
	let compactionIndex = -1;
	for (let i = branch.length - 1; i >= 0; i--) {
		if (branch[i].type === "compaction") {
			compactionIndex = i;
			break;
		}
	}
	if (compactionIndex < 0) return branch.map(entryToMessage).filter((m): m is AgentMessage => m !== undefined);

	const compaction = branch[compactionIndex];
	const firstKeptIndex =
		compaction.type === "compaction" ? branch.findIndex((entry) => entry.id === compaction.firstKeptEntryId) : -1;
	const compacted = [
		compaction,
		...(firstKeptIndex >= 0 ? branch.slice(firstKeptIndex, compactionIndex) : []),
		...branch.slice(compactionIndex + 1),
	];
	return compacted.map(entryToMessage).filter((m): m is AgentMessage => m !== undefined);
}

/** Serialize the current conversation, keeping the most recent content. */
function buildContextText(ctx: ExtensionCommandContext): string {
	const llmMessages = convertToLlm(branchMessages(ctx.sessionManager.getBranch()));
	const serialized = serializeConversation(llmMessages).trim();
	if (serialized.length <= MAX_CONTEXT_CHARS) return serialized;
	return `[earlier conversation truncated]\n\n${serialized.slice(-MAX_CONTEXT_CHARS)}`;
}

function copyToClipboard(text: string): boolean {
	const platform = process.platform;
	const command = platform === "darwin" ? "pbcopy" : platform === "win32" ? "clip" : "xclip";
	const args = platform === "linux" ? ["-selection", "clipboard"] : [];
	try {
		const result = spawnSync(command, args, { input: text });
		return result.status === 0;
	} catch {
		return false;
	}
}

/** Run one isolated model call for a side question. */
async function askSideQuestion(ctx: ExtensionCommandContext, question: string): Promise<string | null> {
	const model = ctx.model;
	if (!model) {
		ctx.ui.notify("No model selected", "error");
		return null;
	}
	const contextText = buildContextText(ctx);
	const userMessage: UserMessage = {
		role: "user",
		content: [
			{
				type: "text",
				text: `<conversation>\n${contextText || "(no conversation yet)"}\n</conversation>\n\n## Side question\n${question}`,
			},
		],
		timestamp: Date.now(),
	};

	return ctx.ui.custom<string | null>((tui, theme, _kb, done) => {
		const loader = new BorderedLoader(tui, theme, `btw: thinking…`);
		loader.onAbort = () => done(null);

		const run = async (): Promise<string | null> => {
			const response = await ctx.modelRegistry.complete(
				model,
				{ systemPrompt: SYSTEM_PROMPT, messages: [userMessage] },
				{ signal: loader.signal, cacheRetention: "none", sessionId: uuidv7() },
			);
			if (response.stopReason === "aborted") return null;
			const text = response.content
				.filter((c): c is { type: "text"; text: string } => c.type === "text")
				.map((c) => c.text)
				.join("\n")
				.trim();
			return text || "(empty response)";
		};

		run()
			.then(done)
			.catch((error) => {
				console.error("btw generation failed:", error);
				done(null);
			});
		return loader;
	});
}

/** Show the side-question panel with history navigation and copy support. */
async function showPanel(ctx: ExtensionCommandContext, history: BtwExchange[]): Promise<void> {
	if (history.length === 0) {
		ctx.ui.notify("No side questions yet. Try /btw <question>", "info");
		return;
	}

	await ctx.ui.custom<void>((tui: TUI, theme, _kb, done) => {
		let index = history.length - 1;
		let flash: string | undefined;
		let flashTimer: ReturnType<typeof setTimeout> | undefined;

		const setFlash = (message: string) => {
			flash = message;
			if (flashTimer) clearTimeout(flashTimer);
			flashTimer = setTimeout(() => {
				flash = undefined;
				tui.requestRender();
			}, 1500);
		};

		let rendered: string[] = [];
		let dragging = false;
		let selection: { ax: number; ay: number; fx: number; fy: number } | undefined;

		/** Ordered start/end points for the current selection, if non-empty. */
		const selectionRange = () => {
			if (!selection) return undefined;
			const { ax, ay, fx, fy } = selection;
			const forward = ay < fy || (ay === fy && ax <= fx);
			const start = forward ? { x: ax, y: ay } : { x: fx, y: fy };
			const end = forward ? { x: fx, y: fy } : { x: ax, y: ay };
			if (start.y === end.y && start.x === end.x) return undefined;
			return { start, end };
		};

		/** Apply a background highlight to the selected region of the rendered lines. */
		const highlightSelection = (lines: string[]): string[] => {
			const range = selectionRange();
			if (!range) return lines;
			const out = lines.slice();
			for (let y = range.start.y; y <= range.end.y && y < out.length; y++) {
				if (y < 0) continue;
				const line = out[y];
				const width = visibleWidth(line);
				const startCol = y === range.start.y ? range.start.x : 0;
				const endCol = y === range.end.y ? range.end.x : width;
				const from = Math.max(0, Math.min(startCol, width));
				const to = Math.max(from, Math.min(endCol, width));
				if (to <= from) continue;
				const before = sliceByColumn(line, 0, from);
				const mid = sliceByColumn(line, from, to - from);
				const after = sliceByColumn(line, to, Math.max(0, width - to));
				out[y] = before + theme.bg("selectedBg", mid) + after;
			}
			return out;
		};

		/** Plain text for the current selection. */
		const extractSelection = (): string => {
			const range = selectionRange();
			if (!range) return "";
			const parts: string[] = [];
			for (let y = range.start.y; y <= range.end.y && y < rendered.length; y++) {
				if (y < 0) continue;
				const plain = stripTerminalSequences(rendered[y]);
				const width = visibleWidth(plain);
				const startCol = y === range.start.y ? range.start.x : 0;
				const endCol = y === range.end.y ? range.end.x : width;
				const from = Math.max(0, Math.min(startCol, width));
				const to = Math.max(from, Math.min(endCol, width));
				parts.push(sliceByColumn(plain, from, to - from));
			}
			return parts.join("\n");
		};

		const clearSelection = () => {
			selection = undefined;
			dragging = false;
		};

		const render = (width: number): string[] => {
			const exchange = history[index];
			const container = new Container();
			container.addChild(new DynamicBorder((s: string) => theme.fg("accent", s)));

			const title = theme.fg("accent", theme.bold("btw")) + theme.fg("dim", `  side question ${index + 1}/${history.length}`);
			container.addChild(new Text(title, 1, 0));
			container.addChild(new Text("", 0, 0));
			container.addChild(new Text(theme.fg("muted", "Q  ") + theme.fg("text", exchange.question), 1, 0));
			container.addChild(new Text("", 0, 0));
			container.addChild(new Markdown(exchange.answer, 1, 1, getMarkdownTheme()));
			container.addChild(new Text("", 0, 0));

			const hints: string[] = [];
			if (history.length > 1) hints.push("[ ] history");
			hints.push("drag to copy");
			hints.push("c copy all");
			hints.push("Enter/Esc close");
			const footer = flash ? theme.fg("success", flash) : theme.fg("dim", hints.join("  ·  "));
			container.addChild(new Text(footer, 1, 0));
			container.addChild(new DynamicBorder((s: string) => theme.fg("accent", s)));

			const lines = container.render(width);
			rendered = lines;
			return highlightSelection(lines);
		};

		return {
			render,
			invalidate() {},
			handleInput(data: string) {
				if (matchesKey(data, "escape") || matchesKey(data, "enter")) {
					if (flashTimer) clearTimeout(flashTimer);
					done(undefined);
					return;
				}
				if (data === "[" || matchesKey(data, Key.shift("left"))) {
					if (index > 0) index--;
					clearSelection();
					tui.requestRender();
					return;
				}
				if (data === "]" || matchesKey(data, Key.shift("right"))) {
					if (index < history.length - 1) index++;
					clearSelection();
					tui.requestRender();
					return;
				}
				if (data === "c") {
					const exchange = history[index];
					const markdown = `**Q:** ${exchange.question}\n\n${exchange.answer}`;
					setFlash(copyToClipboard(markdown) ? "copied to clipboard" : "copy failed");
					tui.requestRender();
				}
			},
			handleMouse(event: TuiMouseEvent) {
				if (event.button !== "left") return undefined;
				if (event.type === "press") {
					dragging = true;
					selection = { ax: event.x, ay: event.y, fx: event.x, fy: event.y };
					return { handled: true, capture: true, focus: true };
				}
				if ((event.type === "drag" || event.type === "move") && dragging) {
					if (selection) selection = { ...selection, fx: event.x, fy: event.y };
					return { handled: true, capture: true, render: true };
				}
				if (event.type === "release") {
					if (!dragging) return undefined;
					dragging = false;
					const text = extractSelection().trim();
					if (!text) {
						clearSelection();
						return { handled: true, focus: true, render: true };
					}
					setFlash(copyToClipboard(text) ? "copied selection" : "copy failed");
					return { handled: true, focus: true, render: true };
				}
				return undefined;
			},
			dispose() {
				if (flashTimer) clearTimeout(flashTimer);
			},
		};
	});
}

export default function btwExtension(pi: ExtensionAPI) {
	let history: BtwExchange[] = [];

	const restore = (ctx: ExtensionContext) => {
		history = [];
		for (const entry of ctx.sessionManager.getBranch()) {
			if (entry.type === "custom" && entry.customType === ENTRY_TYPE) {
				const data = entry.data as BtwExchange | undefined;
				if (data?.question && data?.answer) history.push(data);
			}
		}
	};

	pi.on("session_start", async (_event, ctx) => restore(ctx));
	pi.on("session_tree", async (_event, ctx) => restore(ctx));

	pi.registerCommand("btw", {
		description: "Ask a side question about this session without adding to the conversation",
		handler: async (args, ctx) => {
			if (!ctx.hasUI) {
				ctx.ui.notify("/btw requires interactive mode", "error");
				return;
			}

			const question = args.trim();
			if (!question) {
				await showPanel(ctx, history);
				return;
			}

			const answer = await askSideQuestion(ctx, question);
			if (answer === null) {
				ctx.ui.notify("btw cancelled", "info");
				return;
			}

			const exchange: BtwExchange = { question, answer, timestamp: Date.now() };
			history.push(exchange);
			pi.appendEntry(ENTRY_TYPE, exchange);
			await showPanel(ctx, history);
		},
	});
}
