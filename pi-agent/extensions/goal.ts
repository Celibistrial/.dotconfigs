/**
 * /goal extension — keep Pi working toward a completion condition.
 *
 * Inspired by Claude Code's /goal:
 *   /goal <condition>  — set a goal (replaces any active goal) and start work immediately
 *   /goal              — show status
 *   /goal clear        — clear the active goal (aliases: stop, off, reset, none, cancel)
 *
 * After each settled agent run, a small evaluator model judges the transcript
 * against the condition (met / not_yet / impossible). If not yet met, Pi
 * automatically starts another turn. The goal clears on met/impossible,
 * on unrecoverable turn errors, or via /goal clear.
 *
 * Write conditions the transcript can prove, e.g.:
 *   /goal all tests in test/auth pass (npm test exits 0) and lint is clean
 *   /goal migrate src/api to v2 until tsc --noEmit exits 0, or stop after 20 turns
 */

import * as fs from "node:fs";
import * as path from "node:path";
import type { ExtensionAPI, ExtensionContext } from "@earendil-works/pi-coding-agent";
import { getAgentDir } from "@earendil-works/pi-coding-agent";
import { uuidv7 } from "@earendil-works/pi-ai";

type Verdict = "met" | "not_yet" | "impossible";

interface ActiveGoal {
	condition: string;
	startTime: number;
	turnsEvaluated: number;
	lastReason: string;
	consecutiveEmptyRuns: number;
}

interface CompletedGoal {
	condition: string;
	verdict: string;
	reason: string;
	durationMs: number;
	turns: number;
}

const CLEAR_ALIASES = new Set(["clear", "stop", "off", "reset", "none", "cancel"]);
const MAX_CONDITION_CHARS = 4000;
const NO_TOOL_STALL_LIMIT = 3;
const TRANSCRIPT_CHAR_BUDGET = 30000;

const EVALUATOR_SYSTEM = [
	"You are a goal completion evaluator for a coding agent.",
	"Judge ONLY from the conversation transcript provided. You cannot run commands or read files.",
	"Return ONLY JSON: {\"verdict\": \"met\"|\"not_yet\"|\"impossible\", \"reason\": \"<short, actionable>\"}",
	"- \"met\": the transcript contains clear evidence the condition holds (passing test output, clean build log, empty queue listing, file contents showing the requirement). If the condition includes a clause like \"or stop after N turns\" and turnsTaken >= N, return \"met\" with reason \"turn budget reached\".",
	"- \"not_yet\": work remains. The reason must state the single most important next step.",
	"- \"impossible\": the condition can never be satisfied (contradictory, references nonexistent resources, blocked on unavailable external input). Be conservative — use only when truly impossible, not merely difficult.",
	"Be strict about evidence: claims without logs, diffs, or output excerpts are \"not_yet\".",
].join("\n");

function formatDuration(ms: number): string {
	const s = Math.max(0, Math.floor(ms / 1000));
	if (s < 60) return `${s}s`;
	const m = Math.floor(s / 60);
	if (m < 60) return `${m}m ${s % 60}s`;
	const h = Math.floor(m / 60);
	return `${h}h ${m % 60}m`;
}

function extractText(content: unknown): string {
	if (typeof content === "string") return content;
	if (!Array.isArray(content)) return "";
	const parts: string[] = [];
	for (const block of content as Array<{ type?: string; text?: string }>) {
		if (block && block.type === "text" && typeof block.text === "string") parts.push(block.text);
	}
	return parts.join("\n");
}

function truncate(s: string, n: number): string {
	if (s.length <= n) return s;
	return `${s.slice(0, n)}…[truncated ${s.length - n} chars]`;
}

function buildTranscript(branch: any[], maxChars: number): string {
	const lines: string[] = [];
	for (const entry of branch) {
		try {
			if (!entry || typeof entry !== "object") continue;
			if (entry.type === "message") {
				const msg = entry.message;
				if (!msg || typeof msg.role !== "string") continue;
				if (msg.role === "user") {
					const text = extractText(msg.content).trim();
					if (text) lines.push(`User: ${truncate(text, 2000)}`);
				} else if (msg.role === "assistant") {
					const content = Array.isArray(msg.content) ? msg.content : [];
					const text = content
						.filter((b: any) => b?.type === "text" && typeof b.text === "string")
						.map((b: any) => b.text)
						.join("\n")
						.trim();
					const calls = content.filter((b: any) => b?.type === "toolCall");
					if (text) lines.push(`Assistant: ${truncate(text, 2000)}`);
					for (const call of calls.slice(0, 20)) {
						const args = JSON.stringify(call.arguments ?? {});
						lines.push(`Tool call ${call.name}: ${truncate(args, 500)}`);
					}
					if (calls.length > 20) lines.push(`[${calls.length - 20} more tool calls omitted]`);
					if (!text && calls.length === 0 && typeof msg.errorMessage === "string" && msg.errorMessage) {
						lines.push(`Assistant error: ${truncate(msg.errorMessage, 1000)}`);
					}
				} else if (msg.role === "toolResult") {
					const text = extractText(msg.content).trim();
					if (text) {
						lines.push(
							`Tool ${msg.toolName ?? "unknown"} result${msg.isError ? " (error)" : ""}: ${truncate(text, 2500)}`,
						);
					}
				} else if (msg.role === "custom") {
					const content = typeof msg.content === "string" ? msg.content : extractText(msg.content);
					if (msg.customType === "goal" && content.trim()) {
						lines.push(`Goal note: ${truncate(content.trim(), 1000)}`);
					}
				} else if (msg.role === "compactionSummary") {
					if (typeof msg.summary === "string" && msg.summary.trim()) {
						lines.push(`Summary of earlier work: ${truncate(msg.summary.trim(), 2000)}`);
					}
				} else if (msg.role === "branchSummary") {
					if (typeof msg.summary === "string" && msg.summary.trim()) {
						lines.push(`Abandoned branch summary: ${truncate(msg.summary.trim(), 1000)}`);
					}
				}
			} else if (entry.type === "compaction" && typeof entry.summary === "string") {
				lines.push(`Summary of earlier work: ${truncate(entry.summary.trim(), 2000)}`);
			} else if (entry.type === "branch_summary" && typeof entry.summary === "string") {
				lines.push(`Abandoned branch summary: ${truncate(entry.summary.trim(), 1000)}`);
			}
		} catch {
			// Skip malformed entries — never let transcript building break the loop.
		}
	}
	const full = lines.join("\n\n");
	if (full.length <= maxChars) return full;
	return `[earlier transcript omitted]\n\n${full.slice(full.length - maxChars)}`;
}

function parseVerdict(raw: string): { verdict: Verdict; reason: string } {
	const fallbackReason = truncate(raw.trim(), 300) || "no reason given";
	try {
		const match = raw.match(/\{[\s\S]*\}/);
		if (!match) throw new Error("no json");
		const parsed = JSON.parse(match[0]) as { verdict?: unknown; reason?: unknown };
		const v = String(parsed.verdict ?? "").toLowerCase().replace(/[\s-]+/g, "_");
		const reason = typeof parsed.reason === "string" && parsed.reason.trim() ? parsed.reason.trim() : fallbackReason;
		if (v === "met" || v === "completed" || v === "done" || v === "achieved") return { verdict: "met", reason };
		if (v === "impossible" || v === "failed" || v === "unachievable") return { verdict: "impossible", reason };
		return { verdict: "not_yet", reason };
	} catch {
		const lower = raw.toLowerCase();
		if (lower.includes("impossible") || lower.includes("unachievable") || lower.includes("never be satisfied")) {
			return { verdict: "impossible", reason: fallbackReason };
		}
		if (
			(lower.includes("met") || lower.includes("achieved") || lower.includes("complete") || lower.includes("done")) &&
			!lower.includes("not yet") &&
			!lower.includes("not_yet") &&
			!lower.includes("not met") &&
			!lower.includes("not complete")
		) {
			return { verdict: "met", reason: fallbackReason };
		}
		return { verdict: "not_yet", reason: fallbackReason };
	}
}

function goalEvaluatorFile(): string | null {
	try {
		return path.join(getAgentDir(), "goal-evaluator.json");
	} catch {
		return null;
	}
}

function readPersistedEvaluatorModel(): string {
	try {
		const file = goalEvaluatorFile();
		if (!file) return "";
		const parsed = JSON.parse(fs.readFileSync(file, "utf8")) as { model?: unknown };
		return typeof parsed.model === "string" ? parsed.model.trim() : "";
	} catch {
		return "";
	}
}

function resolveEvaluatorId(ctx: ExtensionContext, id: string): any | null {
	// Returns the registry model for a "provider/id" or bare catalogue id, else null.
	try {
		const slash = id.indexOf("/");
		if (slash > 0) {
			const found = ctx.modelRegistry.find(id.slice(0, slash), id.slice(slash + 1));
			if (found && ctx.modelRegistry.hasConfiguredAuth(found)) return found;
			return null;
		}
		const available = (ctx.modelRegistry.getAvailable?.() ?? []) as any[];
		return available.find((m) => m?.id === id && ctx.modelRegistry.hasConfiguredAuth(m)) ?? null;
	} catch {
		return null;
	}
}

function evaluatorOverride(ctx: ExtensionContext): { id: string; source: "env" | "file" } | null {
	// Env wins as the explicit process-level override; persisted /agents pin next.
	// Returns the raw id (resolution happens in findEvaluatorModel so bogus
	// values fall through to automatic selection instead of breaking goals).
	try {
		const env = (process.env.PI_GOAL_MODEL ?? "").trim();
		if (env) return { id: env, source: "env" };
	} catch {
		// ignore
	}
	const saved = readPersistedEvaluatorModel();
	if (saved) return { id: saved, source: "file" };
	return null;
}

function isRealtimeModelId(id: unknown): boolean {
	// ":batch" suffixed endpoints are async Batch API jobs, not realtime completions.
	return !/:batch$/i.test(String(id ?? ""));
}

function findEvaluatorModel(ctx: ExtensionContext): any {
	// Prefer a cheap model with configured auth when one is available; otherwise
	// fall back to the active model so evaluation always works out of the box.
	// Override with PI_GOAL_MODEL="provider/model-id" or a bare model id.
	try {
		const ov = evaluatorOverride(ctx);
		if (ov) {
			const resolved = resolveEvaluatorId(ctx, ov.id);
			if (resolved) return resolved;
			// Bogus override: fall through to automatic selection.
		}
		const available = ((ctx.modelRegistry.getAvailable?.() ?? []) as any[]).filter(
			(m) => isRealtimeModelId(m?.id) && ctx.modelRegistry.hasConfiguredAuth(m),
		);
		// Prefer cheap, non-reasoning, non-free models. Reasoning models can burn
		// the whole token budget on thinking and return empty text, and :free
		// endpoints are rate-limited. Stable sort keeps catalogue order in-tier.
		const cheap = available.filter((m) => /haiku|flash-lite|flash|mini/i.test(m?.id ?? ""));
		const rank = (m: any) => (m?.reasoning ? 2 : 0) + (/:free$/i.test(String(m?.id ?? "")) ? 1 : 0);
		cheap.sort((a, b) => rank(a) - rank(b));
		if (cheap[0]) return cheap[0];
	} catch {
		// Fall through to the active model.
	}
	return ctx.model;
}

async function evaluateGoal(
	ctx: ExtensionContext,
	goal: ActiveGoal,
): Promise<{ verdict: Verdict; reason: string }> {
	const model = findEvaluatorModel(ctx);
	if (!model) throw new Error("no model selected — select a model before using /goal");
	if (!ctx.modelRegistry.hasConfiguredAuth(model)) {
		throw new Error(`no authentication for evaluator model ${(model as any)?.id ?? "unknown"}`);
	}
	let branch: any[] = [];
	try {
		branch = ctx.sessionManager.buildContextEntries() as any[];
	} catch {
		branch = ctx.sessionManager.getBranch() as any[];
	}
	const transcript = buildTranscript(branch, TRANSCRIPT_CHAR_BUDGET);
	const elapsed = formatDuration(Date.now() - goal.startTime);
	const userText = [
		`Goal: ${goal.condition}`,
		`Turns taken (evaluations so far): ${goal.turnsEvaluated}`,
		`Elapsed: ${elapsed}`,
		"",
		"Transcript (most recent last, possibly truncated to the tail):",
		"<transcript>",
		transcript || "(empty transcript)",
		"</transcript>",
		"",
		"Decide the verdict.",
	].join("\n");

	const attempt = async (m: any) => {
		const response = await ctx.modelRegistry.complete(
			m,
			{
				systemPrompt: EVALUATOR_SYSTEM,
				messages: [
					{
						role: "user" as const,
						content: [{ type: "text" as const, text: userText }],
						timestamp: Date.now(),
					},
				],
			},
			{
				maxTokens: (m as any)?.reasoning ? 2500 : 1000,
				cacheRetention: "none",
				sessionId: uuidv7(),
			},
		);
		return (response.content ?? [])
			.filter((c): c is { type: "text"; text: string } => (c as any)?.type === "text")
			.map((c) => c.text)
			.join("\n")
			.trim();
	};

	const modelId = (m: any) => String(m?.id ?? (m === ctx.model ? "active model" : "unknown"));
	let text = await attempt(model);
	if (!text) {
		// Cheap/reasoning models sometimes return thinking with no text (or just
		// hiccup) — retry once with the active model before giving up.
		const fallback = ctx.model && ctx.model !== model ? ctx.model : null;
		if (fallback) {
			try {
				if (ctx.modelRegistry.hasConfiguredAuth(fallback)) text = await attempt(fallback);
			} catch {
				// Fall through to the empty-response error below.
			}
		}
	}
	if (!text) throw new Error(`evaluator ${modelId(model)} returned empty response`);
	return parseVerdict(text);
}

function statusText(active: ActiveGoal | null, completed: CompletedGoal | null): string {
	if (active) {
		return [
			"◎ Goal active",
			`Condition: ${active.condition}`,
			`Elapsed: ${formatDuration(Date.now() - active.startTime)} · Turns evaluated: ${active.turnsEvaluated}`,
			`Last: ${active.lastReason}`,
		].join("\n");
	}
	if (completed) {
		return [
			`Goal ${completed.verdict === "met" ? "achieved" : completed.verdict} (no active goal)`,
			`Condition: ${completed.condition}`,
			`Took ${completed.turns} turn(s), ${formatDuration(completed.durationMs)}: ${completed.reason}`,
			"Set a new one with /goal <condition>.",
		].join("\n");
	}
	return [
		"No goal set.",
		"Usage:",
		"  /goal <condition> — e.g. /goal all tests in test/auth pass (npm test exits 0) and lint is clean",
		"  /goal — show status",
		"  /goal clear — stop the active goal",
		"Tip: include how to prove it (command that must exit 0) and optionally a bound like “or stop after 20 turns”.",
	].join("\n");
}

export default function (pi: ExtensionAPI) {
	let activeGoal: ActiveGoal | null = null;
	let lastCompleted: CompletedGoal | null = null;
	let evaluating = false;
	let toolsUsedThisRun = 0;

	function updateStatus(ctx: ExtensionContext) {
		try {
			if (activeGoal) {
				const label = `◎ goal ${formatDuration(Date.now() - activeGoal.startTime)} · T${activeGoal.turnsEvaluated}`;
				ctx.ui.setStatus("goal", ctx.ui.theme.fg("accent", label));
				ctx.ui.setWidget(
					"goal",
					[`◎ ${truncate(activeGoal.condition, 120)}`, `T${activeGoal.turnsEvaluated} · ${truncate(activeGoal.lastReason, 120)}`],
				);
			} else {
				ctx.ui.setStatus("goal", undefined);
				ctx.ui.setWidget("goal", undefined);
			}
		} catch {
			// Status UI is best-effort (e.g. print/JSON modes).
		}
	}

	function notify(ctx: ExtensionContext, message: string, level: "info" | "warning" | "error" = "info") {
		try {
			if (ctx.hasUI) ctx.ui.notify(message, level);
		} catch {
			// ignore UI errors
		}
	}

	function clearActive(ctx: ExtensionContext, event: "clear" | "achieved" | "failed", reason: string) {
		if (!activeGoal) {
			notify(ctx, "No goal set.", "warning");
			return;
		}
		const done: CompletedGoal = {
			condition: activeGoal.condition,
			verdict: event === "achieved" ? "met" : event === "failed" ? "failed" : "cleared",
			reason,
			durationMs: Date.now() - activeGoal.startTime,
			turns: activeGoal.turnsEvaluated,
		};
		try {
			pi.appendEntry("goal", { event, condition: done.condition, reason, turns: done.turns });
		} catch {
			// persistence is best-effort
		}
		if (event !== "clear") lastCompleted = done;
		else lastCompleted = done;
		const label = event === "achieved" ? "Goal achieved" : event === "failed" ? "Goal failed" : "Goal cleared";
		notify(ctx, `${label}: ${done.condition}`, event === "failed" ? "error" : "info");
		activeGoal = null;
		updateStatus(ctx);
	}

	pi.on("session_start", async (_event, ctx) => {
		activeGoal = null;
		evaluating = false;
		toolsUsedThisRun = 0;
		// Session-scoped goals: restore the condition if the active branch still
		// has an unset goal, but reset timer/turns like Claude Code does.
		try {
			const branch = ctx.sessionManager.getBranch() as any[];
			let lastSet: string | null = null;
			for (const entry of branch) {
				if (entry?.type === "custom" && entry.customType === "goal") {
					const d = entry.data as any;
					if (d?.event === "set" && typeof d.condition === "string") lastSet = d.condition;
					else if (d?.event === "clear" || d?.event === "achieved" || d?.event === "failed") lastSet = null;
				}
			}
			if (lastSet) {
				activeGoal = {
					condition: lastSet,
					startTime: Date.now(),
					turnsEvaluated: 0,
					lastReason: "Goal restored from session — continuing",
					consecutiveEmptyRuns: 0,
				};
				notify(ctx, `◎ Goal restored: ${lastSet}`, "info");
			}
		} catch {
			activeGoal = null;
		}
		updateStatus(ctx);
	});

	pi.on("session_shutdown", async () => {
		evaluating = false;
	});

	pi.on("agent_start", async () => {
		toolsUsedThisRun = 0;
	});

	pi.on("tool_execution_end", async () => {
		toolsUsedThisRun += 1;
	});

	pi.on("agent_settled", async (_event, ctx) => {
		if (!activeGoal || evaluating) return;

		// Don't fight the user: aborted runs return control with the goal intact.
		try {
			const branch = ctx.sessionManager.getBranch() as any[];
			for (let i = branch.length - 1; i >= 0; i--) {
				const entry = branch[i];
				if (entry?.type === "message" && entry.message?.role === "assistant") {
					const stopReason = entry.message.stopReason;
					if (stopReason === "aborted") {
						activeGoal.consecutiveEmptyRuns = 0;
						notify(ctx, "◎ Goal paused after abort — send a message to resume (goal still set).", "warning");
						updateStatus(ctx);
						return;
					}
					if (stopReason === "error") {
						const errMsg = String(entry.message.errorMessage ?? "unknown error");
						const unrecoverable = /auth|unauthor|credential|credit|balance|payment|context.*overflow|compaction.*fail|model.*unavailable|model.*not.*found|not.*available/i.test(
							errMsg,
						);
						if (unrecoverable) {
							clearActive(ctx, "failed", `unrecoverable error: ${errMsg}. Run /goal again to continue.`);
						} else {
							notify(
								ctx,
								`◎ Goal waiting after transient error (${truncate(errMsg, 200)}) — goal still set, send a message to resume.`,
								"warning",
							);
						}
						return;
					}
					break;
				}
			}
		} catch {
			// If branch inspection fails, fall through to evaluation.
		}

		if (toolsUsedThisRun === 0) activeGoal.consecutiveEmptyRuns += 1;
		else activeGoal.consecutiveEmptyRuns = 0;

		if (activeGoal.consecutiveEmptyRuns >= NO_TOOL_STALL_LIMIT) {
			activeGoal.consecutiveEmptyRuns = 0;
			notify(
				ctx,
				"◎ Goal stalled: no tool use for several turns — returning control with the goal still set. Send a message to resume.",
				"warning",
			);
			updateStatus(ctx);
			return;
		}

		evaluating = true;
		try {
			const result = await evaluateGoal(ctx, activeGoal);
			activeGoal.turnsEvaluated += 1;
			activeGoal.lastReason = result.reason;

			if (result.verdict === "met") {
				clearActive(
					ctx,
					"achieved",
					`${result.reason} (${activeGoal.turnsEvaluated} turn(s), ${formatDuration(Date.now() - activeGoal.startTime)})`,
				);
			} else if (result.verdict === "impossible") {
				clearActive(ctx, "failed", result.reason);
			} else {
				notify(ctx, `◎ Goal: not yet met (T${activeGoal.turnsEvaluated}) — ${result.reason}`, "info");
				updateStatus(ctx);
				const followUp = [
					`◎ Goal still active: ${activeGoal.condition}`,
					`Evaluator: ${result.reason} (turn ${activeGoal.turnsEvaluated})`,
					"Keep working toward the goal. Provide verifiable evidence (command output, diffs, excerpts). Do not stop to ask — continue.",
				].join("\n");
				if (ctx.isIdle()) pi.sendUserMessage(followUp);
				else pi.sendUserMessage(followUp, { deliverAs: "followUp" });
			}
		} catch (error) {
			const message = error instanceof Error ? error.message : String(error);
			notify(ctx, `◎ Goal evaluation failed (${truncate(message, 200)}) — goal still set. Send a message to resume.`, "warning");
		} finally {
			evaluating = false;
		}
	});

	pi.registerCommand("goal", {
		description: "Set a completion condition Pi keeps working toward until met (usage: /goal <condition> | /goal | /goal clear)",
		handler: async (args, ctx) => {
			const raw = args.trim();
			if (!raw) {
				notify(ctx, statusText(activeGoal, lastCompleted), "info");
				return;
			}
			if (CLEAR_ALIASES.has(raw.toLowerCase())) {
				clearActive(ctx, "clear", "cleared by user");
				return;
			}
			if (raw.length > MAX_CONDITION_CHARS) {
				notify(ctx, `Goal condition is ${raw.length} chars (max ${MAX_CONDITION_CHARS}). Shorten it and try again.`, "error");
				return;
			}
			const replacing = activeGoal !== null;
			activeGoal = {
				condition: raw,
				startTime: Date.now(),
				turnsEvaluated: 0,
				lastReason: "Goal set, work starting",
				consecutiveEmptyRuns: 0,
			};
			try {
				pi.appendEntry("goal", { event: "set", condition: raw, startTime: activeGoal.startTime });
			} catch {
				// best-effort
			}
			updateStatus(ctx);
			notify(
				ctx,
				`🎯 Goal ${replacing ? "replaced" : "set"}: ${raw}\nPi will keep working until an evaluator confirms it. /goal shows status, /goal clear stops.`,
				"info",
			);
			if (ctx.isIdle()) {
				pi.sendUserMessage(
					`🎯 Goal: ${raw}\n\nWork toward this goal now. Provide verifiable evidence in your output (test/build logs, diffs, file excerpts). Keep going until the goal evaluator confirms completion.`,
				);
			} else {
				notify(ctx, "Agent is busy — the goal will be evaluated when the current run settles.", "info");
			}
		},
	});
}
