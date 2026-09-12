/**
 * Monitor extension — Claude-Code-style FileChanged watches + background tasks.
 *
 * Tool `monitor` with actions:
 *   watch     {path, pattern?, debounceMs?, inject?} — watch a file/dir, optionally
 *             inject `FileChanged <file>` into the session (triggerTurn).
 *   unwatch   {watchId} — remove a watch.
 *   list      — watches + background tasks status.
 *   run_bg    {command, cwd?, label?} — spawn a shell command, return handle now.
 *             Output streams to a log file, so the task survives our exit and a
 *             later session reattaches by pid.
 *   bg_status {taskId?} — status of one/all background tasks.
 *   bg_logs   {taskId, tailLines?} — tail of a task's log file.
 *   bg_stop   {taskId} — SIGTERM, then SIGKILL after 3 s.
 *   bg_forget {taskId} — drop a finished task (deletes state + log).
 *
 * Live watches/tasks also show below the editor (widget key "monitor").
 */

import { spawn, type ChildProcess } from "node:child_process";
import * as fs from "node:fs";
import * as path from "node:path";
import { DynamicBorder, getAgentDir, type ExtensionAPI } from "@earendil-works/pi-coding-agent";
import { StringEnum } from "@earendil-works/pi-ai";
import { Container, Key, matchesKey, MouseRegion, ScrollView, type SelectItem, SelectList, Text } from "@earendil-works/pi-tui";
import { Type } from "typebox";

const MAX_WIDGET_ROWS = 6;

interface WatchEntry {
	id: string;
	path: string;
	pattern: string;
	debounceMs: number;
	inject: boolean;
	recursive: boolean;
	events: number;
	lastEvent?: string;
	watcher?: fs.FSWatcher;
	timers: Map<string, ReturnType<typeof setTimeout>>;
}

interface BgTask {
	id: string;
	label: string;
	command: string;
	cwd: string;
	status: "running" | "done" | "error" | "stopped";
	exitCode?: number;
	startedAt: number;
	endedAt?: number;
	logPath: string | null;
	pid?: number;
	proc?: ChildProcess;
	stopRequested: boolean;
	// Pinned at spawn/reattach so a finish after a session switch still
	// persists into the owning session's dir, not the newly active one.
	sessionKey: string;
}

const watches = new Map<string, WatchEntry>();
const bgTasks = new Map<string, BgTask>();
let watchCounter = 0;
let bgCounter = 0;
let api: ExtensionAPI | null = null;
let widgetSink: { setWidget: (...args: any[]) => void; setStatus: (...args: any[]) => void } | undefined;
let monitorUI: any = null;
let liveOpen: string | null = null;
// Per-session isolation: each pi session gets its own monitor state dir.
// Legacy global dir (~/.pi/agent/monitor/tasks, watches.json) is intentionally
// ignored so sessions never see each other's watches/tasks.
let currentSessionKey: string | undefined = undefined;

function getCtxSessionId(ctx: unknown): string | null {
	try {
		const c = ctx as { sessionManager?: { getSessionId?: () => string } };
		const id = c?.sessionManager?.getSessionId?.();
		return typeof id === "string" && id.length > 0 ? id : null;
	} catch {
		return null;
	}
}

function stateRootFor(key: string | undefined): string | null {
	try {
		const base = path.join(getAgentDir(), "monitor", "sessions");
		return path.join(base, key ?? "_unscoped");
	} catch {
		return null;
	}
}

function stateRoot(): string | null {
	return stateRootFor(currentSessionKey);
}

function tasksDirFor(key: string | undefined): string | null {
	const r = stateRootFor(key);
	return r ? path.join(r, "tasks") : null;
}

function tasksDir(): string | null {
	const r = stateRoot();
	return r ? path.join(r, "tasks") : null;
}

function attachSink(ui: unknown, hasUI: boolean): void {
	if (!hasUI) return;
	const sink = ui as { setWidget: (...args: any[]) => void; setStatus: (...args: any[]) => void } | undefined;
	if (sink && typeof sink.setWidget === "function") {
		widgetSink = sink;
		monitorUI = ui;
	}
}

function notifyDone(title: string, body: string): void {
	try {
		const safe = body.replace(/[\x00-\x1f\x7f]/g, " ").slice(0, 120);
		process.stdout.write(`\x1b]777;notify;${title};${safe}\x07`);
	} catch {
		// Best effort only.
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

function logBytes(t: BgTask): number {
	if (!t.logPath) return 0;
	try {
		return fs.statSync(t.logPath).size;
	} catch {
		return 0;
	}
}

function refreshWidget(): void {
	if (!widgetSink) return;
	try {
		// Task rows are clickable in fullscreen mode: click opens live output.
		const rows: { kind: "watch" | "task"; id: string; line: string }[] = [];
		for (const w of watches.values()) {
			rows.push({ kind: "watch", id: w.id, 
				line: `\u{1F441} ${w.path}${w.pattern ? ` (${w.pattern})` : ""} \u00b7 ${w.events} events` });
		}
		for (const t of bgTasks.values()) {
			if (t.status !== "running") continue;
			const elapsed = `${Math.round((Date.now() - t.startedAt) / 1000)}s`;
			rows.push({ kind: "task", id: t.id, line: `\u25b6 ${t.label} \u00b7 ${elapsed}` });
		}
		if (rows.length === 0) {
			widgetSink.setWidget("monitor", undefined);
			widgetSink.setStatus("monitor", undefined);
			return;
		}
		const shown = rows.slice(-MAX_WIDGET_ROWS);
		widgetSink.setWidget("monitor", (_tui: unknown, theme: any) => buildMonitorWidget(shown, theme), { placement: "belowEditor" });
		const running = [...bgTasks.values()].filter((t) => t.status === "running").length;
		widgetSink.setStatus(
			"monitor",
			running > 0 || watches.size > 0
				? `\u{1F441} ${watches.size} watch${watches.size === 1 ? "" : "es"} \u00b7 \u25b6 ${running} bg`
				: undefined,
		);
	} catch {
		// The widget must never break the tool.
	}
}

function buildMonitorWidget(rows: { kind: "watch" | "task"; id: string; line: string }[], theme: any): any {
	const container = new Container();
	for (const r of rows) {
		const text = new Text(r.line, 0, 0);
		if (r.kind !== "task") {
			container.addChild(text);
			continue;
		}
		const id = r.id;
		container.addChild(
			new MouseRegion(text, (event: any) => {
				if (event.type !== "click" || event.button !== "left") return undefined;
				void openTaskLogs(id);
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

function writeTaskState(t: BgTask): void {
	const dir = tasksDirFor(t.sessionKey);
	if (!dir) return;
	try {
		fs.mkdirSync(dir, { recursive: true });
		fs.writeFileSync(
			path.join(dir, `${t.id}.json`),
			JSON.stringify({
				version: 1,
				id: t.id,
				label: t.label,
				command: t.command,
				cwd: t.cwd,
				status: t.status,
				exitCode: t.exitCode ?? null,
				startedAt: t.startedAt,
				endedAt: t.endedAt ?? null,
				pid: t.pid ?? null,
			}),
			"utf8",
		);
	} catch {
		// Persistence is best-effort.
	}
}

function persistWatches(): void {
	const root = stateRoot();
	if (!root) return;
	try {
		fs.mkdirSync(root, { recursive: true });
		fs.writeFileSync(
			path.join(root, "watches.json"),
			JSON.stringify(
				[...watches.values()].map((w) => ({
					id: w.id,
					path: w.path,
					pattern: w.pattern,
					debounceMs: w.debounceMs,
					inject: w.inject,
				})),
			),
			"utf8",
		);
	} catch {
		// Best effort.
	}
}

function startWatch(entry: WatchEntry): string | null {
	let stat: fs.Stats;
	try {
		stat = fs.statSync(entry.path);
	} catch {
		return `Path does not exist: ${entry.path}`;
	}
	const opts: { recursive?: boolean } = {};
	if (stat.isDirectory()) {
		try {
			fs.watch(entry.path, { recursive: true }).close();
			opts.recursive = true;
			entry.recursive = true;
		} catch {
			entry.recursive = false;
		}
	}
	try {
		entry.watcher = fs.watch(entry.path, opts, (_event, filename) => {
			const name = (filename ?? "").toString();
			if (!stat.isDirectory()) {
				fireWatch(entry, entry.path);
				return;
			}
			if (entry.pattern && !name.includes(entry.pattern)) return;
			const key = name || "(unknown)";
			const prev = entry.timers.get(key);
			if (prev) clearTimeout(prev);
			entry.timers.set(
				key,
				setTimeout(() => {
					entry.timers.delete(key);
					fireWatch(entry, path.join(entry.path, name));
				}, entry.debounceMs),
			);
		});
		try {
			entry.watcher.unref();
		} catch {
			// Older runtimes may lack unref; the watcher then holds the loop.
		}
		entry.watcher.on("error", () => {
			entry.watcher?.close();
			entry.watcher = undefined;
			refreshWidget();
		});
	} catch (e) {
		return `Cannot watch ${entry.path}: ${e instanceof Error ? e.message : String(e)}`;
	}
	return null;
}

function fireWatch(entry: WatchEntry, file: string): void {
	entry.events++;
	entry.lastEvent = new Date().toISOString();
	refreshWidget();
	if (!entry.inject || !api) return;
	try {
		api.sendMessage(
			{ customType: "monitor-file", content: `FileChanged ${file}`, display: true },
			{ triggerTurn: true },
		);
	} catch {
		// Never break the watcher on a failed injection.
	}
}

function finalizeTask(t: BgTask, status: BgTask["status"], exitCode?: number): void {
	t.endedAt = Date.now();
	t.status = status;
	if (exitCode !== undefined) t.exitCode = exitCode;
	writeTaskState(t);
	notifyDone("pi monitor", `${t.label}: ${t.status}`);
	refreshWidget();
}

const livenessTimers = new Map<string, ReturnType<typeof setInterval>>();

function startLiveness(t: BgTask, pid: number): void {
	stopLiveness(t.id);
	const timer = setInterval(() => {
		if (pidAlive(pid)) return;
		stopLiveness(t.id);
		if (t.status === "running") finalizeTask(t, "done");
	}, 2000);
	try {
		timer.unref();
	} catch {
		/* ignore */
	}
	livenessTimers.set(t.id, timer);
}

function stopLiveness(id: string): void {
	const timer = livenessTimers.get(id);
	if (!timer) return;
	livenessTimers.delete(id);
	try {
		clearInterval(timer);
	} catch {
		/* gone */
	}
}

function clearSessionState(): void {
	for (const w of watches.values()) {
		for (const t of w.timers.values()) {
			try {
				clearTimeout(t);
			} catch {
			/* gone */
		}
		}
		try {
			w.watcher?.close();
		} catch {
			/* gone */
		}
	}
	watches.clear();
	for (const id of [...livenessTimers.keys()]) stopLiveness(id);
	// Do not kill procs: they keep running detached. Their state files stay in
	// the old session dir and reattach when that session becomes active again.
	bgTasks.clear();
}

function switchMonitorSession(sessionId: string | null): void {
	const next = sessionId ?? "_unscoped";
	if (currentSessionKey === next) return;
	if (currentSessionKey !== undefined) clearSessionState();
	currentSessionKey = next;
	reconcile();
	refreshWidget();
}

function startBg(command: string, cwd: string, label: string): BgTask {
	const id = `bg-${process.pid}-${++bgCounter}`;
	const sessionKey = currentSessionKey ?? "_unscoped";
	const dir = tasksDirFor(sessionKey);
	const logPath = dir ? path.join(dir, `${id}.log`) : null;
	const task: BgTask = {
		id,
		label: label || (command.length > 40 ? `${command.slice(0, 40)}\u2026` : command),
		command,
		cwd,
		status: "running",
		startedAt: Date.now(),
		logPath,
		stopRequested: false,
		sessionKey,
	};
	let outFd: number | null = null;
	try {
		if (dir && logPath) {
			fs.mkdirSync(dir, { recursive: true });
			outFd = fs.openSync(logPath, "a");
		}
	} catch {
		outFd = null;
	}
	const spawnOpts: any =
		outFd !== null
			? { cwd, shell: true, stdio: ["ignore", outFd, outFd], detached: true }
			: { cwd, shell: true, stdio: ["ignore", "pipe", "pipe"] };
	const proc = spawn(command, spawnOpts);
	if (outFd !== null) {
		for (const fd of [outFd]) {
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
		proc.stdout?.on("data", () => {
			// Pipe fallback (no state dir): output is not captured.
		});
	}
	task.proc = proc;
	task.pid = proc.pid;
	bgTasks.set(id, task);
	writeTaskState(task);
	proc.on("close", (code) => {
		task.exitCode = code ?? 1;
		finalizeTask(task, task.stopRequested ? "stopped" : code === 0 ? "done" : "error", task.exitCode);
	});
	proc.on("error", () => {
		finalizeTask(task, "error");
	});
	refreshWidget();
	return task;
}

function reconcile(): void {
	// Re-establish persisted watches.
	const root = stateRoot();
	if (root) {
		try {
			const specs = JSON.parse(fs.readFileSync(path.join(root, "watches.json"), "utf8"));
			if (Array.isArray(specs)) {
				for (const s of specs) {
					if (!s || typeof s.path !== "string" || watches.has(s.id)) continue;
					const entry: WatchEntry = {
						id: typeof s.id === "string" ? s.id : `watch-${++watchCounter}`,
						path: s.path,
						pattern: typeof s.pattern === "string" ? s.pattern : "",
						debounceMs: typeof s.debounceMs === "number" ? s.debounceMs : 300,
						inject: s.inject !== false,
						recursive: false,
						events: 0,
						timers: new Map(),
					};
					if (!startWatch(entry)) watches.set(entry.id, entry);
				}
				const nums = [...watches.keys()].map((k) => Number(/^watch-(\d+)$/.exec(k)?.[1] ?? 0));
				watchCounter = Math.max(watchCounter, ...nums, 0);
			}
		} catch {
			// No persisted watches.
		}
	}
	// Reattach to persisted background tasks.
	const dir = tasksDir();
	if (dir) {
		let names: string[] = [];
		try {
			names = fs.readdirSync(dir).filter((n) => n.endsWith(".json"));
		} catch {
			names = [];
		}
		for (const name of names) {
			const id = name.slice(0, -".json".length);
			if (bgTasks.has(id)) continue;
			let st: any = null;
			try {
				st = JSON.parse(fs.readFileSync(path.join(dir, name), "utf8"));
			} catch {
				continue;
			}
			if (!st || st.id !== id) continue;
			const task: BgTask = {
				id,
				label: st.label ?? st.command ?? id,
				command: st.command ?? "",
				cwd: st.cwd ?? "",
				status: "running",
				exitCode: st.exitCode ?? undefined,
				startedAt: st.startedAt ?? Date.now(),
				endedAt: st.endedAt ?? undefined,
				logPath: path.join(dir, `${id}.log`),
				pid: st.pid ?? undefined,
				stopRequested: false,
				sessionKey: currentSessionKey ?? "_unscoped",
			};
			bgTasks.set(id, task);
			if (st.status === "running" && task.pid !== undefined && pidAlive(task.pid)) {
				startLiveness(task, task.pid);
			} else if (st.status === "running") {
				finalizeTask(task, "done");
			}
		}
		const nums = [...bgTasks.keys()].map((k) => Number(/^bg-\d+-(\d+)$/.exec(k)?.[1] ?? /^bg-(\d+)$/.exec(k)?.[1] ?? 0));
		bgCounter = Math.max(bgCounter, ...nums, 0);
	}
	refreshWidget();
}

function stopTask(t: BgTask): string {
	if (t.status !== "running") return `${t.id} already ${t.status}.`;
	t.stopRequested = true;
	try {
		if (t.proc) t.proc.kill("SIGTERM");
		else if (t.pid !== undefined) process.kill(t.pid, "SIGTERM");
		const proc = t.proc;
		const pid = t.pid;
		const timer = setTimeout(() => {
			try {
				const cur = bgTasks.get(t.id);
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
		// Already gone; finalizers handle it.
	}
	refreshWidget();
	return `Stopping ${t.id}.`;
}

function forgetTask(t: BgTask): string | null {
	// Returns null while still running.
	if (t.status === "running") return null;
	bgTasks.delete(t.id);
	stopLiveness(t.id);
	const dir = tasksDirFor(t.sessionKey);
	try {
		if (dir) {
			fs.rmSync(path.join(dir, `${t.id}.json`), { force: true });
			if (t.logPath) fs.rmSync(t.logPath, { force: true });
		}
	} catch {
		// Best effort.
	}
	refreshWidget();
	return `Forgot ${t.id}.`;
}

function taskSummary(t: BgTask): object {
	return {
		id: t.id,
		label: t.label,
		command: t.command,
		status: t.status,
		exitCode: t.exitCode,
		elapsedMs: (t.endedAt ?? Date.now()) - t.startedAt,
		outputBytes: logBytes(t),
	};
}

function tailLog(t: BgTask, n: number): string {
	if (!t.logPath) return "(output not captured: no state dir)";
	let content = "";
	try {
		content = fs.readFileSync(t.logPath, "utf8");
	} catch {
		return "(no output yet)";
	}
	const lines = content.replace(/\s+$/, "").split("\n");
	return lines.slice(-n).join("\n") || "(no output yet)";
}

const MonitorAction = StringEnum(
	["watch", "unwatch", "list", "run_bg", "bg_status", "bg_logs", "bg_stop", "bg_forget"] as const,
	{ description: "Monitor action to perform." },
);

const MonitorParams = Type.Object({
	action: MonitorAction,
	path: Type.Optional(Type.String({ description: "File or directory to watch (watch)." })),
	pattern: Type.Optional(Type.String({ description: "Substring filter on changed filenames for directory watches." })),
	debounceMs: Type.Optional(Type.Number({ description: "Debounce per file in ms. Default 300." })),
	inject: Type.Optional(Type.Boolean({ description: "Inject FileChanged into the session. Default true." })),
	watchId: Type.Optional(Type.String({ description: "Watch id (unwatch)." })),
	command: Type.Optional(Type.String({ description: "Shell command to run in background (run_bg)." })),
	cwd: Type.Optional(Type.String({ description: "Working directory for run_bg." })),
	label: Type.Optional(Type.String({ description: "Short label for the background task." })),
	taskId: Type.Optional(Type.String({ description: "Background task id (bg_status, bg_logs, bg_stop, bg_forget)." })),
	tailLines: Type.Optional(Type.Number({ description: "Output lines for bg_logs. Default 50." })),
});

// ---- Live output viewer: click a task row (or /monitor) to tail its log ----
function readLogTail(t: BgTask, maxLines: number, maxBytes = 512 * 1024): { text: string; truncated: boolean } {
	if (!t.logPath) return { text: "(output not captured: no state dir)", truncated: false };
	let fd = -1;
	try {
		fd = fs.openSync(t.logPath, "r");
		const size = fs.fstatSync(fd).size;
		let start = 0;
		let truncated = false;
		if (size > maxBytes) {
			start = size - maxBytes;
			truncated = true;
		}
		const buf = Buffer.alloc(Math.max(0, size - start));
		if (buf.length > 0) fs.readSync(fd, buf, 0, buf.length, start);
		let text = buf.toString("utf8");
		if (truncated) text = text.slice(text.indexOf("\n") + 1);
		const lines = text.replace(/\s+$/, "").split("\n");
		const shown = lines.slice(-maxLines);
		return { text: shown.join("\n") || "(no output yet)", truncated };
	} catch {
		return { text: "(no output yet)", truncated: false };
	} finally {
		if (fd >= 0) {
			try {
				fs.closeSync(fd);
			} catch {
				// ignore
			}
		}
	}
}

async function pickMonitorDialog(ctx: any, title: string, items: SelectItem[]): Promise<SelectItem | null> {
	return ctx.ui.custom<SelectItem | null>((tui: any, theme: any, _kb: any, done: (v: SelectItem | null) => void) => {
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
			render: (w: number) => container.render(w),
			invalidate: () => container.invalidate(),
			handleInput: (data: string) => {
				list.handleInput(data);
				tui.requestRender();
			},
		};
	});
}

async function openTaskLogs(taskId: string, ui?: any): Promise<void> {
	const u = ui ?? monitorUI;
	if (!u || typeof u.custom !== "function") return;
	if (liveOpen) return;
	const first = bgTasks.get(taskId);
	if (!first) {
		try {
			u.notify("Unknown task.", "warning");
		} catch {
			// ignore
		}
		return;
	}
	liveOpen = taskId;
	try {
		await u.custom<void>((tui: any, theme: any, _kb: any, done: (v: void) => void) => {
			const container = new Container();
			const titleText = new Text("", 1, 0);
			const helpText = new Text("", 1, 0);
			let scroll = new ScrollView(new Text("", 0, 0), { scrollbar: "auto" });
			let following = true;
			let closed = false;
			let lastSize = -1;
			let lastStatus = "";

			const paintHelp = () => {
				try {
					helpText.setText(
						theme.fg("dim", following ? "following live output · f pauses · PgUp/PgDn scrolls · esc closes" : "paused · f resumes · end jumps live · esc closes"),
					);
				} catch {
					// ignore
				}
			};

			const renderBody = (force: boolean) => {
				const cur = bgTasks.get(taskId);
				const size = cur && cur.logPath ? logBytes(cur) : -1;
				const st = cur ? `${cur.status}:${cur.exitCode ?? ""}` : "gone";
				if (!force && size === lastSize && st === lastStatus) return;
				lastSize = size;
				lastStatus = st;
				const savedTop = scroll.scrollTop;
				const status = cur ? `[${cur.status}]${cur.exitCode !== undefined ? ` exit ${cur.exitCode}` : ""}` : "[gone]";
				try {
					titleText.setText(
						`${theme.fg("accent", theme.bold(`📄 ${first.label}`))} ${theme.fg("dim", `${first.id} · ${status}`)}`,
					);
				} catch {
					// ignore
				}
				const body = cur ? readLogTail(cur, 300) : { text: "(task forgotten)", truncated: false };
				const content = new Text(
					(body.truncated ? theme.fg("dim", "… truncated, showing recent output\n") : "") + theme.fg("toolOutput", body.text),
					0,
					0,
				);
				const fresh = new ScrollView(content, { scrollbar: "auto" });
				scroll = fresh;
				try {
					container.clear();
				} catch {
					// ignore
				}
				container.addChild(new DynamicBorder((s: string) => theme.fg("accent", s)));
				container.addChild(titleText);
				container.addChild(fresh);
				container.addChild(helpText);
				container.addChild(new DynamicBorder((s: string) => theme.fg("accent", s)));
				paintHelp();
				container.invalidate();
				try {
					if (following) fresh.scrollToEnd();
					else fresh.scrollTo(savedTop);
				} catch {
					// ignore
				}
				try {
					tui.requestRender();
				} catch {
					// ignore
				}
			};

			renderBody(true);
			const timer = setInterval(() => {
				if (!closed) renderBody(false);
			}, 500);
			try {
				(timer as any).unref?.();
			} catch {
				// ignore
			}
			const finish = () => {
				if (closed) return;
				closed = true;
				try {
					clearInterval(timer);
				} catch {
					// ignore
				}
				done();
			};
			return {
				render: (w: number) => container.render(w),
				invalidate: () => container.invalidate(),
				handleInput: (data: string) => {
					if (matchesKey(data, Key.pageUp)) {
						following = false;
						scroll.scrollBy(-Math.max(1, scroll.viewportHeight - 1));
						paintHelp();
					} else if (matchesKey(data, Key.pageDown)) {
						following = false;
						scroll.scrollBy(Math.max(1, scroll.viewportHeight - 1));
						paintHelp();
					} else if (matchesKey(data, Key.home)) {
						following = false;
						scroll.scrollToStart();
						paintHelp();
					} else if (matchesKey(data, Key.end)) {
						following = true;
						scroll.scrollToEnd();
						paintHelp();
					} else if (matchesKey(data, Key.escape)) {
						finish();
						return;
					} else if (data === "f") {
						following = !following;
						renderBody(true);
						return;
					} else return;
					try {
						tui.requestRender();
					} catch {
						// ignore
					}
				},
				handleMouse: (e: any) => {
					try {
						return (container as any).handleMouse?.(e);
					} catch {
						return undefined;
					}
				},
			};
		});
	} finally {
		liveOpen = null;
	}
}

export default function (pi: ExtensionAPI) {
	api = pi;

	pi.on("session_start", async (_event, ctx) => {
		attachSink(ctx.ui, ctx.hasUI);
		switchMonitorSession(getCtxSessionId(ctx));
		refreshWidget();
	});

	pi.registerTool({
		name: "monitor",
		label: "Monitor",
		description: [
			"File watches and background shell tasks, Claude-Code style.",
			"watch injects FileChanged into the session; run_bg returns a handle immediately, poll with bg_status/bg_logs.",
			"Scoped per pi session: tasks reattach by pid and watches are re-established on resume, but sessions never see each other's watches/tasks.",
			"Click a task below the editor (fullscreen) for live output; /monitor browses tasks and watches.",
		].join(" "),
		parameters: MonitorParams,

		async execute(_toolCallId, params, _signal, _onUpdate, ctx) {
			attachSink(ctx.ui, ctx.hasUI);
			switchMonitorSession(getCtxSessionId(ctx));
			const details = () => ({
				watches: [...watches.values()].map((w) => ({
					id: w.id,
					path: w.path,
					pattern: w.pattern,
					events: w.events,
					lastEvent: w.lastEvent,
					recursive: w.recursive,
					alive: !!w.watcher,
				})),
				tasks: [...bgTasks.values()].map(taskSummary),
			});

			switch (params.action) {
				case "watch": {
					if (!params.path) return { content: [{ type: "text", text: "watch needs path." }], details: details(), isError: true };
					const id = `watch-${++watchCounter}`;
					const entry: WatchEntry = {
						id,
						path: params.path,
						pattern: params.pattern ?? "",
						debounceMs: params.debounceMs ?? 300,
						inject: params.inject ?? true,
						recursive: false,
						events: 0,
						timers: new Map(),
					};
					const err = startWatch(entry);
					if (err) return { content: [{ type: "text", text: err }], details: details(), isError: true };
					watches.set(id, entry);
					persistWatches();
					refreshWidget();
					return {
						content: [{ type: "text", text: `Watching ${entry.path} as ${id}${entry.recursive ? " (recursive)" : ""}.` }],
						details: details(),
					};
				}
				case "unwatch": {
					if (!params.watchId) return { content: [{ type: "text", text: "unwatch needs watchId." }], details: details(), isError: true };
					const entry = watches.get(params.watchId);
					if (!entry) return { content: [{ type: "text", text: `Unknown watch: ${params.watchId}.` }], details: details(), isError: true };
					for (const t of entry.timers.values()) clearTimeout(t);
					entry.watcher?.close();
					watches.delete(params.watchId);
					persistWatches();
					refreshWidget();
					return { content: [{ type: "text", text: `Stopped ${params.watchId}.` }], details: details() };
				}
				case "list": {
					const wl = [...watches.values()].map((w) => `${w.id}: ${w.path} (${w.events} events)`);
					const tl = [...bgTasks.values()].map((t) => `${t.id} [${t.status}]: ${t.label}`);
					const text = [`Watches (${watches.size}):`, ...wl, `Background (${bgTasks.size}):`, ...tl].join("\n");
					return { content: [{ type: "text", text }], details: details() };
				}
				case "run_bg": {
					if (!params.command) return { content: [{ type: "text", text: "run_bg needs command." }], details: details(), isError: true };
					const task = startBg(params.command, params.cwd ?? ctx.cwd, params.label ?? "");
					return {
						content: [{ type: "text", text: `Started ${task.id}: ${task.label}. Poll with bg_status/bg_logs.` }],
						details: details(),
					};
				}
				case "bg_status": {
					if (params.taskId) {
						const t = bgTasks.get(params.taskId);
						if (!t) return { content: [{ type: "text", text: `Unknown task: ${params.taskId}.` }], details: details(), isError: true };
						return { content: [{ type: "text", text: `${t.id} [${t.status}]: ${t.label}` }], details: details() };
					}
					const lines = [...bgTasks.values()].map((t) => `${t.id} [${t.status}]: ${t.label}`);
					return { content: [{ type: "text", text: lines.join("\n") || "No background tasks." }], details: details() };
				}
				case "bg_logs": {
					if (!params.taskId) return { content: [{ type: "text", text: "bg_logs needs taskId." }], details: details(), isError: true };
					const t = bgTasks.get(params.taskId);
					if (!t) return { content: [{ type: "text", text: `Unknown task: ${params.taskId}.` }], details: details(), isError: true };
					return {
						content: [{ type: "text", text: `${t.id} [${t.status}]:\n${tailLog(t, params.tailLines ?? 50)}` }],
						details: details(),
					};
				}
				case "bg_stop": {
					if (!params.taskId) return { content: [{ type: "text", text: "bg_stop needs taskId." }], details: details(), isError: true };
					const t = bgTasks.get(params.taskId);
					if (!t) return { content: [{ type: "text", text: `Unknown task: ${params.taskId}.` }], details: details(), isError: true };
					if (t.status !== "running") return { content: [{ type: "text", text: `${t.id} already ${t.status}.` }], details: details() };
					return { content: [{ type: "text", text: stopTask(t) }], details: details() };
				}
				case "bg_forget": {
					if (!params.taskId) return { content: [{ type: "text", text: "bg_forget needs taskId." }], details: details(), isError: true };
					const t = bgTasks.get(params.taskId);
					if (!t) return { content: [{ type: "text", text: `Unknown task: ${params.taskId}.` }], details: details(), isError: true };
					const forgetMsg = forgetTask(t);
					if (forgetMsg === null) return { content: [{ type: "text", text: `${t.id} still running — stop it first.` }], details: details(), isError: true };
					return { content: [{ type: "text", text: forgetMsg }], details: details() };
				}
				default: {
					return { content: [{ type: "text", text: `Unknown action: ${String(params.action)}.` }], details: details(), isError: true };
				}
			}
		},

		renderCall(args, theme, _context) {
			let text = theme.fg("toolTitle", theme.bold("monitor ")) + theme.fg("accent", String(args.action));
			const extra = args.action === "watch" ? String(args.path ?? "") : args.action === "run_bg" ? String(args.command ?? "") : String(args.taskId ?? args.watchId ?? "");
			if (extra) text += theme.fg("dim", ` ${extra.length > 60 ? `${extra.slice(0, 60)}\u2026` : extra}`);
			return new Text(text, 0, 0);
		},

		renderResult(result, { expanded }, theme, _context) {
			const details = result.details as { watches: any[]; tasks: any[] } | undefined;
			const first = result.content[0];
			const head = first?.type === "text" ? first.text : "(no output)";
			if (!details) return new Text(head, 0, 0);
			const icon = (s: string) => (s === "running" ? "\u25b6" : s === "done" ? "\u2713" : s === "stopped" ? "\u25A0" : "\u2717");
			let text = head;
			for (const w of details.watches) text += `\n${theme.fg("muted", `\u{1F441} ${w.id}: ${w.path} (${w.events})`)}`;
			const tasks = expanded ? details.tasks : details.tasks.slice(-6);
			for (const t of tasks) text += `\n${icon(t.status)} ${theme.fg("accent", t.id)} ${theme.fg("dim", `[${t.status}] ${t.label}`)}`;
			return new Text(text, 0, 0);
		},
	});

	pi.registerCommand("monitor", {
		description: "Background tasks & watches: live logs, stop, forget.",
		handler: async (_args, ctx) => {
			attachSink(ctx.ui, ctx.hasUI);
			switchMonitorSession(getCtxSessionId(ctx));
			while (true) {
				const tasks = [...bgTasks.values()];
				if (tasks.length === 0 && watches.size === 0) {
					ctx.ui.notify("No watches or background tasks in this session.", "info");
					return;
				}
				const picked = await pickMonitorDialog(
					ctx,
					`Monitor — ${tasks.length} task${tasks.length === 1 ? "" : "s"}, ${watches.size} watch${watches.size === 1 ? "" : "es"}`,
					[
						...tasks.map((t) => ({
							value: `task:${t.id}`,
							label: `${t.status === "running" ? "▶" : t.status === "done" ? "✓" : t.status === "stopped" ? "■" : "✗"} ${t.label}`,
							description: `${t.id} · ${t.status}${t.status === "running" ? ` · ${Math.round((Date.now() - t.startedAt) / 1000)}s` : ""}`,
						})),
						...[...watches.values()].map((w) => ({
							value: `watch:${w.id}`,
							label: `👁 ${w.path}${w.pattern ? ` (${w.pattern})` : ""}`,
							description: `${w.id} · ${w.events} events`,
						})),
					],
				);
				if (!picked) return;
				if (picked.value.startsWith("task:")) {
					const t = bgTasks.get(picked.value.slice("task:".length));
					if (!t) continue;
					const actions: SelectItem[] = [
						{ value: "logs", label: "Watch live output", description: "tail -f style" },
					];
					if (t.status === "running") actions.push({ value: "stop", label: "Stop task", description: t.id });
					else actions.push({ value: "forget", label: "Forget task", description: "deletes state + log" });
					actions.push({ value: "back", label: "Back" });
					const action = await pickMonitorDialog(ctx, `${t.label} [${t.status}]`, actions);
					if (!action || action.value === "back") continue;
					if (action.value === "logs") {
						await openTaskLogs(t.id, ctx.ui);
						continue;
					}
					if (action.value === "stop") {
						ctx.ui.notify(stopTask(t), "info");
						continue;
					}
					if (action.value === "forget") {
						const ok = await ctx.ui.confirm("Forget task?", `${t.label}\nThis deletes its state and log.`);
						if (!ok) continue;
						const msg = forgetTask(t);
						ctx.ui.notify(msg ?? `${t.id} still running.`, msg ? "info" : "warning");
						continue;
					}
				} else {
					const w = watches.get(picked.value.slice("watch:".length));
					if (!w) continue;
					const ok = await ctx.ui.confirm("Remove watch?", `${w.path} (${w.id})`);
					if (!ok) continue;
					for (const timer of w.timers.values()) clearTimeout(timer);
					w.watcher?.close();
					watches.delete(w.id);
					persistWatches();
					refreshWidget();
					ctx.ui.notify(`Stopped ${w.id}.`, "info");
				}
			}
		},
	});
}
