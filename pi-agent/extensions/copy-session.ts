/**
 * /copyall — copy the entire session transcript to the system clipboard.
 *
 * pi ships a built-in `/copy` that only copies the last agent message. This
 * adds `/copyall`, which serializes every message on the current branch
 * (compaction-aware) and puts the whole conversation on the clipboard as
 * plain text. Works in every mode, including when mouse selection is not
 * available.
 *
 *   /copyall          copy the whole conversation
 */

import { spawnSync } from "node:child_process";
import type { AgentMessage } from "@earendil-works/pi-agent-core";
import type { ExtensionAPI, SessionEntry } from "@earendil-works/pi-coding-agent";
import { convertToLlm, serializeConversation } from "@earendil-works/pi-coding-agent";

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

/** All messages on the branch, with any pre-compaction prefix replaced. */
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

function copyToClipboard(text: string): boolean {
	const platform = process.platform;
	const command = platform === "darwin" ? "pbcopy" : platform === "win32" ? "clip" : "xclip";
	const args = platform === "linux" ? ["-selection", "clipboard"] : [];
	try {
		return spawnSync(command, args, { input: text }).status === 0;
	} catch {
		return false;
	}
}

export default function copyAllExtension(pi: ExtensionAPI) {
	pi.registerCommand("copyall", {
		description: "Copy the entire session transcript to the clipboard",
		handler: async (_args, ctx) => {
			const messages = branchMessages(ctx.sessionManager.getBranch());
			if (messages.length === 0) {
				ctx.ui.notify("Nothing to copy yet.", "info");
				return;
			}

			const text = serializeConversation(convertToLlm(messages)).trim();
			if (!text) {
				ctx.ui.notify("Nothing to copy yet.", "info");
				return;
			}

			const ok = copyToClipboard(text);
			ctx.ui.notify(
				ok ? `Copied whole session (${text.length.toLocaleString()} chars)` : "Copy failed (no clipboard tool found)",
				ok ? "info" : "error",
			);
		},
	});
}
