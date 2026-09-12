/**
 * /clear — wipe all conversation context and start fresh.
 *
 * pi ships `/new`, which also starts a new session; `/clear` is an explicit,
 * familiar alias for "drop everything and give me a clean context". It starts
 * a new session (parent-linked to the current one) so the old transcript is
 * preserved on disk and can still be resumed via `/resume`, but the active
 * context sent to the model is empty.
 *
 *   /clear     clear all context
 */

import type { ExtensionAPI } from "@earendil-works/pi-coding-agent";

export default function clearExtension(pi: ExtensionAPI) {
	pi.registerCommand("clear", {
		description: "Clear all context and start a fresh conversation",
		handler: async (_args, ctx) => {
			const parentSession = ctx.sessionManager.getSessionFile();
			const result = await ctx.newSession({
				parentSession,
				withSession: async (newCtx) => {
					newCtx.ui.notify("Context cleared — starting fresh", "info");
				},
			});
			if (result.cancelled) {
				ctx.ui.notify("Clear cancelled", "info");
			}
		},
	});
}
