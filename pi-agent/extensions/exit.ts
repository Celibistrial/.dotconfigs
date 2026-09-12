/**
 * /exit — quit pi.
 *
 * Adds a `/exit` command (alias of the built-in `/quit`), and makes typing
 * the bare word `exit` into the prompt shut pi down instead of sending it to
 * the model. Matching is exact (trimmed, case-insensitive), so questions like
 * "how do I exit vim?" are unaffected.
 *
 *   /exit     quit
 *   exit      quit (typed on its own)
 */

import type { ExtensionAPI } from "@earendil-works/pi-coding-agent";

export default function exitExtension(pi: ExtensionAPI) {
	pi.registerCommand("exit", {
		description: "Exit pi",
		handler: async (_args, ctx) => {
			ctx.shutdown();
		},
	});

	pi.on("input", async (event, ctx) => {
		// Only act on real user input.
		if (event.source !== "interactive" && event.source !== "rpc") {
			return { action: "continue" };
		}
		if (event.text.trim().toLowerCase() === "exit") {
			ctx.shutdown();
			return { action: "handled" };
		}
		return { action: "continue" };
	});
}
