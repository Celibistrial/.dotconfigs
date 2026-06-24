#!/usr/bin/env node
// PostToolUse hook: when an Edit/Write touches the nvim config, remind Claude to
// keep the self-maintaining `nvim-config` skill in sync.
// Wired in ~/.claude/settings.json under hooks.PostToolUse (matcher Edit|Write|MultiEdit).
const fs = require("fs");

let raw = "";
try { raw = fs.readFileSync(0, "utf8"); } catch (_) { process.exit(0); }

let data = {};
try { data = JSON.parse(raw); } catch (_) { process.exit(0); }

const ti = data.tool_input || {};
const fp = ti.file_path || ti.path || "";
const NVIM_DIRS = ["/.dotconfigs/nvim/", "/.config/nvim/"];

if (!fp || !NVIM_DIRS.some((p) => fp.includes(p))) process.exit(0);

// Don't nag on the skill file itself or pure lockfile churn.
if (fp.includes("nvim-config/SKILL.md")) process.exit(0);

const msg =
  `[nvim-config skill] You just edited ${fp} in the Neovim config. ` +
  `If this changed plugins, keybinds, LSP/formatter setup, or structure, update the ` +
  `self-maintaining skill at ~/.claude/skills/nvim-config/SKILL.md to match. ` +
  `Skip if purely cosmetic (formatting, comments, lazy-lock.json).`;

process.stdout.write(JSON.stringify({
  hookSpecificOutput: {
    hookEventName: "PostToolUse",
    additionalContext: msg,
  },
}));
