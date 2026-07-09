local MODEL = "qwen3.5:4b"
local OLLAMA_URL = "http://192.168.29.170:11434" -- hp-pav (GTX 1050) over LAN / WireGuard

-- The Ollama daemon now lives on the hp-pav box, not this Mac — we can't start it
-- from here, so just warn early if it isn't reachable (wrong network / VPN down).
local function check_remote()
	local code = vim.trim(vim.fn.system({
		"curl", "-s", "-o", "/dev/null", "-w", "%{http_code}",
		"--max-time", "1", OLLAMA_URL .. "/api/version",
	}))
	if code ~= "200" then
		vim.notify(
			"CodeCompanion: hp-pav Ollama unreachable at " .. OLLAMA_URL .. " — on the LAN or WireGuard?",
			vim.log.levels.WARN
		)
	end
end

check_remote()

-- CodeCompanion's notify handler is hardcoded to WARN (ignores opts.log_level), so it
-- pops a benign warning for a shipped non-prompt file (builtins/upgrades/tools.md).
-- Drop just that one message; pass everything else through.
local orig_notify = vim.notify
vim.notify = function(msg, level, opts)
	if type(msg) == "string" and msg:find("Missing frontmatter, name or interaction", 1, true) then
		return
	end
	return orig_notify(msg, level, opts)
end

-- Qwen3.5 is a reasoning model and thinking is slow on this GPU, so default it OFF for
-- snappy replies. Toggle per session with <leader>at or `:CCThink [on|off]`. The chat
-- adapter reads `vim.g.cc_think` at request time, so the toggle applies immediately.
vim.g.cc_think = false
vim.api.nvim_create_user_command("CCThink", function(o)
	local a = (o.args or ""):lower()
	if a == "on" then
		vim.g.cc_think = true
	elseif a == "off" then
		vim.g.cc_think = false
	else
		vim.g.cc_think = not vim.g.cc_think
	end
	vim.notify(
		"CodeCompanion thinking: " .. (vim.g.cc_think and "ON (slower, deeper)" or "OFF (fast)"),
		vim.log.levels.INFO
	)
end, { nargs = "?", desc = "Toggle CodeCompanion thinking (on/off/toggle)" })

local adapters = require("codecompanion.adapters")

require("codecompanion").setup({
	adapters = {
		http = {
			ollama = function()
				return adapters.extend("ollama", {
					env = { url = OLLAMA_URL },
					schema = {
						model = { default = MODEL },
						num_ctx = { default = 8192 },
					},
					handlers = {
						-- honor the <leader>at / :CCThink thinking toggle per-request
						form_parameters = function(self, params, messages)
							params = require("codecompanion.adapters.http.openai").handlers.form_parameters(
								self,
								params,
								messages
							)
							params.think = vim.g.cc_think == true
							return params
						end,
					},
				})
			end,
			-- inline: force valid-JSON output so the strict inline parser never chokes
			ollama_inline = function()
				return adapters.extend("ollama", {
					env = { url = OLLAMA_URL },
					schema = {
						model = { default = MODEL },
						num_ctx = { default = 8192 },
					},
					handlers = {
						-- ollama posts to native /api/chat, which honors a top-level `format`.
						-- base ollama handler delegates to openai's, so call that then add format.
						form_parameters = function(self, params, messages)
							params = require("codecompanion.adapters.http.openai").handlers.form_parameters(
								self,
								params,
								messages
							)
							params.format = "json" -- ollama JSON mode → guaranteed parseable
							params.think = false -- inline edits never need the reasoning chain
							return params
						end,
					},
				})
			end,
		},
	},
	-- NOTE: use `interactions` (not the legacy `strategies` alias). Passing `strategies`
	-- triggers a back-compat shim that rebuilds `interactions` from defaults, clobbering
	-- any keymap overrides set here.
	interactions = {
		chat = { adapter = "ollama" },
		inline = { adapter = "ollama_inline" },
		shared = {
			keymaps = {
				accept_change = { modes = { n = "<leader>ay" } }, -- yes
				reject_change = { modes = { n = "<leader>an" } }, -- no
				always_accept = { modes = { n = "<leader>aA" } }, -- always (this buffer)
			},
		},
	},
	-- Auto-save every chat to disk so an accidental close never loses one.
	-- Browse/restore with <leader>ah (:CodeCompanionHistory); `sc` saves manually in-chat.
	extensions = {
		history = {
			enabled = true,
			opts = {
				auto_save = true,
				auto_generate_title = true,
				continue_last_chat = false,
				delete_on_clearing_chat = false,
				picker = "telescope",
			},
		},
	},
	-- Don't auto-load external "rules" files (CLAUDE.md, ~/.claude/CLAUDE.md, .cursorrules,
	-- .clinerules, AGENTS.md, …) into every chat — that was the stray "claude" context.
	rules = { opts = { chat = { enabled = false } } },
	opts = { log_level = "ERROR" },
})
