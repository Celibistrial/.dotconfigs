require("blink.cmp").setup({
	keymap = {
		preset = "enter", -- Enter accepts; Tab/S-Tab = snippet jump then literal tab
	},

	snippets = { preset = "luasnip" }, -- robust expander; native vim.snippet crashed on TextChanged

	appearance = {
		nerd_font_variant = "mono",
	},

	completion = { documentation = { auto_show = false } },

	sources = {
		default = { "lsp", "path", "snippets", "buffer" },
		min_keyword_length = 2, -- only show completion after 2 typed chars, not 1
		providers = {},
	},

	fuzzy = { implementation = "prefer_rust_with_warning" },
})
