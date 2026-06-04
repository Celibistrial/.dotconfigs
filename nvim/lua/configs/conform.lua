require("conform").setup({
	formatters_by_ft = {
		lua = { "stylua" },
		python = { "isort", "black" },
		rust = { "rustfmt", lsp_format = "fallback" },
		javascript = { "prettierd", "prettier", stop_after_first = true },
		nix = { "alejandra" },
		c = { "clang-format", lsp_format = "fallback" },
		cpp = { "clang-format", lsp_format = "fallback" },
	},
})

vim.keymap.set("n", "cf", function()
	require("conform").format({ lsp_fallback = true, async = true, timeout_ms = 1000 })
end, { desc = "Format with Conform" })
