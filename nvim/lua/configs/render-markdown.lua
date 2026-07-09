require("render-markdown").setup({
	-- render markdown in normal/command mode, raw text while editing (insert)
	render_modes = { "n", "c", "t" },
	file_types = { "markdown", "codecompanion" },
	completions = { lsp = { enabled = true } },
})
