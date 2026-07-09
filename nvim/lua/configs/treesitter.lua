require("nvim-treesitter.configs").setup({
	ensure_installed = {
		"c", "cpp", "lua", "vim", "vimdoc", "javascript", "typescript",
		"tsx", "html", "rust", "python", "nix", "bash", "markdown", "markdown_inline",
	},
	sync_install = false,
	highlight = {
		enable = true,
	},
	indent = { enable = true, disable = { "python" } }, -- TS python indent is janky
})
