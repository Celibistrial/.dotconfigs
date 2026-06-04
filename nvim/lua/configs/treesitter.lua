require("nvim-treesitter.configs").setup({
	ensure_installed = { "c", "lua", "vim", "vimdoc", "javascript", "html", "tsx" },
	sync_install = false,
	highlight = {
		enable = true,
	},
	indent = { enable = false },
})
