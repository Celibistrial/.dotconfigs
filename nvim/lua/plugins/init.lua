return {
	require('plugins.lualine'),
	require('plugins.conform'),
	require('plugins.blame'),
	require('plugins.lazy-lsp'),
	require('plugins.alpha'),
	require('plugins.catppuccin'),
	require('plugins.tardis'),
	require('plugins.lspconfig'),
	require('plugins.autopairs'),
	require('plugins.luasnip'),
	require('plugins.treesitter'),
	require('plugins.telescope'),
	require('plugins.telescope-recent-files'),
	require('plugins.neogit'),
	require('plugins.vim-matchup'),
	require('plugins.telescope-file-browser'),
	require('plugins.blink-cmp'),
	require('plugins.nvim-web-devicons'),
	{
		"kylechui/nvim-surround",
		version = "^3.0.0", -- Use for stability; omit to use `main` branch for the latest features
		event = "VeryLazy",
		config = function()
			require("nvim-surround").setup({
				-- Configuration here, or leave empty to use defaults
			})
		end
	},
	{ "nvzone/volt", lazy = true },
	{
		"nvzone/minty",
		cmd = { "Shades", "Huefy" },
	}
}
