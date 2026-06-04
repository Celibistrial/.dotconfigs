return {
	-- UI & Theme
	{
		"catppuccin/nvim",
		name = "catppuccin",
		priority = 1000,
		config = function()
			vim.cmd.colorscheme("catppuccin-mocha")
		end,
	},
	{
		"echasnovski/mini.hipatterns",
		config = function()
			require("configs.mini-hipatterns")
		end,
	},
	{
		"nvim-lualine/lualine.nvim",
		dependencies = { "nvim-tree/nvim-web-devicons" },
		config = function()
			require("configs.lualine")
		end,
	},
	{
		"goolord/alpha-nvim",
		config = function()
			require("configs.alpha")
		end,
	},

	-- LSP & Autocomplete
	{
		"neovim/nvim-lspconfig",
		dependencies = {
			"williamboman/mason.nvim",
			"williamboman/mason-lspconfig.nvim",
		},
		config = function()
			require("configs.lspconfig")
		end,
	},
	{
		"saghen/blink.cmp",
		version = "1.*",
		config = function()
			require("configs.blink")
		end,
	},
	{
		"stevearc/conform.nvim",
		config = function()
			require("configs.conform")
		end,
	},
	{
		"L3MON4D3/LuaSnip",
		config = function()
			require("configs.luasnip")
		end,
	},
	{ "dundalek/lazy-lsp.nvim" },

	-- Treesitter
	{
		"nvim-treesitter/nvim-treesitter",
		branch = 'master',
		build = ":TSUpdate",
		config = function()
			require("configs.treesitter")
		end,
	},

	-- Telescope
	{
		"nvim-telescope/telescope.nvim",
		branch = 'master',
		dependencies = {
			"nvim-lua/plenary.nvim",
			"nvim-telescope/telescope-file-browser.nvim",
			"smartpde/telescope-recent-files",
		},
		config = function()
			require("configs.telescope")
		end,
	},

	-- Git
	{
		"fredeeb/tardis.nvim",
		dependencies = { "nvim-lua/plenary.nvim" },
		config = function()
			require("configs.tardis")
		end,
	},
	{ "FabijanZulj/blame.nvim" },
	{
		"NeogitOrg/neogit",
		dependencies = {
			"nvim-lua/plenary.nvim",
			"sindrets/diffview.nvim",
		},
	},

	-- Editing Support
	{
		"windwp/nvim-autopairs",
		event = "InsertEnter",
		config = true,
	},
	{
		"kylechui/nvim-surround",
		version = "^3.0.0",
		event = "VeryLazy",
		config = true,
	},
	{ "andymass/vim-matchup" },

	-- Utilities
	{ "nvzone/volt",         lazy = true },
	{
		"nvzone/minty",
		cmd = { "Shades", "Huefy" },
	},
	{
		"nvim-tree/nvim-tree.lua",
		config = function()
			require("configs.nvim-tree")
		end,
	},

	{ "nvim-tree/nvim-web-devicons", lazy = true },
	{
		'abecodes/tabout.nvim',
		lazy = false,
		config = function()
			require('tabout').setup {
				tabkey = '<Tab>', -- key to trigger tabout, set to an empty string to disable
				backwards_tabkey = '<S-Tab>', -- key to trigger backwards tabout, set to an empty string to disable
				act_as_tab = true, -- shift content if tab out is not possible
				act_as_shift_tab = false, -- reverse shift content if tab out is not possible (if your keyboard/terminal supports <S-Tab>)
				default_tab = '<C-t>', -- shift default action (only at the beginning of a line, otherwise <TAB> is used)
				default_shift_tab = '<C-d>', -- reverse shift default action,
				enable_backwards = true, -- well ...
				completion = false, -- if the tabkey is used in a completion pum
				tabouts = {
					{ open = "'", close = "'" },
					{ open = '"', close = '"' },
					{ open = '`', close = '`' },
					{ open = '(', close = ')' },
					{ open = '[', close = ']' },
					{ open = '{', close = '}' }
				},
				ignore_beginning = true, --[[ if the cursor is at the beginning of a filled element it will rather tab out than shift the content ]]
				exclude = {} -- tabout will ignore these filetypes
			}
		end,
		dependencies = { -- These are optional
			"nvim-treesitter/nvim-treesitter",
			"saghen/blink.cmp",
		},

		opt = true, -- Set this to true if the plugin is optional
		event = 'InsertCharPre', -- Set the event to 'InsertCharPre' for better compatibility
		priority = 1000,
	},
}
