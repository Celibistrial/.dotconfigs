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
		event = { "BufReadPost", "BufNewFile" },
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
	{
		"MeanderingProgrammer/render-markdown.nvim",
		ft = { "markdown", "codecompanion" },
		dependencies = {
			"nvim-treesitter/nvim-treesitter",
			"nvim-tree/nvim-web-devicons",
		},
		config = function()
			require("configs.render-markdown")
		end,
	},

	-- LSP & Autocomplete
	{
		"neovim/nvim-lspconfig",
		event = { "BufReadPre", "BufNewFile" },
		dependencies = {
			"williamboman/mason.nvim",
			"williamboman/mason-lspconfig.nvim",
			"saghen/blink.cmp",
		},
		config = function()
			require("configs.lspconfig")
		end,
	},
	{
		"saghen/blink.cmp",
		version = "1.*",
		event = "InsertEnter",
		dependencies = { "L3MON4D3/LuaSnip" }, -- snippets preset = "luasnip" needs it loaded first
		config = function()
			require("configs.blink")
		end,
	},
	{
		"stevearc/conform.nvim",
		cmd = "ConformInfo",
		keys = { "cf" },
		config = function()
			require("configs.conform")
		end,
	},
	{
		"L3MON4D3/LuaSnip",
		event = "InsertEnter",
		config = function()
			require("configs.luasnip")
		end,
	},
	{
		"olimorris/codecompanion.nvim",
		cmd = { "CodeCompanion", "CodeCompanionChat", "CodeCompanionActions", "CodeCompanionHistory" },
		keys = {
			{ "<leader>aa", "<cmd>CodeCompanionChat Toggle<cr>", mode = { "n", "v" }, desc = "AI chat toggle" },
			{ "<leader>ai", ":CodeCompanion ", mode = { "n", "v" }, desc = "AI inline edit" },
			{ "<leader>ap", "<cmd>CodeCompanionActions<cr>", mode = { "n", "v" }, desc = "AI action palette" },
			{ "ga", "<cmd>CodeCompanionChat Add<cr>", mode = "v", desc = "Add selection to AI chat" },
			{ "<leader>at", "<cmd>CCThink<cr>", mode = "n", desc = "AI toggle thinking" },
			{ "<leader>ah", "<cmd>CodeCompanionHistory<cr>", mode = "n", desc = "AI chat history" },
		},
		dependencies = {
			"nvim-lua/plenary.nvim",
			"nvim-treesitter/nvim-treesitter",
			"ravitemer/codecompanion-history.nvim", -- auto-save & browse past chats
		},
		config = function()
			require("configs.codecompanion")
		end,
	},

	-- Treesitter
	{
		"nvim-treesitter/nvim-treesitter",
		branch = 'master',
		event = { "BufReadPost", "BufNewFile" },
		build = ":TSUpdate",
		config = function()
			require("configs.treesitter")
		end,
	},

	-- Telescope
	{
		"nvim-telescope/telescope.nvim",
		branch = 'master',
		cmd = "Telescope",
		keys = { "<leader><leader>", "<leader>fg", "<leader>fB", "<leader>fb", "<leader>fh", "<leader>fs", "<leader>fS" },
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
		cmd = "Tardis",
		dependencies = { "nvim-lua/plenary.nvim" },
		config = function()
			require("configs.tardis")
		end,
	},
	{
		"FabijanZulj/blame.nvim",
		cmd = { "BlameToggle" },
		keys = { { "<leader>gb", "<cmd>BlameToggle<cr>", desc = "Toggle git blame" } },
		config = true,
	},
	{
		"NeogitOrg/neogit",
		cmd = "Neogit",
		keys = { { "<leader>gg", "<cmd>Neogit<cr>", desc = "Open Neogit" } },
		dependencies = {
			"nvim-lua/plenary.nvim",
			"sindrets/diffview.nvim",
		},
		config = true,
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
	{
		"NMAC427/guess-indent.nvim",
		event = { "BufReadPost", "BufNewFile" },
		config = true,
	},

	-- Utilities
	{ "nvzone/volt",         lazy = true },
	{
		"nvzone/minty",
		cmd = { "Shades", "Huefy" },
	},
	{
		"nvim-tree/nvim-tree.lua",
		cmd = { "NvimTreeToggle", "NvimTreeFindFile" },
		keys = { "<leader>e", "<leader>w" },
		config = function()
			require("configs.nvim-tree")
		end,
	},

	{ "nvim-tree/nvim-web-devicons", lazy = true },
}
