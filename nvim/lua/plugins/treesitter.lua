return {
	"nvim-treesitter/nvim-treesitter",
	build = ":TSUpdate",
	config = function()
		local configs = require("nvim-treesitter.configs")

		configs.setup({
			ensure_installed = { "c", "lua", "vim", "vimdoc", "javascript", "html", "tsx" },
			sync_install = false,
			highlight = {
				enable = true, -- globally enable highlight
				-- disable = function(lang, buf)
				-- 	-- disable for everything except tsx
				-- 	return lang ~= "tsx"
				-- end,
			},
			indent = { enable = false },
		})
	end,
}
