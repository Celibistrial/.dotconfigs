local actions = require("telescope.actions")
local builtin = require("telescope.builtin")

require("telescope").setup({
	defaults = {
		mappings = {
			i = {
				["<esc>"] = actions.close,
			},
		},
	},
})

require("telescope").load_extension("file_browser")
require("telescope").load_extension("recent_files")

vim.keymap.set("n", "<leader><leader>", builtin.find_files, { desc = "Telescope find files" })
vim.keymap.set("n", "<leader>fg", builtin.live_grep, { desc = "Telescope live grep" })
vim.keymap.set("n", "<leader>fB", builtin.buffers, { desc = "Telescope buffers" })
vim.keymap.set("n", "<leader>fb", builtin.current_buffer_fuzzy_find, {
	noremap = true,
	silent = true,
	desc = "Fuzzy find in current buffer",
})
vim.keymap.set("n", "<leader>fh", builtin.help_tags, { desc = "Telescope help tags" })
