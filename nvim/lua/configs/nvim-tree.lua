-- netrw disabled eagerly in core/settings.lua (required before lazy nvim-tree loads)
require("nvim-tree").setup({
  sort = {
    sorter = "case_sensitive",
  },
  view = {
    width = 30,
  },
  renderer = {
    group_empty = true,
  },
  filters = {
    dotfiles = true,
  },
})

vim.keymap.set("n", "<leader>e", ":NvimTreeToggle<CR>", { silent = true, desc = "Toggle NvimTree" })
vim.keymap.set("n", "<leader>w", ":NvimTreeFindFile<CR>", { silent = true, desc = "Find File in NvimTree" })
