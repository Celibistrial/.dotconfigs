local opt = vim.opt
vim.g.mapleader = " "

-- disable netrw early (nvim-tree is lazy-loaded; must be set before any dir buffer)
vim.g.loaded_netrw = 1
vim.g.loaded_netrwPlugin = 1

opt.cursorline = true
opt.number = true
opt.relativenumber = false
opt.termguicolors = true
opt.conceallevel = 1
opt.winborder = "none" -- 0.11: global float border (replaces deprecated handler overrides)

vim.keymap.set("n", "<C-Tab>", ":tabnext<CR>")
vim.keymap.set("n", "<C-S-Tab>", ":tabprevious<CR>")

vim.keymap.set("n", "<leader>tn", ":tabnew<CR>")
vim.keymap.set("n", "<leader>tc", ":tabclose<CR>")

vim.keymap.set("i", "<C-BS>", "<C-w>")
vim.keymap.set("c", "<C-BS>", "<C-w>")
vim.keymap.set("i", "<C-H>", "<C-w>") -- using Ctrl+Backspace delete a word. ref:https://www.reddit.com/r/neovim/comments/prp8zw/using_ctrlbackspace_in_neovim/
vim.keymap.set("c", "<C-H>", "<C-w>")


vim.cmd([[
"set clipboard+=unnamedplus
" " Copy to clipboard
vnoremap  <leader>y  "+y
nnoremap  <leader>Y  "+yg_
nnoremap  <leader>y  "+y
nnoremap  <leader>yy  "+yy
" " Paste from clipboard
nnoremap <leader>p "+p
nnoremap <leader>P "+P
vnoremap <leader>p "+p
vnoremap <leader>P "+P

set foldmethod=syntax
set nofoldenable
set ic
set smartcase
set undofile
]])
