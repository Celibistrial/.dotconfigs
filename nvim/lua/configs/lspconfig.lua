require("mason").setup()
require("mason-lspconfig").setup({
	ensure_installed = { "lua_ls" },
	handlers = {
		function(server_name)
			require("lspconfig")[server_name].setup({
				on_attach = function(client, bufnr)
					local bufmap = function(mode, lhs, rhs)
						vim.keymap.set(mode, lhs, rhs, { buffer = bufnr })
					end

					bufmap("n", "K", vim.lsp.buf.hover)
					bufmap("n", "gd", vim.lsp.buf.definition)
					bufmap("n", "gD", vim.lsp.buf.declaration)
					bufmap("n", "gi", vim.lsp.buf.implementation)
					bufmap("n", "go", vim.lsp.buf.type_definition)
					bufmap("n", "gr", vim.lsp.buf.references)
					bufmap("n", "gs", vim.lsp.buf.signature_help)
					bufmap("n", "cr", vim.lsp.buf.rename)
					bufmap("n", "ca", vim.lsp.buf.code_action)
					bufmap("n", "cl", vim.diagnostic.open_float)
					bufmap("n", "[d", vim.diagnostic.goto_prev)
					bufmap("n", "]d", vim.diagnostic.goto_next)
				end,
				settings = {
					Lua = {
						diagnostics = {
							globals = { "vim" },
						},
					},
					nixd = {
						formatting = {
							command = { "alejandra" },
						},
					},
				},
			})
		end,
	},
})

vim.api.nvim_set_keymap("n", "<CR>", "<CR><Cmd>cclose<CR>", { noremap = false, silent = true })
vim.api.nvim_set_keymap("n", "<ESC>", "<Cmd>cclose<CR>", { noremap = false, silent = true })

vim.api.nvim_create_autocmd("LspAttach", {
	callback = function()
		local bufmap = function(mode, lhs, rhs)
			vim.keymap.set(mode, lhs, rhs, { buffer = true })
		end

		bufmap("n", "K", vim.lsp.buf.hover)
		bufmap("n", "gd", vim.lsp.buf.definition)
		bufmap("n", "gD", vim.lsp.buf.declaration)
		bufmap("n", "gi", vim.lsp.buf.implementation)
		bufmap("n", "go", vim.lsp.buf.type_definition)
		bufmap("n", "gr", vim.lsp.buf.references)
		bufmap("n", "gs", vim.lsp.buf.signature_help)
		bufmap("n", "cr", vim.lsp.buf.rename)
		bufmap("n", "ca", vim.lsp.buf.code_action)
		bufmap("n", "cl", vim.diagnostic.open_float)
		bufmap("n", "[d", vim.diagnostic.goto_prev)
		bufmap("n", "]d", vim.diagnostic.goto_next)
	end,
})

vim.lsp.handlers["textDocument/hover"] = vim.lsp.with(vim.lsp.handlers.hover, { border = "rounded" })
vim.lsp.handlers["textDocument/signatureHelp"] =
    vim.lsp.with(vim.lsp.handlers.signature_help, { border = "rounded" })

vim.opt.signcolumn = "yes"
vim.diagnostic.config({
	virtual_text = false,
	signs = true,
	underline = true,
	update_in_insert = false,
	severity_sort = true,
})
