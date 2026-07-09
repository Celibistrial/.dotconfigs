require("mason").setup()

-- blink.cmp provides extended LSP capabilities; wire them into every server
local capabilities = require("blink.cmp").get_lsp_capabilities()

require("mason-lspconfig").setup({
	ensure_installed = { "lua_ls" },
	handlers = {
		-- default handler: applies to all servers without a named override
		function(server_name)
			require("lspconfig")[server_name].setup({
				capabilities = capabilities,
			})
		end,
		["lua_ls"] = function()
			require("lspconfig").lua_ls.setup({
				capabilities = capabilities,
				settings = {
					Lua = {
						diagnostics = { globals = { "vim" } },
					},
				},
			})
		end,
		["nixd"] = function()
			require("lspconfig").nixd.setup({
				capabilities = capabilities,
				settings = {
					nixd = {
						formatting = { command = { "alejandra" } },
					},
				},
			})
		end,
	},
})

-- close-on-Enter/Esc scoped to the quickfix window only (was a risky global <CR> remap)
vim.api.nvim_create_autocmd("FileType", {
	pattern = "qf",
	callback = function(ev)
		vim.keymap.set("n", "<CR>", "<CR><Cmd>cclose<CR>", { buffer = ev.buf, silent = true })
		vim.keymap.set("n", "<ESC>", "<Cmd>cclose<CR>", { buffer = ev.buf, silent = true })
	end,
})

-- LSP buffer-local keymaps. 0.11 provides natives (K, grn, gra, grr, gri, grt, [d, ]d);
-- only bind value-adds not covered by defaults.
vim.api.nvim_create_autocmd("LspAttach", {
	callback = function(ev)
		local bufmap = function(mode, lhs, rhs)
			vim.keymap.set(mode, lhs, rhs, { buffer = ev.buf })
		end

		bufmap("n", "gd", vim.lsp.buf.definition) -- no native default
		bufmap("n", "gD", vim.lsp.buf.declaration) -- no native default
		bufmap("n", "cl", vim.diagnostic.open_float)
		bufmap("n", "cr", vim.lsp.buf.rename) -- rename (also native grn)
		bufmap("n", "ca", vim.lsp.buf.code_action) -- code action (also native gra)
		bufmap("n", "gi", vim.lsp.buf.implementation) -- (also native gri)
		bufmap("n", "go", vim.lsp.buf.type_definition) -- (also native grt)
		bufmap("n", "gr", vim.lsp.buf.references) -- (also native grr); shadows gr-family
		bufmap("n", "gs", vim.lsp.buf.signature_help) -- (native is insert <C-S>)
	end,
})

vim.opt.signcolumn = "yes"
vim.diagnostic.config({
	virtual_text = false,
	signs = true,
	underline = true,
	update_in_insert = false,
	severity_sort = true,
})
