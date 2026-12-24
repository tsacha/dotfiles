vim.lsp.enable({
	"gopls",
	"helm_ls",
	"lua_ls",
	"rust_analyzer",
	"tinymist",
	"tofu_ls",
	"ty",
	"yamlls",
	"zls",
})

vim.lsp.config("rust_analyzer", {
	settings = {
		["rust-analyzer"] = {
			cargo = { allFeatures = true },
			check = { command = "clippy" },
		},
	},
})

vim.lsp.config("zls", {
	filetypes = { "zig", "zon" },
	settings = {
		zls = { enable_build_on_save = true },
	},
})

vim.lsp.config("tofu_ls", {
	settings = {
		validate = false,
		format = { enable = true },
		completion = true,
		hover = true,
	},
})

vim.diagnostic.config({ float = { source = true } })

vim.api.nvim_create_autocmd("LspAttach", {
	callback = function(event)
		local telescope = require("telescope.builtin")

		local function map(key, rhs, desc, mode)
			vim.keymap.set(mode or "n", "<leader>l" .. key, rhs, { buffer = event.buf, desc = "LSP: " .. desc })
		end

		map("r", telescope.lsp_references, "References")
		map("i", telescope.lsp_implementations, "Implementations")
		map("t", telescope.lsp_type_definitions, "Type definitions")
		map("O", telescope.lsp_document_symbols, "Document symbols")
		map("d", telescope.lsp_definitions, "Definitions")
		map("n", vim.lsp.buf.rename, "Rename")
		map("a", vim.lsp.buf.code_action, "Code action", { "n", "x" })
		map("c", telescope.lsp_incoming_calls, "Incoming calls")
		map("C", telescope.lsp_outgoing_calls, "Outgoing calls")

		vim.keymap.set("n", "gd", vim.lsp.buf.definition, { buffer = event.buf, desc = "LSP: Go to definition" })
	end,
})
