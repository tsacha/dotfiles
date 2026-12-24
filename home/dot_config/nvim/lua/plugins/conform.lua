require("conform").setup({
	formatters_by_ft = {
		python = { "ruff_format" },
		go = { "gofmt" },
		lua = { "stylua" },
		rust = { "rustfmt" },
		fish = { "fish_indent" },
		sh = { "shfmt" },
		bash = { "shfmt" },
		zsh = { "shfmt" },
		yaml = { "yamlfmt" },
		markdown = { "prettier" },
	},
	formatters = {
		yamlfmt = {
			inherit = false,
			command = "yamlfmt",
			args = { "-formatter", "include_document_start=false", "-" },
		},
	},
	format_on_save = function(bufnr)
		if vim.g.disable_autoformat or vim.b[bufnr].disable_autoformat then
			return
		end
		if vim.api.nvim_buf_get_name(bufnr):match("/node_modules/") then
			return
		end
		return { timeout_ms = 500, lsp_format = "fallback" }
	end,
})

vim.api.nvim_create_user_command("FormatDisable", function(opts)
	if opts.bang then
		vim.b.disable_autoformat = true
	else
		vim.g.disable_autoformat = true
	end
	vim.notify("Autoformat disabled" .. (opts.bang and " (buffer)" or " (global)"), vim.log.levels.WARN)
end, { desc = "Disable autoformat-on-save", bang = true })

vim.api.nvim_create_user_command("FormatEnable", function()
	vim.b.disable_autoformat = false
	vim.g.disable_autoformat = false
	vim.notify("Autoformat enabled")
end, { desc = "Re-enable autoformat-on-save" })

vim.keymap.set("n", "<leader>uf", function()
	vim.cmd(vim.g.disable_autoformat and "FormatEnable" or "FormatDisable")
end, { desc = "Toggle autoformat" })
