vim.bo.textwidth = 80
vim.opt_local.formatoptions:append("t")

vim.keymap.set("n", "<leader>w", function()
	if vim.bo.textwidth == 0 then
		vim.bo.textwidth = 80
		vim.opt_local.formatoptions:append("t")
		vim.notify("Auto-wrap 80: on")
	else
		vim.bo.textwidth = 0
		vim.opt_local.formatoptions:remove("t")
		vim.notify("Auto-wrap 80: off")
	end
end, { buffer = true, desc = "Toggle auto-wrap at 80 columns" })
