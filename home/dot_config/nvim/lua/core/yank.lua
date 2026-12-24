if vim.fn.has("wsl") == 1 then
	vim.g.clipboard = "osc52"
end

-- A yank leaves the cursor at the start of the yanked text; these restore where it was before the yank.
vim.keymap.set({ "n", "x" }, "y", function()
	vim.b.cursor_pre_yank = vim.api.nvim_win_get_cursor(0)
	return "y"
end, { expr = true })

vim.keymap.set("n", "Y", function()
	vim.b.cursor_pre_yank = vim.api.nvim_win_get_cursor(0)
	return "y$"
end, { expr = true })

vim.api.nvim_create_autocmd("TextYankPost", {
	callback = function()
		if vim.v.event.operator == "y" and vim.b.cursor_pre_yank then
			vim.api.nvim_win_set_cursor(0, vim.b.cursor_pre_yank)
			vim.b.cursor_pre_yank = nil
		end
	end,
})
