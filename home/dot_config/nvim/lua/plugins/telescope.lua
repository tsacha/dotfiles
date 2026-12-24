local telescope = require("telescope")
local builtin = require("telescope.builtin")

telescope.setup({
	defaults = {
		layout_strategy = "horizontal",
		layout_config = {
			horizontal = { width = 0.9 },
		},
	},
	extensions = {
		file_browser = {
			theme = "ivy",
			hijack_netrw = true,
		},
	},
})
telescope.load_extension("fzf")
-- Loaded at startup, not on first use, so that hijack_netrw applies to `nvim <dir>` as well.
telescope.load_extension("file_browser")

local map = vim.keymap.set
map("n", "<leader>fs", builtin.current_buffer_fuzzy_find, { desc = "Search in buffer" })
map("n", "<leader>fS", function()
	builtin.live_grep({ cwd = vim.fs.root(0, ".git") or vim.uv.cwd() })
end, { desc = "Grep in repository" })
map("n", "<leader>fb", builtin.buffers, { desc = "Buffers" })
map("n", "<leader>fg", function()
	builtin.git_files({ show_untracked = true })
end, { desc = "Git files" })
map("n", "<leader>fm", builtin.marks, { desc = "Marks" })
map("n", "<leader>fr", builtin.registers, { desc = "Registers" })
map("n", "<leader>dd", builtin.diagnostics, { desc = "Diagnostics" })
map("n", "<leader>fF", builtin.find_files, { desc = "Find files" })
map("n", "<leader>ff", function()
	telescope.extensions.file_browser.file_browser({
		path = "%:p:h",
		no_ignore = true,
		grouped = true,
		follow_symlinks = true,
	})
end, { desc = "File browser" })
