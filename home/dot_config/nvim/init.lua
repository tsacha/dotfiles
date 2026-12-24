-- Registered before vim.pack.add() so the hooks also run when a plugin is installed for the first time.
vim.api.nvim_create_autocmd("PackChanged", {
	callback = function(ev)
		local name, kind = ev.data.spec.name, ev.data.kind
		if name == "telescope-fzf-native.nvim" and (kind == "install" or kind == "update") then
			-- Synchronous so the library exists before telescope loads the extension further down.
			vim.system({ "make" }, { cwd = ev.data.path }):wait()
		elseif name == "nvim-treesitter" and kind == "update" then
			if not ev.data.active then
				vim.cmd.packadd("nvim-treesitter")
			end
			vim.cmd("TSUpdate")
		end
	end,
})

local theme = require("core.theme")

vim.pack.add({
	theme.plugin,

	"https://github.com/neovim/nvim-lspconfig",
	"https://github.com/nvim-treesitter/nvim-treesitter",
	"https://github.com/rachartier/tiny-inline-diagnostic.nvim",

	"https://github.com/saghen/blink.lib",
	"https://github.com/saghen/blink.cmp",
	"https://github.com/stevearc/conform.nvim",

	"https://github.com/nvim-lua/plenary.nvim",
	"https://github.com/nvim-telescope/telescope-fzf-native.nvim",
	"https://github.com/nvim-telescope/telescope.nvim",
	"https://github.com/nvim-telescope/telescope-file-browser.nvim",
})

theme.apply()

require("vim._core.ui2").enable()

require("core.keymap")
require("core.options")
require("core.lsp")
require("core.yank")

require("plugins.blink")
require("plugins.tiny-inline-diagnostic")
require("plugins.treesitter")
require("plugins.conform")
require("plugins.telescope")

require("plugins.gitsigns")
require("plugins.neoscroll")
require("plugins.guess-indent")
require("plugins.zen-mode")
require("plugins.spider")

require("plugins.helm")
require("plugins.typst")
