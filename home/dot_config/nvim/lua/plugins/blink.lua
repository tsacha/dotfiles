require("blink.cmp").setup({
	keymap = { preset = "super-tab" },
	signature = { enabled = true },
	sources = {
		default = { "lsp", "path", "snippets" },
	},
	completion = {
		documentation = { auto_show = true, auto_show_delay_ms = 500 },
		menu = {
			draw = {
				treesitter = { "lsp" },
				columns = { { "kind_icon", "label", "label_description", gap = 1 }, { "kind" } },
			},
		},
	},
	-- The Lua matcher needs no prebuilt Rust binary, so nothing has to be downloaded or compiled per machine.
	fuzzy = { implementation = "lua" },
})
