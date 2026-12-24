require("tiny-inline-diagnostic").setup({
	preset = "classic",
	options = {
		show_source = { enabled = true, if_many = true },
		set_arrow_to_diag_color = true,
		add_messages = { display_count = true },
		show_all_diags_on_cursorline = true,
	},
})
