require("nvim-treesitter").install({
	"bash",
	"c",
	"comment",
	"css",
	"csv",
	"diff",
	"dockerfile",
	"gitignore",
	"go",
	"hcl",
	"helm",
	"html",
	"javascript",
	"jsdoc",
	"json",
	"lua",
	"luadoc",
	"make",
	"markdown",
	"markdown_inline",
	"nginx",
	"php",
	"python",
	"query",
	"regex",
	"rust",
	"scss",
	"svelte",
	"sql",
	"templ",
	"terraform",
	"toml",
	"tsv",
	"typescript",
	"typst",
	"vim",
	"vimdoc",
	"xml",
	"yaml",
	"zig",
})

vim.api.nvim_create_autocmd("FileType", {
	callback = function(args)
		local lang = vim.treesitter.language.get_lang(args.match)
		if not lang or not vim.treesitter.language.add(lang) then
			return
		end
		vim.treesitter.start(args.buf, lang)
		vim.bo[args.buf].indentexpr = "v:lua.require'nvim-treesitter'.indentexpr()"
	end,
})
