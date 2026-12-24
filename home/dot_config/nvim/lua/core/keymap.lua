vim.g.mapleader = " "
vim.g.maplocalleader = " "

local map = vim.keymap.set

map("n", "<leader>c", '"+yy')
map("x", "<leader>c", '"+y')

map("n", "<leader>s", "<cmd>write<cr>")
map("n", "<leader>q", "<cmd>quit<cr>")
map("n", "<leader>Q", "<cmd>quitall!<cr>")
map("n", "<leader>tt", "<cmd>tabnew<cr>")
map("n", "<leader>tn", "<cmd>tabprevious<cr>")
map("n", "<leader>tr", "<cmd>tabnext<cr>")
map("n", "<leader>m", "<cmd>vsplit<cr>")
map("n", "<leader>p", "<cmd>split<cr>")
map("n", "<leader>o", "<C-w>w")
