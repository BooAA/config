vim.opt.backspace = {"eol", "start", "indent"}

vim.opt.ignorecase = true
vim.opt.smartcase = true
vim.opt.incsearch = true

vim.opt.tabstop = 8
vim.opt.softtabstop = indent
vim.opt.shiftwidth = 8
vim.opt.expandtab = true
vim.opt.autoindent = true
vim.opt.smartindent = true

vim.opt.swapfile = false
vim.opt.backup = false
vim.opt.undofile = true
vim.opt.writebackup = false

-- vim.opt.number = true
vim.opt.mouse = "a"
vim.opt.termguicolors = true
-- vim.opt.syntax = "enable"
-- vim.opt.cursorline = true

vim.opt.clipboard = "unnamedplus"
vim.g.clipboard = 'osc52'

vim.cmd("syntax off")

vim.api.nvim_create_autocmd("FileType", {
  callback = function(args)
    pcall(vim.treesitter.stop, args.buf)
  end,
})

vim.cmd.colorscheme("vim")
