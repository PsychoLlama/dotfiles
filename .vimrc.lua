local pkg = require('core.pkg')
local plugins = vim.fn.expand('<sfile>:h') .. '/pkgs/nvim-plugins'

for _, name in ipairs({
  'dotfiles.nvim',
  'git.nvim',
  'note.nvim',
  'picker.nvim',
  'project.nvim',
  'statusline.nvim',
  'zoxide.nvim',
}) do
  pkg.use(name, { source = vim.fs.joinpath(plugins, name) })
end
