local pkg = require('core.pkg')
local repo = vim.fn.expand('<sfile>:h')

for _, name in ipairs({
  'dotfiles.nvim',
  'git.nvim',
  'note.nvim',
  'picker.nvim',
  'statusline.nvim',
  'zoxide.nvim',
}) do
  pkg.use(name, { source = vim.fs.joinpath(repo, 'pkgs', name) })
end
