local repo = vim.fn.expand('<sfile>:h')

require('core.pkg').override('dotfiles.nvim', function(plugin)
  return vim.tbl_extend('force', plugin or {}, {
    source = vim.fs.joinpath(repo, 'pkgs/dotfiles.nvim'),
    type = 'path',
  })
end)

require('core.pkg').override('note.nvim', function(plugin)
  return vim.tbl_extend('force', plugin or {}, {
    source = vim.fs.joinpath(repo, 'pkgs/note.nvim'),
    type = 'path',
  })
end)

require('core.pkg').override('picker.nvim', function(plugin)
  return vim.tbl_extend('force', plugin or {}, {
    source = vim.fs.joinpath(repo, 'pkgs/picker.nvim'),
    type = 'path',
  })
end)

require('core.pkg').override('zoxide.nvim', function(plugin)
  return vim.tbl_extend('force', plugin or {}, {
    source = vim.fs.joinpath(repo, 'pkgs/zoxide.nvim'),
    type = 'path',
  })
end)
