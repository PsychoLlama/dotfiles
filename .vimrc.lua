local repo = vim.fn.expand('<sfile>:h')

require('core.pkg').override('dotfiles.nvim', function(plugin)
  return vim.tbl_extend('force', plugin or {}, {
    source = vim.fs.joinpath(
      repo,
      'roots/configs/neovim/plugins/_dotfiles.nvim'
    ),
    type = 'path',
  })
end)

require('core.pkg').override('note.nvim', function(plugin)
  return vim.tbl_extend('force', plugin or {}, {
    source = vim.fs.joinpath(repo, 'roots/configs/neovim/plugins/_note.nvim'),
    type = 'path',
  })
end)
