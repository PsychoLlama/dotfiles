-- Lazy: `zoxide` is only required when the command runs or completes.
vim.api.nvim_create_user_command('Z', function(opts)
  require('zoxide').jump(opts.fargs)
end, {
  desc = 'Jump to a directory by pattern',
  force = true,
  nargs = '+',
  complete = function(...)
    return require('zoxide').complete(...)
  end,
})
