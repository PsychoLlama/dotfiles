--- @class pick.Directory
--- @field path string Absolute path, without a trailing slash.

--- @type pick.Picker<pick.Directory>
return {
  name = 'directories',

  source = {
    -- stylua: ignore
    command = {
      'fd',
      '--type', 'directory',
      '--hidden',
      '--exclude', '.git/',
      '--color', 'never',
      '--strip-cwd-prefix=always',
      '--print0',
    },

    parse = function(text, ctx)
      return { path = vim.fs.joinpath(ctx.cwd, (text:gsub('/$', ''))) }
    end,
  },

  format = require('pick.format').path,
  preview = require('pick.previews').directory,

  actions = {
    open = function(directory)
      vim.cmd.edit(vim.fn.fnameescape(directory.path))
    end,
  },
}
