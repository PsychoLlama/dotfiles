--- @class pick.File
--- @field path string Absolute path.

--- @type pick.Picker<pick.File>
return {
  name = 'files',

  source = {
    -- stylua: ignore
    command = {
      'fd',
      '--type', 'file',
      '--hidden',
      '--exclude', '.git/',
      '--color', 'never',
      '--strip-cwd-prefix=always',
      '--print0',
    },

    parse = function(text, ctx)
      return { path = vim.fs.joinpath(ctx.cwd, text) }
    end,
  },

  format = require('pick.format').path,

  actions = {
    open = function(file)
      vim.cmd.edit(vim.fn.fnameescape(file.path))
    end,
  },

  keys = {
    ['<cr>'] = 'open',
  },
}
