--- @type pick.Picker<pick.File>
return {
  name = 'files',

  source = {
    ranking = 'path',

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

  preview = require('pick.previews').file,

  actions = require('pick.actions').file,
}
