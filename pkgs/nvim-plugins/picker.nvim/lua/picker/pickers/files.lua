--- @type picker.Picker<picker.File>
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

  format = require('picker.format').path,

  preview = require('picker.previews').file,

  actions = require('picker.actions').file,
}
