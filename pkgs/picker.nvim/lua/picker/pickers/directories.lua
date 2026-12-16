--- @class picker.Directory
--- @field path string Absolute path, without a trailing slash.

--- @type picker.Picker<picker.Directory>
return {
  name = 'directories',

  source = {
    ranking = 'path',

    -- stylua: ignore
    command = {
      'fd',
      '--type', 'directory',
      '--hidden',
      '--exclude', '.git/',
      '--color', 'never',
      '--strip-cwd-prefix=always',
      '--print0',

      -- Leaves out the trailing slash, which would count as an empty name.
      '--format', '{}',
    },

    parse = function(text, ctx)
      return { path = vim.fs.joinpath(ctx.cwd, text) }
    end,
  },

  format = require('picker.format').path,
  preview = require('picker.previews').directory,

  actions = {
    open = function(directory)
      vim.cmd.edit(vim.fn.fnameescape(directory.path))
    end,
  },
}
