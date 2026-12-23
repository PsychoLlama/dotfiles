--- @class picker.Match: picker.File
--- @field line integer
--- @field column integer
--- @field text string The matching line.

--- Split a match: `path`, NUL, `line:column:text`.
--- @param text string
--- @return string path
--- @return string line
--- @return string column
--- @return integer content_start
local function split(text)
  local path, line, column, content_start =
    text:match('^(%Z*)%z(%d+):(%d+):()')

  return path, line, column, content_start
end

--- @type picker.Picker<picker.Match>
return {
  name = 'grep',

  source = {
    live = function(query)
      if query == '' then
        return nil
      end

      -- stylua: ignore
      return {
        'rg',
        '--smart-case',
        '--hidden',
        '--glob', '!.git/',
        '--no-messages',
        '--no-heading',
        '--with-filename',
        '--line-number',
        '--column',
        '--null',

        -- One match in a minified file can be megabytes long.
        '--max-columns', '500',
        '--max-columns-preview',

        -- Only color what matched.
        '--color', 'always',
        '--colors', 'path:none',
        '--colors', 'line:none',
        '--colors', 'column:none',

        '--regexp', query,
      }
    end,

    parse = function(text, ctx)
      local path, line, column, content_start = split(text)

      return {
        path = vim.fs.joinpath(ctx.cwd, path),
        line = tonumber(line),
        column = tonumber(column),
        text = text:sub(content_start),
      }
    end,
  },

  format = function(text)
    local path, line, _, content_start = split(text)
    local indent_end = text:match('^%s*()', content_start)

    return {
      { text = ('%s:%s  '):format(path, line), hl = 'PickerDirectory' },
      { text = text:sub(indent_end), offset = indent_end - 1 },
    }
  end,

  preview = require('picker.previews').file,
  actions = require('picker.actions').file,
}
