local query = require('zoxide.query')

local M = {}

--- An item for the command-line popup menu. See
--- `:command-completion-customlist`.
--- @class zoxide.Completion
--- @field word string The path, escaped to stay one argument.
--- @field abbr string The path as displayed, with `~` for home.
--- @field menu string The match's score.

--- The arguments typed so far, up to the cursor.
--- @param cmdline string
--- @param cursorpos integer
--- @return string[]
local function typed_args(cmdline, cursorpos)
  local cmd = vim.npcall(vim.api.nvim_parse_cmd, cmdline:sub(1, cursorpos))

  return cmd and cmd.args or {}
end

--- Suggest directories for the pattern under the cursor, best match first.
---
--- A completion replaces one argument with a whole path, which only makes
--- sense for a lone pattern: beside other patterns, the path would be searched
--- for as one more of them. So anything but a single pattern suggests nothing.
--- @param arglead string The argument being completed.
--- @param cmdline string The whole command line.
--- @param cursorpos integer Byte offset of the cursor in `cmdline`.
--- @return zoxide.Completion[] items
function M.run(arglead, cmdline, cursorpos)
  if arglead == '' or #typed_args(cmdline, cursorpos) ~= 1 then
    return {}
  end

  local matches = query.run({ arglead }) or {}

  return vim.tbl_map(function(match)
    --- @type zoxide.Completion
    return {
      word = match.path:gsub('[\\ ]', '\\%0'),
      abbr = vim.fn.fnamemodify(match.path, ':~'),
      menu = ('%.1f'):format(match.score),
    }
  end, matches)
end

return M
