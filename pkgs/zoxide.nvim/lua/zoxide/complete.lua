local query = require('zoxide.query')

local M = {}

--- The arguments typed so far, up to the cursor.
--- @param cmdline string
--- @param cursorpos integer
--- @return string[]
local function typed_args(cmdline, cursorpos)
  local parsed, cmd =
    pcall(vim.api.nvim_parse_cmd, cmdline:sub(1, cursorpos), {})

  return parsed and cmd.args or {}
end

--- Suggest directories for the pattern under the cursor, best match first.
---
--- A completion replaces one argument with a whole path, which only makes
--- sense for a lone pattern: beside other patterns, the path would be searched
--- for as one more of them. So anything but a single pattern suggests nothing.
--- @param arglead string The argument being completed.
--- @param cmdline string The whole command line.
--- @param cursorpos integer Byte offset of the cursor in `cmdline`.
--- @return string[] paths
function M.run(arglead, cmdline, cursorpos)
  if arglead == '' or #typed_args(cmdline, cursorpos) ~= 1 then
    return {}
  end

  local matches = query.run({ arglead }) or {}

  return vim.tbl_map(function(match)
    -- Keep a path with spaces as one argument.
    return (match.path:gsub('[\\ ]', '\\%0'))
  end, matches)
end

return M
