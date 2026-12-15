local query = require('zoxide.query')

local M = {}

--- @param message string
local function warn(message)
  vim.notify('zoxide.nvim: ' .. message, vim.log.levels.WARN)
end

--- Open the best match and make it the window's working directory.
--- @param patterns string[]
function M.run(patterns)
  local matches, err = query.run(patterns)
  if not matches then
    warn(err or 'lookup failed')
    return
  end

  local best = matches[1]
  if not best then
    warn('no match for ' .. table.concat(patterns, ' '))
    return
  end

  local target = vim.fn.fnameescape(best.path)
  vim.cmd.edit(target)
  vim.cmd.lcd(target)
end

return M
