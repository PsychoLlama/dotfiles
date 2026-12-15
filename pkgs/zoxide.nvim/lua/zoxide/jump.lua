local driver = require('zoxide.driver')

local M = {}

--- @param message string
local function warn(message)
  vim.notify('zoxide.nvim: ' .. message, vim.log.levels.WARN)
end

--- Open the best match and make it the window's working directory.
--- @param patterns string[]
function M.run(patterns)
  local paths, err = driver.get().query(patterns)
  if not paths then
    warn(err or 'lookup failed')
    return
  end

  local path = paths[1]
  if not path then
    warn('no match for ' .. table.concat(patterns, ' '))
    return
  end

  local target = vim.fn.fnameescape(path)
  vim.cmd.edit(target)
  vim.cmd.lcd(target)
end

return M
