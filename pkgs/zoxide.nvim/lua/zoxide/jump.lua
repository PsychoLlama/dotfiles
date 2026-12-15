local query = require('zoxide.query')

local M = {}

--- @param message string
local function warn(message)
  vim.notify('zoxide.nvim: ' .. message, vim.log.levels.WARN)
end

--- @param path string
local function go(path)
  local target = vim.fn.fnameescape(path)
  vim.cmd.edit(target)
  vim.cmd.lcd(target)
end

--- Open the best match and make it the window's working directory. A lone
--- pattern naming a real directory is taken literally, as `z` does.
--- @param patterns string[]
function M.run(patterns)
  if #patterns == 1 then
    local literal = vim.fs.normalize(patterns[1])
    if vim.fn.isdirectory(literal) == 1 then
      go(literal)
      return
    end
  end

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

  go(best.path)
end

return M
