--- @brief
--- Driver backed by the `zoxide` executable. Nothing else invokes it.

local EXECUTABLE = 'zoxide'

--- Lookups block the editor, so give up rather than hang.
local TIMEOUT_MS = 2000

--- Run `zoxide` to completion.
--- @param args string[]
--- @return string? stdout
--- @return string? err
local function exec(args)
  if vim.fn.executable(EXECUTABLE) ~= 1 then
    return nil, '`zoxide` is not installed'
  end

  local result = vim
    .system({ EXECUTABLE, unpack(args) }, { text = true })
    :wait(TIMEOUT_MS)

  if result.code ~= 0 then
    return nil, vim.trim(result.stderr or '')
  end

  return result.stdout or ''
end

--- @type zoxide.Driver
local M = {
  query = function(patterns)
    local stdout, err =
      exec(vim.list_extend({ 'query', '--list', '--' }, patterns))

    if not stdout then
      return nil, err
    end

    return vim.split(stdout, '\n', { trimempty = true })
  end,
}

return M
