--- @brief
--- Driver backed by the `zoxide` executable. Nothing else invokes it.

local config = require('zoxide.config')

--- Lookups block the editor, so give up rather than hang.
local TIMEOUT_MS = 2000

--- Run `zoxide` to completion.
--- @param args string[]
--- @return string? stdout
--- @return string? err
local function exec(args)
  local exe = config.get().exe

  local spawned, process = pcall(
    vim.system,
    { exe, unpack(args) },
    { text = true }
  )
  if not spawned then
    return nil, ('could not run `%s`: %s'):format(exe, process)
  end

  local result = process:wait(TIMEOUT_MS)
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
