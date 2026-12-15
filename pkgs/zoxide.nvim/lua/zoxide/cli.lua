--- @brief
--- Driver backed by the `zoxide` executable. Nothing else invokes it.

local config = require('zoxide.config')

--- Lookups block the editor, so give up rather than hang.
local TIMEOUT_MS = 2000

--- Exit code `SystemObj:wait()` reports for a process it timed out.
local TIMED_OUT = 124

--- Run `zoxide` to completion.
--- @param args string[]
--- @return string? stdout
--- @return string? err
local function exec(args)
  local exe = config.get().exe

  -- Spawning throws when the executable is missing. Waiting throws on CTRL-C.
  local ran, result = pcall(function()
    return vim.system({ exe, unpack(args) }, { text = true }):wait(TIMEOUT_MS)
  end)

  if not ran then
    if vim.fn.executable(exe) ~= 1 then
      return nil, ('`%s` is not executable'):format(exe)
    end

    return nil, ('could not run `%s`: %s'):format(exe, result)
  end

  if result.code == TIMED_OUT then
    return nil, ('`%s` timed out'):format(exe)
  end

  if result.code ~= 0 then
    return nil, vim.trim(result.stderr or '')
  end

  return result.stdout or ''
end

--- Parse `zoxide query --list --score`: a right-aligned score, a space, then
--- the path.
--- @param stdout string
--- @return zoxide.Match[]
local function parse_matches(stdout)
  local matches = {}
  for line in vim.gsplit(stdout, '\n', { trimempty = true }) do
    local score, path = line:match('^%s*([%d.]+) (.+)$')
    if score then
      table.insert(matches, { path = path, score = tonumber(score) })
    end
  end

  return matches
end

--- @type zoxide.Driver
local M = {
  query = function(patterns)
    local stdout, err =
      exec(vim.list_extend({ 'query', '--list', '--score', '--' }, patterns))

    if not stdout then
      return nil, err
    end

    return parse_matches(stdout)
  end,
}

return M
