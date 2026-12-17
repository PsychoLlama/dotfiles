--- @brief
--- Public API for git's configuration. Everything here is async: call it from a
--- `vim.async` task.

local cli = require('git.cli')

local M = {}

--- Read a setting.
--- @async
--- @param name string Example: `user.name`.
--- @param opts? git.Opts
--- @return string? value
--- @return git.Error? err
function M.get(name, opts)
  local stdout, err = cli.run({ 'config', 'get', name }, opts)
  if not stdout then
    -- Fails silently when there's no such setting.
    if assert(err).message == '' then
      return nil,
        cli.error('not_configured', ('`%s` is not set'):format(name))
    end

    return nil, err
  end

  return (stdout:gsub('\n$', ''))
end

return M
