local address = require('git.remote.address')
local cli = require('git.cli')

local M = {}

--- @class git.Remote
--- @field name string
--- @field url string Where it fetches from, after any `url.*.insteadOf`.
--- @field address? git.remote.Address Parsed from `url`. `nil` for a local path.

--- @async
--- @param opts? git.Opts
--- @return git.Remote[]? remotes
--- @return git.Error? err
function M.list(opts)
  local stdout, err = cli.run({ 'remote', '--verbose' }, opts)
  if not stdout then
    return nil, err
  end

  local remotes = {}
  for line in vim.gsplit(stdout, '\n', { trimempty = true }) do
    local name, url = line:match('^(.-)\t(.+) %(fetch%)')
    if name then
      table.insert(remotes, {
        name = name,
        url = url,
        address = address.parse(url),
      })
    end
  end

  return remotes
end

--- @async
--- @param name string
--- @param opts? git.Opts
--- @return git.Remote? remote
--- @return git.Error? err
function M.get(name, opts)
  local remotes, err = M.list(opts)
  if not remotes then
    return nil, err
  end

  for _, remote in ipairs(remotes) do
    if remote.name == name then
      return remote
    end
  end

  return nil, cli.error('no_remote', ('no remote named `%s`'):format(name))
end

return M
