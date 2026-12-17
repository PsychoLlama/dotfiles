--- @brief
--- What each host's links look like.

local M = {}

--- @class editor.permalink.Target
--- @field commit string
--- @field path string Relative to the repository root.
--- @field lines? [integer, integer] First and last line, in order.

--- @class editor.permalink.Host
--- @field file string Takes the commit, then the path.
--- @field range string Takes the first line, then the last.

--- @type table<string, editor.permalink.Host>
local hosts = {
  ['github.com'] = { file = '/blob/%s/%s', range = '#L%d-L%d' },
  ['gitlab.com'] = { file = '/-/blob/%s/%s', range = '#L%d-%d' },
}

--- @param address git.remote.Address
--- @param target editor.permalink.Target
--- @return string? url `nil` for an unknown host.
function M.url(address, target)
  local host = hosts[address.host]
  if not host then
    return nil
  end

  local url = ('https://%s/%s'):format(address.host, address.path)
    .. host.file:format(target.commit, vim.uri.encode(target.path))

  if not target.lines then
    return url
  end

  local first, last = target.lines[1], target.lines[2]
  if first == last then
    return url .. ('#L%d'):format(first)
  end

  return url .. host.range:format(first, last)
end

return M
