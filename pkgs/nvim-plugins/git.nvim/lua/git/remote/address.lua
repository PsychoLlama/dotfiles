local M = {}

--- @class git.remote.Address
--- @field protocol string Example: `ssh` or `https`.
--- @field host string Lowercase, without a user or port.
--- @field path string URI-encoded. Excludes `.git`. Example: `owner/name`.

--- Parse a remote's URL. Understands `scheme://host/path` and `host:path`.
--- @param url string
--- @return git.remote.Address? address `nil` for a local path.
function M.parse(url)
  -- `host:path` is git's own shorthand for SSH.
  if not url:find('://', 1, true) then
    local host, path = url:match('^([^/:]+):(.+)$')
    if not host then
      return nil
    end

    url = ('ssh://%s/%s'):format(host, vim.uri.encode(path))
  end

  local uri = vim.uri.parse(url)
  if not uri or not uri.host or uri.host == '' then
    return nil
  end

  return {
    protocol = uri.scheme,
    host = uri.host,
    path = uri.path:gsub('^/+', ''):gsub('/+$', ''):gsub('%.git$', ''),
  }
end

return M
