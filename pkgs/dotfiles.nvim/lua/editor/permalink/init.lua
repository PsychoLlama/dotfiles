--- @brief
--- Copies links to code, pinned to a commit.

local M = {}

--- Pick the remote to link to: `origin`, or the only one there is.
--- @param remotes git.Remote[]
--- @return git.Remote? remote
--- @return string? err
local function pick_remote(remotes)
  for _, remote in ipairs(remotes) do
    if remote.name == 'origin' then
      return remote
    end
  end

  if #remotes == 1 then
    return remotes[1]
  end

  return nil,
    #remotes == 0 and 'This repository has no remotes.'
      or 'None of the remotes are named `origin`.'
end

--- Link to a file as of the newest commit the remote has.
--- @async
--- @param file string
--- @param lines? [integer, integer] First and last line, in order.
--- @return string? url
--- @return string? err
function M.url(file, lines)
  local path = vim.uv.fs_realpath(file)
  local root = path and vim.fs.root(path, '.git')
  if not path or not root then
    return nil, 'Not a file in a git repository.'
  end

  local git_remote = require('git.remote')

  local remotes, list_err = git_remote.list({ cwd = root })
  if not remotes then
    return nil, assert(list_err).message
  end

  local remote, pick_err = pick_remote(remotes)
  if not remote then
    return nil, pick_err
  end

  local commit, commit_err =
    git_remote.published_commit(remote.name, { cwd = root })
  if not commit then
    return nil, assert(commit_err).message
  end

  local url = remote.address
    and require('editor.permalink.hosts').url(remote.address, {
      commit = commit,
      path = assert(vim.fs.relpath(root, path)),
      lines = lines,
    })

  if not url then
    return nil, ("Don't know how to link to `%s`."):format(remote.url)
  end

  return url
end

--- Copy a link to the current file, or to the selected lines in visual mode.
function M.copy()
  local file = vim.api.nvim_buf_get_name(0)
  local lines --- @type [integer, integer]?
  if vim.fn.mode() ~= 'n' then
    lines = { vim.fn.line('v'), vim.fn.line('.') }
    table.sort(lines)
  end

  --- @async
  local function run()
    local url, err = M.url(file, lines)
    if not url then
      vim.notify(assert(err), vim.log.levels.WARN)
      return
    end

    vim.fn.setreg('+', url)
    vim.notify(url)
  end

  vim.async.run(run):raise_on_error()
end

return M
