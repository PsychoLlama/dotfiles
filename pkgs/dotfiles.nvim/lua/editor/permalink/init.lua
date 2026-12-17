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

--- @class editor.permalink.Link
--- @field url string
--- @field outdated boolean The file on disk has changed since that commit.

--- Link to a file as of the newest commit the remote has.
--- @async
--- @param file string
--- @param lines? [integer, integer] First and last line, in order.
--- @return editor.permalink.Link? link
--- @return string? err
function M.create(file, lines)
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

  local relative_path = assert(vim.fs.relpath(root, path))
  local url = remote.address
    and require('editor.permalink.hosts').url(remote.address, {
      commit = commit,
      path = relative_path,
      lines = lines,
    })

  if not url then
    return nil, ("Don't know how to link to `%s`."):format(remote.url)
  end

  local changes, diff_err = require('git.diff').files({
    cwd = root,
    from = commit,
    paths = { relative_path },
    untracked = true,
  })
  if not changes then
    return nil, assert(diff_err).message
  end

  return { url = url, outdated = #changes > 0 }
end

--- Copy a link to the current file, or to the selected lines in visual mode.
--- Warns when the buffer isn't what the link shows.
function M.copy()
  local file = vim.api.nvim_buf_get_name(0)
  local modified = vim.bo.modified
  local lines --- @type [integer, integer]?
  if vim.fn.mode() ~= 'n' then
    lines = { vim.fn.line('v'), vim.fn.line('.') }
    table.sort(lines)
  end

  --- @async
  local function run()
    local link, err = M.create(file, lines)
    if not link then
      vim.notify(assert(err), vim.log.levels.WARN)
      return
    end

    vim.fn.setreg('+', link.url)

    if modified or link.outdated then
      vim.notify(
        link.url .. '\nThis file has changed since that commit.',
        vim.log.levels.WARN
      )
    else
      vim.notify(link.url)
    end
  end

  vim.async.run(run):raise_on_error()
end

return M
