--- @brief
--- Public API for remotes. Submodules load on first use, so requiring this
--- module stays cheap. Everything that runs `git` is async: call it from a
--- `vim.async` task.

local M = {}

--- List every remote that has a URL.
--- @async
--- @param opts? git.Opts
--- @return git.Remote[]? remotes
--- @return git.Error? err
function M.list(opts)
  return require('git.remote.remotes').list(opts)
end

--- Find a remote by name.
--- @async
--- @param name string
--- @param opts? git.Opts
--- @return git.Remote? remote
--- @return git.Error? err
function M.get(name, opts)
  return require('git.remote.remotes').get(name, opts)
end

--- Find the newest commit on the current branch that a remote has, going by the
--- last fetch or push.
--- @async
--- @param name string Name of the remote.
--- @param opts? git.Opts
--- @return string? commit
--- @return git.Error? err
function M.published_commit(name, opts)
  return require('git.remote.commits').published(name, opts)
end

return M
