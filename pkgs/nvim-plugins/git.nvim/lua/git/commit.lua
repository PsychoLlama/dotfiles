--- @brief
--- Public API for inspecting commits. Everything here is async: call it from a
--- `vim.async` task.

local cli = require('git.cli')

local M = {}

--- @class git.commit.ShowOpts: git.Opts
--- @field path? string Only show changes to this file or directory. Default:
---   everything.

--- Describe a commit: its message, a summary of the changed files, and the
--- patch.
--- @async
--- @param revision string
--- @param opts? git.commit.ShowOpts
--- @return string? text Empty when the commit didn't touch `path`.
--- @return git.Error? err
function M.show(revision, opts)
  opts = opts or {}

  local args = {
    'show',
    '--no-color',
    '--no-ext-diff',
    '--stat',
    '--patch',
  }

  if opts.path then
    -- Without `--follow`, a renamed file looks new.
    vim.list_extend(args, { '--follow', revision, '--', opts.path })
  else
    vim.list_extend(args, { revision, '--' })
  end

  return cli.run(args, opts)
end

return M
