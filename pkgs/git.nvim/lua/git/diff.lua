--- @brief
--- Public API for comparing the working tree to a commit. Everything here is
--- async: call it from a `vim.async` task.

local cli = require('git.cli')

local M = {}

--- @alias git.diff.Status
--- | 'added'
--- | 'deleted'
--- | 'modified'
--- | 'renamed'
--- | 'type_changed' Example: a file became a symlink.
--- | 'unmerged'

--- @class git.diff.File
--- @field path string Relative to the repository root.
--- @field status git.diff.Status
--- @field previous_path? string Where a renamed file used to be.

--- @class git.diff.FilesOpts: git.Opts
--- @field from? string Commit to compare against. Default: `HEAD`.
--- @field paths? string[] Files or directories to look at. Default: everything.

--- @type table<string, git.diff.Status>
local STATUSES = {
  A = 'added',
  D = 'deleted',
  M = 'modified',
  R = 'renamed',
  T = 'type_changed',
  U = 'unmerged',
}

--- List the tracked files that differ between a commit and the working tree.
--- @async
--- @param opts? git.diff.FilesOpts
--- @return git.diff.File[]? files
--- @return git.Error? err
function M.files(opts)
  opts = opts or {}

  local args = {
    'diff',
    '--name-status',
    '--find-renames',
    '--no-relative',
    '-z',
    opts.from or 'HEAD',
    '--',
  }

  local stdout, err = cli.run(vim.list_extend(args, opts.paths or {}), opts)
  if not stdout then
    return nil, err
  end

  local files = {}
  local fields = vim.gsplit(stdout, '\0', { plain = true, trimempty = true })
  for code in fields do
    -- Renames end in a similarity score, and list the old path first.
    local status = STATUSES[code:sub(1, 1)]
    local previous_path = status == 'renamed' and fields() or nil

    table.insert(files, {
      path = fields(),
      status = status,
      previous_path = previous_path,
    })
  end

  return files
end

return M
