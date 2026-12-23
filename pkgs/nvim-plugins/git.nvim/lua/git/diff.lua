--- @brief
--- Public API for comparing the working tree to a commit. Everything here is
--- async: call it from a `vim.async` task.

local cli = require('git.cli')
local codes = require('git.codes')

local M = {}

--- @alias git.diff.Status
--- | 'added'
--- | 'deleted'
--- | 'modified'
--- | 'renamed'
--- | 'type_changed' Example: a file became a symlink.
--- | 'unmerged'
--- | 'untracked' Only listed on request.

--- @class git.diff.File
--- @field path string Relative to the repository root.
--- @field status git.diff.Status
--- @field previous_path? string Where a renamed file used to be.

--- @class git.diff.FilesOpts: git.Opts
--- @field from? string Commit to compare against. Default: `HEAD`.
--- @field paths? string[] Files or directories to look at. Default: everything.
--- @field untracked? boolean Include files git doesn't track, except ignored
---   ones. Default: `false`.

--- @class git.diff.PatchOpts: git.Opts
--- @field from? string Commit to compare against. Default: `HEAD`.
--- @field paths? string[] Files or directories to look at. Include both names
---   of a renamed file. Default: everything.

--- `git diff` leaves untracked files out.
--- @async
--- @param opts git.diff.FilesOpts
--- @return git.diff.File[]? files
--- @return git.Error? err
local function untracked_files(opts)
  -- `git ls-files` would only look below `cwd`.
  local args = {
    'status',
    '--porcelain',
    '--untracked-files=all',
    '--no-renames',
    '-z',
    '--',
  }

  local stdout, err = cli.run(vim.list_extend(args, opts.paths or {}), opts)
  if not stdout then
    return nil, err
  end

  local files = {}
  for entry in vim.gsplit(stdout, '\0', { plain = true, trimempty = true }) do
    local path = entry:match('^%?%? (.+)$')
    if path then
      table.insert(files, { path = path, status = 'untracked' })
    end
  end

  return files
end

--- List the files that differ between a commit and the working tree.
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
    local status = codes[code:sub(1, 1)]
    local previous_path = status == 'renamed' and fields() or nil

    table.insert(files, {
      path = fields(),
      status = status,
      previous_path = previous_path,
    })
  end

  if opts.untracked then
    local untracked, untracked_err = untracked_files(opts)
    if not untracked then
      return nil, untracked_err
    end

    vim.list_extend(files, untracked)
  end

  return files
end

--- Show what changed between a commit and the working tree, as a patch. Leaves
--- untracked files out.
--- @async
--- @param opts? git.diff.PatchOpts
--- @return string? patch Empty when nothing changed.
--- @return git.Error? err
function M.patch(opts)
  opts = opts or {}

  local args = {
    'diff',
    '--no-color',
    '--no-ext-diff',
    '--find-renames',
    opts.from or 'HEAD',
    '--',
  }

  return cli.run(vim.list_extend(args, opts.paths or {}), opts)
end

return M
