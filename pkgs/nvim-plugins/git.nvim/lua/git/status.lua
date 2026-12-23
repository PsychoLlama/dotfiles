--- @brief
--- Public API for listing uncommitted changes. Everything here is async: call
--- it from a `vim.async` task.

local cli = require('git.cli')
local codes = require('git.codes')

local M = {}

--- @class git.status.File
--- @field path string Relative to the repository root.
--- @field staged? git.diff.Status How the index differs from `HEAD`.
--- @field unstaged? git.diff.Status How the working tree differs from the
---   index. `untracked` and `unmerged` always go here.
--- @field previous_path? string Where a renamed file used to be.

--- @param index string
--- @param worktree string
--- @return git.diff.Status? staged
--- @return git.diff.Status? unstaged
local function parse_codes(index, worktree)
  local code = index .. worktree

  if code == '??' then
    return nil, 'untracked'
  elseif code:find('U') or code == 'AA' or code == 'DD' then
    return nil, 'unmerged'
  end

  return codes[index], codes[worktree]
end

--- List every file in the repository with uncommitted changes, including
--- untracked ones.
--- @async
--- @param opts? git.Opts
--- @return git.status.File[]? files
--- @return git.Error? err
function M.files(opts)
  local stdout, err = cli.run({
    'status',
    '--porcelain',
    '--untracked-files=all',
    '--find-renames',
    '-z',
  }, opts)

  if not stdout then
    return nil, err
  end

  local files = {}
  local fields = vim.gsplit(stdout, '\0', { plain = true, trimempty = true })
  for entry in fields do
    local index, worktree, path = entry:match('^(.)(.) (.+)$')
    local staged, unstaged = parse_codes(index, worktree)
    local renamed = staged == 'renamed' or unstaged == 'renamed'

    table.insert(files, {
      path = path,
      staged = staged,
      unstaged = unstaged,
      previous_path = renamed and fields() or nil,
    })
  end

  return files
end

return M
