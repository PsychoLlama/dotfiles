local cli = require('git.cli')

local M = {}

--- @async
--- @param name string
--- @param opts? git.Opts
--- @return string? commit
--- @return git.Error? err
function M.published(name, opts)
  local stdout, err = cli.run({
    'rev-list',
    '--first-parent',
    '--no-commit-header',
    '--format=%H %P',
    'HEAD',
    '--not',
    '--remotes=' .. name,
  }, opts)

  if not stdout then
    return nil, err
  end

  if stdout == '' then
    local head, head_err = cli.run({ 'rev-parse', 'HEAD' }, opts)
    return head and vim.trim(head), head_err
  end

  -- Lists unpublished commits and their parents, newest first. The oldest one
  -- builds on what's published, or on nothing.
  local commit = stdout:match('%x+ (%x+)[^\n]*\n$')
  if not commit then
    return nil,
      cli.error(
        'not_published',
        ('`%s` has none of the commits on this branch'):format(name)
      )
  end

  return commit
end

return M
