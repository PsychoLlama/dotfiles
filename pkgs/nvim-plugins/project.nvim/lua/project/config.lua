local M = {}

--- @class project.Opts
--- @field root string Directory holding projects, as `<owner>/<name>`.

--- @class project.Config
--- @field root string Absolute path.

--- @type project.Config?
local state

--- @param opts project.Opts
function M.set(opts)
  vim.validate('root', opts.root, 'string')

  state = { root = vim.fs.abspath(vim.fs.normalize(opts.root)) }
end

--- The current configuration, or `nil` until `set` runs.
--- @return project.Config?
function M.get()
  return state
end

--- Forget the configuration.
function M.reset()
  state = nil
end

return M
