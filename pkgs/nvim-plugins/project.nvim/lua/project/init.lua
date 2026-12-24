--- @brief
--- Public API. Submodules load on first use, so requiring this module stays
--- cheap.

local M = {}

--- Say where projects live. Does no I/O, so it is safe to call at startup.
--- @param opts project.Opts
function M.setup(opts)
  require('project.config').set(opts)
end

--- Find every project, last modified first. Always reads the disk.
--- @return project.Project[]? projects
--- @return string? err Why the lookup failed, when `projects` is `nil`.
function M.list()
  return require('project.list').run()
end

--- Open a directory and make it the window's working directory.
--- @param path string
function M.open(path)
  require('project.open').run(path)
end

return M
