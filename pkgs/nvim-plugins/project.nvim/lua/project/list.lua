local config = require('project.config')

local M = {}

--- @class project.Project
--- @field name string
--- @field owner string
--- @field path string Absolute path.
--- @field modified integer When an entry was last added to or removed from the
---   directory, in seconds since the epoch.

--- Visible directories directly inside another. Follows symlinks.
--- @param parent string
--- @return { name: string, path: string, modified: integer }[]
local function directories(parent)
  local found = {}

  for name in vim.fs.dir(parent) do
    local path = vim.fs.joinpath(parent, name)
    local stat = not vim.startswith(name, '.') and vim.uv.fs_stat(path)

    if stat and stat.type == 'directory' then
      table.insert(found, {
        name = name,
        path = path,
        modified = stat.mtime.sec,
      })
    end
  end

  return found
end

--- Find every project, last modified first.
--- @return project.Project[]? projects
--- @return string? err
function M.run()
  local conf = config.get()
  if not conf then
    return nil, 'project.nvim: call `setup()` first'
  end

  -- `vim.fs.dir` treats an unreadable directory as empty.
  local _, err = vim.uv.fs_scandir(conf.root)
  if err then
    return nil, 'project.nvim: ' .. err
  end

  local projects = {} --- @type project.Project[]

  for _, owner in ipairs(directories(conf.root)) do
    for _, project in ipairs(directories(owner.path)) do
      table.insert(projects, {
        name = project.name,
        owner = owner.name,
        path = project.path,
        modified = project.modified,
      })
    end
  end

  table.sort(projects, function(a, b)
    if a.modified ~= b.modified then
      return a.modified > b.modified
    end

    return a.path < b.path
  end)

  return projects
end

return M
