local M = {}

--- @class zoxide.Opts
--- @field exe? string The `zoxide` executable: a name on `$PATH` or a path.

--- @class zoxide.Config
--- @field exe string

--- @type zoxide.Config
local defaults = { exe = 'zoxide' }

local state = defaults

--- Resolve and store the configuration. Cheap enough for startup: whether
--- the executable exists is only found out by running it.
--- @param opts? zoxide.Opts
function M.set(opts)
  --- @type zoxide.Config
  local conf = vim.tbl_extend('force', defaults, opts or {})
  vim.validate('exe', conf.exe, 'string')

  state = conf
end

--- The current configuration. Defaults apply until `set` runs.
--- @return zoxide.Config
function M.get()
  return state
end

return M
