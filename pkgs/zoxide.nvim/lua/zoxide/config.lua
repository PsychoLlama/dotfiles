local M = {}

--- @class zoxide.Opts
--- @field exe? string The `zoxide` executable: a name on `$PATH` or a path.

--- @class zoxide.Config
--- @field exe string

--- @type zoxide.Config
local defaults = { exe = 'zoxide' }

local state = defaults

--- Resolve and store the configuration. Warns when the executable can't be
--- found, so a broken install surfaces here and not on every lookup.
--- @param opts? zoxide.Opts
function M.set(opts)
  --- @type zoxide.Config
  local conf = vim.tbl_extend('force', defaults, opts or {})
  vim.validate('exe', conf.exe, 'string')

  if vim.fn.executable(conf.exe) ~= 1 then
    vim.notify(
      ('zoxide.nvim: `%s` is not executable'):format(conf.exe),
      vim.log.levels.WARN
    )
  end

  state = conf
end

--- The current configuration. Defaults apply until `set` runs.
--- @return zoxide.Config
function M.get()
  return state
end

return M
