local M = {}

--- @class mdv.Opts
--- @field origin? string Where the preview page is hosted. Nothing else may
---   read the document. Default: `https://markdown.psychollama.io`.

--- @class mdv.Config
--- @field origin string Without a trailing slash.

--- @type mdv.Config
local defaults = { origin = 'https://markdown.psychollama.io' }

local state = defaults

--- @param opts? mdv.Opts
function M.set(opts)
  --- @type mdv.Config
  local conf = vim.tbl_extend('force', defaults, opts or {})
  vim.validate('origin', conf.origin, 'string')

  state = { origin = (conf.origin:gsub('/+$', '')) }
end

--- The current configuration. Defaults apply until `set` runs.
--- @return mdv.Config
function M.get()
  return state
end

return M
