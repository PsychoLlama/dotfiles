local M = {}

--- @class mdr.Opts
--- @field origin? string Where the preview page is hosted. Nothing else may
---   read the document. Default: `https://markdown.psychollama.io`.

--- @class mdr.Config
--- @field origin string Without a trailing slash.

--- @type mdr.Config
local defaults = { origin = 'https://markdown.psychollama.io' }

local state = defaults

--- @param opts? mdr.Opts
function M.set(opts)
  --- @type mdr.Config
  local conf = vim.tbl_extend('force', defaults, opts or {})
  vim.validate('origin', conf.origin, 'string')

  state = { origin = (conf.origin:gsub('/+$', '')) }
end

--- The current configuration. Defaults apply until `set` runs.
--- @return mdr.Config
function M.get()
  return state
end

return M
