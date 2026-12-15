--- @brief
--- The seam between the plugin and the directory database. Everything goes
--- through the active driver, so tests can swap in a fake.

local M = {}

--- @class zoxide.Driver
--- Find directories matching every pattern, best match first. An empty list
--- means nothing matched; `nil` plus an error means the lookup failed.
--- @field query fun(patterns: string[]): string[]?, string?

--- @type zoxide.Driver?
local active

--- The active driver. Defaults to the `zoxide` executable.
--- @return zoxide.Driver
function M.get()
  return active or require('zoxide.cli')
end

--- Replace the active driver. Pass `nil` to restore the default.
--- @param driver zoxide.Driver?
function M.set(driver)
  active = driver
end

return M
