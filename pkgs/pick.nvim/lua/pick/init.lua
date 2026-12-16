--- @brief
--- Public API. Submodules load on first use, so requiring this is cheap.

--- @class pick
--- @field actions pick.Actions
--- @field format pick.Format
--- @field groups pick.Groups
--- @field pickers pick.Pickers
--- @field previews pick.Previews
local M = {}

local SUBMODULES = {
  actions = true,
  format = true,
  groups = true,
  pickers = true,
  previews = true,
}

--- Change the settings every picker shares. Optional.
--- @param opts? pick.Config
function M.setup(opts)
  require('pick.config').set(opts)
end

--- Start a picker without a window.
--- @generic T
--- @param picker pick.Picker<T>
--- @param opts? pick.Opts
--- @return pick.Session<T>
function M.start(picker, opts)
  return require('pick.session').start(picker, opts)
end

--- Start a picker and show it.
--- @generic T
--- @param picker pick.Picker<T>
--- @param opts? pick.Opts
--- @return pick.Session<T>
function M.open(picker, opts)
  local session = M.start(picker, opts)
  require('pick.ui').open(session)

  return session
end

return setmetatable(M, {
  __index = function(_, name)
    if SUBMODULES[name] then
      M[name] = require('pick.' .. name)
      return M[name]
    end
  end,
})
