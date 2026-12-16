--- @brief
--- Public API. Submodules load on first use, so requiring this is cheap.

--- @class picker
--- @field actions picker.Actions
--- @field format picker.Format
--- @field groups picker.Groups
--- @field pickers picker.Pickers
--- @field previews picker.Previews
local M = {}

local SUBMODULES = {
  actions = true,
  format = true,
  groups = true,
  pickers = true,
  previews = true,
}

--- Change the settings every picker shares. Optional.
--- @param opts? picker.Config
function M.setup(opts)
  require('picker.config').set(opts)
end

--- Start a picker without a window.
--- @generic T
--- @param picker picker.Picker<T>
--- @param opts? picker.Opts
--- @return picker.Session<T>
function M.start(picker, opts)
  return require('picker.session').start(picker, opts)
end

--- Start a picker and show it.
--- @generic T
--- @param picker picker.Picker<T>
--- @param opts? picker.Opts
--- @return picker.Session<T>
function M.open(picker, opts)
  local session = M.start(picker, opts)
  require('picker.ui').open(session)

  return session
end

return setmetatable(M, {
  __index = function(_, name)
    if SUBMODULES[name] then
      M[name] = require('picker.' .. name)
      return M[name]
    end
  end,
})
