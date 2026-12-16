--- @brief
--- Public API. Submodules load on first use, so requiring this is cheap.

local M = {}

M.pickers = require('pick.pickers')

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

return M
