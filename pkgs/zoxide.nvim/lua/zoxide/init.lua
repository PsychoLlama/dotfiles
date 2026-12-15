--- @brief
--- Public API. Everything `:Z` can do is reachable from here. Submodules load
--- on first use, so requiring this module stays cheap.

local M = {}

--- Open the directory best matching `patterns` and make it the window's
--- working directory. Backs `:Z`.
--- @param patterns string[] Search terms, e.g. `{ 'dot', 'nvim' }`.
function M.jump(patterns)
  require('zoxide.jump').run(patterns)
end

return M
