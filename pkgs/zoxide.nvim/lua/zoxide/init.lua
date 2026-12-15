--- @brief
--- Public API. Everything `:Z` can do is reachable from here. Submodules load
--- on first use, so requiring this module stays cheap.

local M = {}

--- Jump to the directory best matching `patterns`. Backs `:Z`.
--- @param patterns string[] Search terms, e.g. `{ 'dot', 'nvim' }`.
function M.jump(patterns)
  require('zoxide.jump').run(patterns)
end

return M
