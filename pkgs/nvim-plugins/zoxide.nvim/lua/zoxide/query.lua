local driver = require('zoxide.driver')

local M = {}

--- @param patterns string[] At least one.
--- @return zoxide.Match[]? matches
--- @return string? err
function M.run(patterns)
  assert(#patterns > 0, 'zoxide: expected at least one pattern')

  return driver.get().query(patterns)
end

return M
