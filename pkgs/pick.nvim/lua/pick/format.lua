--- @brief
--- Ready-made `format` functions for pickers.

--- @class pick.Format
local M = {}

--- Put the file name first and dim the directory.
--- @param text string
--- @return pick.Segment[]
function M.path(text)
  local directory, name = text:match('^(.*/)([^/]+/?)$')

  if not directory then
    return { { text = text, offset = 0 } }
  end

  return {
    { text = name, offset = #directory },
    { text = '  ' },
    { text = directory, offset = 0, hl = 'PickDirectory' },
  }
end

return M
