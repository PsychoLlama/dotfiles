--- @brief
--- Where each window goes. Sizes exclude borders.

local M = {}

--- Rows or columns taken by a border on both sides.
local BORDER = 2

--- @class pick.ui.Area
--- @field row integer
--- @field col integer
--- @field width integer
--- @field height integer

--- @class pick.ui.Layout
--- @field results pick.ui.Area
--- @field prompt pick.ui.Area

--- Fill the screen, with the prompt at the bottom.
--- @param columns integer
--- @param lines integer
--- @return pick.ui.Layout
function M.compute(columns, lines)
  local width = math.max(1, columns - BORDER)
  local prompt_height = 1
  local results_height = math.max(1, lines - prompt_height - BORDER - BORDER)

  return {
    results = { row = 0, col = 0, width = width, height = results_height },
    prompt = {
      row = results_height + BORDER,
      col = 0,
      width = width,
      height = prompt_height,
    },
  }
end

return M
