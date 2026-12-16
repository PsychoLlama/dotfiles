--- @brief
--- Where each window goes. Sizes exclude borders.

local M = {}

--- Rows or columns taken by a border on both sides.
local BORDER = 2

--- The preview needs at least this many lines on screen.
local MIN_PREVIEW_LINES = 40

--- @class picker.ui.Area
--- @field row integer
--- @field col integer
--- @field width integer
--- @field height integer

--- @class picker.ui.Layout
--- @field preview? picker.ui.Area Absent when there is no room.
--- @field results picker.ui.Area
--- @field prompt picker.ui.Area

--- Fill the screen, with the prompt at the bottom and the preview on top.
--- @param columns integer
--- @param lines integer
--- @param has_preview boolean
--- @return picker.ui.Layout
function M.compute(columns, lines, has_preview)
  local layout = {}
  local row = 0

  local function place(name, height)
    layout[name] = {
      row = row,
      col = 0,
      width = math.max(1, columns - BORDER),
      height = height,
    }

    row = row + height + BORDER
  end

  local prompt_height = 1
  local remaining = lines - prompt_height - BORDER

  if has_preview and lines >= MIN_PREVIEW_LINES then
    local preview_height = math.floor(remaining / 2) - BORDER
    place('preview', preview_height)
    remaining = remaining - preview_height - BORDER
  end

  place('results', math.max(1, remaining - BORDER))
  place('prompt', prompt_height)

  return layout
end

return M
