--- @brief
--- Turns a candidate into a line of text and its highlights.

local M = {}

--- @class picker.ui.Highlight
--- @field group string
--- @field first integer Byte offset, from zero.
--- @field last integer Exclusive.

--- @param row picker.Row
--- @param format? fun(text: string): picker.Segment[]
--- @return string line
--- @return picker.ui.Highlight[] highlights
function M.render(row, format)
  local segments = format and format(row.text)
    or { { text = row.text, offset = 0 } }

  local highlights = {}
  local pieces = {}
  local column = 0

  for _, segment in ipairs(segments) do
    local size = #segment.text

    if segment.hl then
      table.insert(
        highlights,
        { group = segment.hl, first = column, last = column + size }
      )
    end

    for _, match in ipairs(segment.offset and row.matches or {}) do
      local first = math.max(0, match.first - segment.offset)
      local last = math.min(size, match.last - segment.offset)

      if first < last then
        table.insert(highlights, {
          group = 'PickerMatch',
          first = column + first,
          last = column + last,
        })
      end
    end

    table.insert(pieces, segment.text)
    column = column + size
  end

  -- Buffer lines can't hold a line break. File names can.
  local line = table.concat(pieces):gsub('\n', ' ')
  return line, highlights
end

return M
