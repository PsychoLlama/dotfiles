--- @brief
--- Turns a candidate into a line of text and its highlights.

local M = {}

--- @class pick.ui.Highlight
--- @field group string
--- @field first integer Byte offset, from zero.
--- @field last integer Exclusive.

--- @param row pick.Row
--- @param format? fun(text: string): pick.Segment[]
--- @return string line
--- @return pick.ui.Highlight[] highlights
function M.render(row, format)
  local segments = format and format(row.text)
    or { { text = row.text, offset = 0 } }

  local characters = vim.str_utf_pos(row.text)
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

    for _, position in ipairs(segment.offset and row.positions or {}) do
      local start = characters[position + 1]
      local stop = characters[position + 2] or #row.text + 1
      local first = start and start - 1 - segment.offset

      if first and first >= 0 and first < size then
        table.insert(highlights, {
          group = 'PickMatch',
          first = column + first,
          last = column + first + stop - start,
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
