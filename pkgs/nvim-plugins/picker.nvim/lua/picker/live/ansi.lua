--- @brief
--- Reads terminal colors. Search tools use them to mark what matched.

local M = {}

--- Remove escape sequences, and find the text that was colored.
--- @param text string
--- @return string plain
--- @return picker.Range[] colored
function M.parse(text)
  local pieces, ranges = {}, {}
  local position, length = 1, 0
  local color_start --- @type integer?

  while true do
    local first, last, codes = text:find('\27%[([%d;]*)m', position)
    local piece = text:sub(position, (first or 0) - 1)
    table.insert(pieces, piece)
    length = length + #piece

    local is_reset = not first or codes == '' or codes == '0'
    if is_reset and color_start then
      if length > color_start then
        table.insert(ranges, { first = color_start, last = length })
      end

      color_start = nil
    elseif not is_reset then
      color_start = color_start or length
    end

    if not first then
      break
    end

    position = last + 1
  end

  return table.concat(pieces), ranges
end

return M
