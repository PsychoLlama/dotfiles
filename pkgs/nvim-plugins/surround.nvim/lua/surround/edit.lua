--- Changes the text at the edges of a range, leaving the middle untouched so
--- extmarks inside it survive.

local target_ = require('surround.target')

local M = {}

--- @alias surround.Position [integer, integer] Zero-based row and column.

--- @class surround.Edges
--- @field buf integer
--- @field left [surround.Position, surround.Position] Text to replace before.
--- @field right [surround.Position, surround.Position] Text to replace after.

--- @param buf integer
--- @param row integer
--- @return string
local function get_line(buf, row)
  return vim.api.nvim_buf_get_lines(buf, row, row + 1, true)[1]
end

--- @param line string
--- @return string
local function indent_of(line)
  return line:match('^%s*')
end

--- @param buf integer
--- @param span [surround.Position, surround.Position]
--- @param lines string[]
local function set_text(buf, span, lines)
  local from, to = span[1], span[2]
  vim.api.nvim_buf_set_text(buf, from[1], from[2], to[1], to[2], lines)
end

--- @param range surround.Range
--- @return integer buf
--- @return surround.Position start
--- @return surround.Position stop Never past the end of a line.
local function unpack_range(range)
  local buf = range.buf or 0
  local start = { range.start_row, range.start_col }
  local stop = { range.end_row, range.end_col }

  if stop[2] == 0 and stop[1] > start[1] then
    stop = { stop[1] - 1, #get_line(buf, stop[1] - 1) }
  end

  return buf, start, stop
end

--- Move a position along some text.
--- @param position surround.Position
--- @param text string
--- @return surround.Position
local function advance(position, text)
  local lines = vim.split(text, '\n')
  local last = #lines[#lines]
  if #lines == 1 then
    return { position[1], position[2] + last }
  end

  return { position[1] + #lines - 1, last }
end

--- @param buf integer
--- @return string
local function indent_unit(buf)
  if not vim.bo[buf].expandtab then
    return '\t'
  end

  local width = vim.bo[buf].shiftwidth
  return (' '):rep(width > 0 and width or vim.bo[buf].tabstop)
end

--- @param a string
--- @param b string
--- @return string
local function common_prefix(a, b)
  local length = 0
  while
    length < math.min(#a, #b) and a:byte(length + 1) == b:byte(length + 1)
  do
    length = length + 1
  end

  return a:sub(1, length)
end

--- Put the delimiters on their own lines, with the text between them indented
--- relative to the line they start on.
--- @param edges surround.Edges
--- @param left string
--- @param right string
--- @param indent boolean
--- @return surround.Position start Where the left delimiter went.
local function apply_own_lines(edges, left, right, indent)
  local buf = edges.buf
  local start, first = unpack(edges.left)
  local last, stop = unpack(edges.right)
  local base = indent_of(get_line(buf, start[1]))
  local inner = base .. (indent and indent_unit(buf) or '')

  -- The first line may share its row with the delimiter, and its indent.
  local shared = first[1] == start[1] and base
    or indent_of(get_line(buf, first[1]))
  local first_indent = shared
  for row = first[1] + 1, last[1] do
    local line = get_line(buf, row)
    if line:find('%S') then
      shared = common_prefix(shared, indent_of(line))
    end
  end

  set_text(buf, { last, stop }, { '', base .. vim.trim(right) })
  for row = last[1], first[1] + 1, -1 do
    if get_line(buf, row):find('%S') then
      set_text(buf, { { row, 0 }, { row, #shared } }, { inner })
    end
  end
  set_text(buf, { start, first }, {
    vim.trim(left),
    inner .. first_indent:sub(#shared + 1),
  })

  return start
end

--- @param edges surround.Edges
--- @param left string
--- @param right string
--- @param opts? surround.Opts
local function apply(edges, left, right, opts)
  opts = opts or {}
  if opts.own_lines then
    apply_own_lines(edges, left, right, opts.indent ~= false)
    return
  end

  -- Last first, so the earlier positions stay valid.
  set_text(edges.buf, edges.right, vim.split(right, '\n'))
  set_text(edges.buf, edges.left, vim.split(left, '\n'))
end

--- Read a range and shrink it past the whitespace at each end.
--- @param buf integer
--- @param start surround.Position
--- @param stop surround.Position
--- @return surround.Position start
--- @return surround.Position stop
local function trim(buf, start, stop)
  local lines =
    vim.api.nvim_buf_get_text(buf, start[1], start[2], stop[1], stop[2])
  local text = table.concat(lines, '\n')
  local leading = text:match('^%s*')
  local kept = vim.trim(text)

  start = advance(start, leading)
  return start, advance(start, kept)
end

--- @param range surround.Range
--- @param left string
--- @param right string
--- @param opts? surround.Opts
function M.add(range, left, right, opts)
  local buf, start, stop = unpack_range(range)
  if opts and opts.own_lines then
    start, stop = trim(buf, start, stop)
  end

  apply({
    buf = buf,
    left = { start, start },
    right = { stop, stop },
  }, left, right, opts)
end

--- @param range surround.Range
--- @return string
function M.text(range)
  local buf, start, stop = unpack_range(range)
  local lines =
    vim.api.nvim_buf_get_text(buf, start[1], start[2], stop[1], stop[2])

  return table.concat(lines, '\n')
end

--- @param range surround.Range
--- @param target string
--- @param left string
--- @param right string
--- @param opts? surround.Opts
function M.replace(range, target, left, right, opts)
  local text = M.text(range)
  local old_left, old_right = target_.parse(text, target)
  if not old_left or not old_right then
    error(('surround.nvim: range is not inside %q'):format(target), 0)
  end

  local buf, start, stop = unpack_range(range)
  local first = advance(start, old_left)
  local last = advance(start, text:sub(1, -#old_right - 1))
  if opts and opts.own_lines then
    first, last = trim(buf, first, last)
  end

  apply({
    buf = buf,
    left = { start, first },
    right = { last, stop },
  }, left, right, opts)
end

return M
