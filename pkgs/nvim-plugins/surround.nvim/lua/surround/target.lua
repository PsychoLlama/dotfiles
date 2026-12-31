--- Locates delimiters.

local pairs_ = require('surround.pairs')

local M = {}

local ESC = '\27'

--- The builtin text object covering a target, delimiters included.
--- @param target string
--- @return string? keys `nil` when there isn't one.
function M.textobject(target)
  target = pairs_.canonical(target)

  if target:find('^[][(){}<>t]$') then
    return 'a' .. target
  elseif target:find('^["\'`]$') then
    -- `a"` would take the whitespace beside it.
    return '2i' .. target
  end
end

--- @param target string
--- @return boolean
function M.is_valid(target)
  return M.textobject(target) ~= nil or pairs_.get(target) ~= nil
end

--- Find a delimiter that is the same on both sides. Stays on the line.
--- @param delimiter string
--- @return vim.Range?
local function find_symmetric(delimiter)
  local row, col = unpack(vim.api.nvim_win_get_cursor(0))
  local line = vim.api.nvim_get_current_line()
  local before --- @type integer?
  local index = 0
  local from = 1

  while true do
    local start, stop = line:find(delimiter, from, true)
    if not start or not stop then
      return nil
    end

    index = index + 1
    -- On a delimiter, its position says whether it opens or closes.
    local on_opening = start == col + 1 and index % 2 == 1
    if start > col and not on_opening then
      return before and vim.range(0, row - 1, before - 1, row - 1, stop)
        or nil
    end

    before = start
    from = stop + 1
  end
end

--- Select with a builtin text object, then put everything back.
--- @param keys string
--- @param count integer
--- @return vim.Range?
local function find_textobject(keys, count)
  local view = vim.fn.winsaveview()
  local mode = vim.fn.visualmode()
  local first, last = vim.fn.getpos("'<"), vim.fn.getpos("'>")
  local prefix = count > 1 and tostring(count) or ''

  vim.cmd('noautocmd keepjumps normal! v' .. prefix .. keys)
  local start, stop = vim.fn.getpos('v'), vim.fn.getpos('.')
  vim.cmd('noautocmd normal! ' .. ESC)

  if mode ~= '' then
    vim.fn.setpos('.', first)
    vim.cmd('noautocmd normal! ' .. mode)
    vim.fn.setpos('.', last)
    vim.cmd('noautocmd normal! ' .. ESC)
  else
    vim.cmd('delmarks <>')
  end
  vim.fn.winrestview(view)

  -- Nothing found leaves the selection at one character.
  if vim.deep_equal(start, stop) then
    return nil
  end

  return vim.range.mark(0, start[2], start[3] - 1, stop[2], stop[3] - 1)
end

--- @param target string
--- @param count integer
--- @return vim.Range?
function M.find(target, count)
  local keys = M.textobject(target)
  if keys then
    return find_textobject(keys, count)
  end

  return M.is_valid(target) and find_symmetric(target) or nil
end

--- Measure the delimiters at each end of some text.
--- @param text string
--- @param target string
--- @return string? left `nil` when the text doesn't have them.
--- @return string? right
function M.parse(text, target)
  target = pairs_.canonical(target)
  if target == 't' then
    return require('surround.tag').parse(text)
  end

  local left, right = pairs_.get(target)
  if target == '<' then
    left, right = '<', '>'
  end
  if not left or not right then
    return nil
  end

  left, right = vim.trim(left), vim.trim(right)
  -- Whitespace is a delimiter too.
  if left == '' then
    left, right = target, target
  end
  if
    #text < #left + #right
    or not vim.startswith(text, left)
    or not vim.endswith(text, right)
  then
    return nil
  end

  -- An opening bracket takes the padding with it.
  if target:find('^[[({<]$') then
    local inner = text:sub(#left + 1, -#right - 1)
    left = left .. inner:match('^%s*')
    right = inner:sub(#left):match('%s*$') .. right
  end

  return left, right
end

return M
