--- @brief
--- Adapters for `expr` mappings. Each returns the keys for an operator, so
--- counts, `.`, macros and multiple cursors work as they do for builtin ones.

local edit = require('surround.edit')
local prompt = require('surround.prompt')
local target_ = require('surround.target')

local M = {}

local ESC = '\27'

--- What the custom text object looks for.
local selecting = ''

--- @param message string
local function warn(message)
  vim.notify('surround.nvim: ' .. message, vim.log.levels.WARN)
end

--- @param motion 'char' | 'line' | 'block'
--- @return vim.Range? range What the motion covered. `nil` if nothing.
local function motion_range(motion)
  local start = vim.api.nvim_buf_get_mark(0, '[')
  local stop = vim.api.nvim_buf_get_mark(0, ']')
  if motion == 'line' then
    return vim.range(0, start[1] - 1, 0, stop[1], 0)
  end

  if stop[1] < start[1] or stop[1] == start[1] and stop[2] < start[2] then
    return nil
  end

  return vim.range.mark(0, start[1], start[2], stop[1], stop[2])
end

--- @param range vim.Range
local function cursor_to_start(range)
  local line = vim.api.nvim_buf_get_lines(
    0,
    range.start_row,
    range.start_row + 1,
    true
  )[1]
  local col = math.max(range.start_col, #line:match('^%s*'))
  vim.api.nvim_win_set_cursor(0, { range.start_row + 1, col })
end

--- @param own_lines boolean
--- @param indent_lines boolean Whether to indent when whole lines are covered.
--- @return string keys
local function add(own_lines, indent_lines)
  local builder --- @type surround.Builder?

  vim.o.operatorfunc = function(motion)
    if not builder then
      local key = prompt.key()
      builder = key and prompt.builder(key)
    end
    if not builder then
      return
    end

    if motion == 'block' then
      warn('blockwise selections are not supported')
      return
    end

    local range = motion_range(motion)
    if not range then
      return
    end

    local left, right = builder('')
    local linewise = motion == 'line'
    edit.add(range, left, right, {
      own_lines = own_lines or linewise,
      indent = not linewise or indent_lines,
    })
    cursor_to_start(range)
  end

  return 'g@'
end

--- What `over` covered.
--- @param target string
--- @return vim.Range? range `nil` if the target wasn't found.
local function target_range(target)
  local range = motion_range('char')

  return range and target_.parse(edit.text(range), target) and range or nil
end

--- Keys that run the operator over a target.
--- @param target string
--- @return string
local function over(target)
  local keys = target_.textobject(target)
  if keys then
    return 'g@' .. keys
  end

  selecting = target
  return "g@<cmd>lua require('surround.operator').select()<cr>"
end

--- Select the last target that has no builtin text object. Selects nothing if
--- there isn't one here.
function M.select()
  local range = target_.find(selecting, 1)
  if not range then
    return
  end

  local start_row, start_col, end_row, end_col = range:to_mark()
  vim.api.nvim_win_set_cursor(0, { start_row, start_col })
  vim.cmd('normal! v')
  vim.api.nvim_win_set_cursor(0, { end_row, end_col })
end

--- Surround what a motion covers. Reads the delimiter after the motion.
--- @param opts? { own_lines?: boolean } Covering whole lines implies
---   `own_lines`.
--- @return string keys
function M.add(opts)
  return add(opts ~= nil and opts.own_lines or false, true)
end

--- Surround the line, without its indent.
--- @param opts? { own_lines?: boolean }
--- @return string keys
function M.add_line(opts)
  local keys = M.add(opts)
  local count = vim.v.count1

  return count == 1 and keys .. 'il' or '^' .. count .. keys .. 'g_'
end

--- Surround the selection.
--- @param opts? { flip?: boolean } `flip` gives characters lines of their own,
---   and leaves whole lines unindented.
--- @return string keys
function M.visual(opts)
  local flip = opts ~= nil and opts.flip or false

  return add(flip, not flip)
end

--- Remove delimiters. Reads which.
--- @return string keys
function M.delete()
  local target = prompt.key()
  if not target or not target_.is_valid(target) then
    return ESC
  end

  vim.o.operatorfunc = function()
    local range = target_range(target)
    if range then
      edit.replace(range, target, '', '')
      cursor_to_start(range)
    end
  end

  return over(target)
end

--- Swap delimiters. Reads the current ones, then the new ones.
--- @param opts? { own_lines?: boolean }
--- @return string keys
function M.replace(opts)
  local target = prompt.key()
  local key = target and prompt.key()
  if not target or not key or not target_.is_valid(target) then
    return ESC
  end

  local builder --- @type surround.Builder?

  vim.o.operatorfunc = function()
    local range = target_range(target)
    if not range then
      return
    end

    builder = builder or prompt.builder(key)
    if not builder then
      return
    end

    local attributes = ''
    if target == 't' then
      attributes = require('surround.tag').attributes(edit.text(range))
    end

    local left, right = builder(attributes)
    edit.replace(range, target, left, right, opts)
    cursor_to_start(range)
  end

  return over(target)
end

return M
