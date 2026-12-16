--- @brief
--- Shows the preview of the selected item. Moving on cancels it.

local window = require('picker.ui.window')

local NAMESPACE = vim.api.nvim_create_namespace('picker.preview')

--- @class picker.ui.Preview
--- @field private window integer
--- @field private buffer integer
--- @field private shown? string Candidate being previewed.
--- @field private task? vim.async.Task
local Preview = {}
Preview.__index = Preview

local M = {}

--- @param area picker.ui.Area
--- @return picker.ui.Preview
function M.open(area)
  local win, buffer = window.open({
    area = area,
    title = 'preview',
    enter = false,
  })

  return setmetatable({ window = win, buffer = buffer }, Preview)
end

--- Show the selected item, if it isn't already.
--- @param session picker.Session
function Preview:render(session)
  local row = session.page.rows[session.cursor]
  local candidate = row and row.text

  if candidate == self.shown then
    return
  end

  self.shown = candidate
  self:cancel()

  --- @async
  local function load()
    self:show(session:preview() or { lines = {} })
  end

  self.task = vim.async.run(load)
  self.task:on_complete(function(err)
    -- Cancelling is also an error.
    if err and self.shown == candidate and not session.closed then
      self:show({ lines = vim.split(tostring(err), '\n') })
    end
  end)
end

--- @private
--- @param preview picker.Preview
function Preview:show(preview)
  local lines = vim.tbl_map(function(line)
    return (line:gsub('\n', ' '))
  end, preview.lines)

  vim.treesitter.stop(self.buffer)
  vim.bo[self.buffer].syntax = ''
  vim.api.nvim_buf_clear_namespace(self.buffer, NAMESPACE, 0, -1)
  vim.api.nvim_buf_set_lines(self.buffer, 0, -1, false, lines)

  if preview.filetype then
    self:highlight(preview.filetype)
  end

  local line = math.max(1, math.min(preview.line or 1, #lines))
  vim.api.nvim_win_set_cursor(self.window, { line, 0 })
  vim.api.nvim_win_call(self.window, function()
    vim.cmd.normal({ 'zz', bang = true })
  end)

  if preview.line then
    vim.api.nvim_buf_set_extmark(self.buffer, NAMESPACE, line - 1, 0, {
      line_hl_group = 'PickerPreviewLine',
    })
  end
end

--- @private
--- @param filetype string
function Preview:highlight(filetype)
  local language = vim.treesitter.language.get_lang(filetype) or filetype

  -- Setting the filetype would start language servers and the like.
  if not pcall(vim.treesitter.start, self.buffer, language) then
    vim.bo[self.buffer].syntax = filetype
  end
end

--- Scroll by half a window.
--- @param direction 1|-1 Positive scrolls down.
function Preview:scroll(direction)
  local keys = vim.keycode(direction > 0 and '<c-d>' or '<c-u>')

  vim.api.nvim_win_call(self.window, function()
    vim.cmd.normal({ keys, bang = true })
  end)
end

--- @param area picker.ui.Area
function Preview:move(area)
  window.move(self.window, area)
end

--- @private
function Preview:cancel()
  if self.task then
    self.task:close()
    self.task = nil
  end
end

function Preview:close()
  self:cancel()
  window.close(self.window)
end

return M
