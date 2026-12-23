--- @brief
--- Lists matches from the bottom up, keeping the best next to the prompt. Only
--- rows on screen are rendered.

local render_row = require('picker.ui.row').render
local window = require('picker.ui.window')

local NAMESPACE = vim.api.nvim_create_namespace('picker.results')

local CARET = '> '
local NO_CARET = '  '

--- @class picker.ui.Results
--- @field window integer
--- @field private buffer integer
--- @field private height integer
--- @field private skipped integer Rows scrolled past.
local Results = {}
Results.__index = Results

local M = {}

--- @param area picker.ui.Area
--- @param title string
--- @return picker.ui.Results
function M.open(area, title)
  local win, buffer = window.open({
    area = area,
    title = title,
    enter = false,
  })

  return setmetatable({
    window = win,
    buffer = buffer,
    height = area.height,
    skipped = 0,
  }, Results)
end

--- @param area picker.ui.Area
function Results:move(area)
  self.height = area.height
  window.move(self.window, area)
end

--- Show what keys do, below the results.
--- @param hints { lhs: string, name: string }[]
function Results:show_hints(hints)
  local footer = {}

  for _, hint in ipairs(hints) do
    table.insert(footer, { (' %s '):format(hint.lhs), 'PickerKey' })
    table.insert(footer, { hint.name .. ' ', 'PickerAction' })
  end

  vim.api.nvim_win_set_config(self.window, {
    -- An empty list is an error.
    footer = #footer > 0 and footer or '',
    footer_pos = 'right',
  })
end

--- @param session picker.Session
function Results:render(session)
  local rows, cursor = session.page.rows, session.cursor

  -- Scroll just enough to show the cursor.
  self.skipped =
    math.max(cursor - self.height, math.min(self.skipped, cursor - 1))

  local lines = {}
  local highlights = {}

  for line = 1, self.height do
    local rank = self.skipped + self.height - line + 1
    local row = rows[rank]

    if row then
      local text, row_highlights = render_row(row, session.picker.format)
      lines[line] = (rank == cursor and CARET or NO_CARET) .. text
      highlights[line] = row_highlights
    else
      lines[line] = ''
    end
  end

  vim.api.nvim_buf_set_lines(self.buffer, 0, -1, false, lines)
  vim.api.nvim_buf_clear_namespace(self.buffer, NAMESPACE, 0, -1)

  for line, row_highlights in pairs(highlights) do
    for _, highlight in ipairs(row_highlights) do
      vim.api.nvim_buf_set_extmark(
        self.buffer,
        NAMESPACE,
        line - 1,
        #CARET + highlight.first,
        {
          end_col = #CARET + highlight.last,
          hl_group = highlight.group,
        }
      )
    end
  end

  if rows[cursor] then
    local line = self.height - (cursor - self.skipped)
    vim.api.nvim_buf_set_extmark(self.buffer, NAMESPACE, line, 0, {
      end_col = #CARET,
      hl_group = 'PickerCaret',
    })

    -- `line_hl_group` would cover the row's own highlights.
    vim.api.nvim_buf_set_extmark(self.buffer, NAMESPACE, line, 0, {
      end_row = line + 1,
      hl_group = 'PickerSelection',
      hl_eol = true,
      priority = 1,
      strict = false,
    })
  end

  -- Keep every line in view after a resize.
  vim.api.nvim_win_set_cursor(self.window, { self.height, 0 })
end

function Results:close()
  window.close(self.window)
end

return M
