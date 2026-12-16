--- @brief
--- Where the query is typed. A real buffer, so every mode works.

local window = require('picker.ui.window')

local NAMESPACE = vim.api.nvim_create_namespace('picker.prompt')

local PREFIX = '> '

--- @class picker.ui.Prompt
--- @field window integer
--- @field buffer integer
local Prompt = {}
Prompt.__index = Prompt

local M = {}

--- @class picker.ui.prompt.Opts
--- @field area picker.ui.Area
--- @field title string
--- @field query string
--- @field on_change fun(query: string)

--- @param opts picker.ui.prompt.Opts
--- @return picker.ui.Prompt
function M.open(opts)
  local win, buffer = window.open({
    area = opts.area,
    title = opts.title,
    enter = true,
  })

  local self = setmetatable({ window = win, buffer = buffer }, Prompt)

  vim.bo[buffer].buftype = 'prompt'
  vim.fn.prompt_setprompt(buffer, PREFIX)
  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, { PREFIX .. opts.query })

  vim.api.nvim_create_autocmd({ 'TextChanged', 'TextChangedI' }, {
    buffer = buffer,
    callback = function()
      opts.on_change(self:text())
    end,
  })

  vim.cmd.startinsert({ bang = true })

  return self
end

--- @return string
function Prompt:text()
  -- Pasting can add lines.
  return (vim.fn.prompt_getinput(self.buffer):gsub('\n', ' '))
end

--- Show how many candidates match, or what is wrong with the query.
--- @param page picker.Page
function Prompt:render(page)
  vim.api.nvim_buf_clear_namespace(self.buffer, NAMESPACE, 0, -1)
  vim.api.nvim_buf_set_extmark(self.buffer, NAMESPACE, 0, 0, {
    virt_text = {
      page.error and { page.error, 'PickerError' }
        or { ('%d / %d'):format(page.matched, page.total), 'PickerCount' },
    },
    virt_text_pos = 'right_align',
  })
end

--- Show what keys do, below the prompt.
--- @param hints { lhs: string, name: string }[]
function Prompt:show_hints(hints)
  local footer = {}

  for _, hint in ipairs(hints) do
    table.insert(footer, { (' %s '):format(hint.lhs), 'PickerKey' })
    table.insert(footer, { hint.name .. ' ', 'PickerAction' })
  end

  vim.api.nvim_win_set_config(self.window, {
    -- An empty list is an error.
    footer = #footer > 0 and footer or '',
    footer_pos = 'center',
  })
end

--- @param area picker.ui.Area
function Prompt:move(area)
  window.move(self.window, area)
end

--- @async
function Prompt:close()
  local is_typing = vim.api.nvim_get_current_buf() == self.buffer
    and vim.api.nvim_get_mode().mode:match('^i')

  -- Insert mode would carry over to the next window.
  if is_typing then
    vim.async.await(function(done)
      vim.api.nvim_create_autocmd('InsertLeave', {
        buffer = self.buffer,
        once = true,
        callback = vim.schedule_wrap(done),
      })

      vim.cmd.stopinsert()
    end)
  end

  window.close(self.window)
end

return M
