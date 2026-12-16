--- @brief
--- Shows a session. Everything it does goes through the session, so a picker
--- works the same without it.

local highlights = require('picker.ui.highlights')
local keys = require('picker.ui.keys')
local layout = require('picker.ui.layout')
local previews = require('picker.ui.preview')
local prompts = require('picker.ui.prompt')
local results_list = require('picker.ui.results')

local M = {}

--- Only one is shown at a time.
local active --- @type picker.Session?

--- @param picker picker.Picker
--- @return picker.ui.Layout
local function compute_layout(picker)
  return layout.compute(
    vim.o.columns,
    vim.o.lines - vim.o.cmdheight,
    picker.preview ~= nil
  )
end

--- Show a session, replacing the one on screen.
--- @param session picker.Session
function M.open(session)
  if session.closed then
    return
  end

  if active then
    active:close():on_complete(vim.schedule_wrap(function()
      M.open(session)
    end))
    return
  end

  active = session
  highlights.define()

  local origin = vim.api.nvim_get_current_win()
  local areas = compute_layout(session.picker)
  local preview = areas.preview and previews.open(areas.preview)
  local results = results_list.open(areas.results, 'results')
  local prompt = prompts.open({
    area = areas.prompt,
    title = session.picker.name,
    query = session.query,
    on_change = function(query)
      session:search(query)
    end,
  })

  keys.attach(session, prompt, function(direction)
    if preview then
      preview:scroll(direction)
    end
  end)

  local function render()
    results:render(session)
    prompt:render(session.page)

    if preview then
      preview:render(session)
    end
  end

  local group = vim.api.nvim_create_augroup('picker.ui.' .. prompt.window, {})

  -- Keys differ by mode. The prompt starts in insert mode.
  results:show_hints(keys.hints(session.picker, 'i'))

  vim.api.nvim_create_autocmd({ 'InsertEnter', 'InsertLeave' }, {
    group = group,
    buffer = prompt.buffer,
    callback = function(event)
      local mode = event.event == 'InsertEnter' and 'i' or 'n'
      results:show_hints(keys.hints(session.picker, mode))
    end,
  })

  vim.api.nvim_create_autocmd('VimResized', {
    group = group,
    callback = function()
      areas = compute_layout(session.picker)

      if preview and areas.preview then
        preview:move(areas.preview)
      elseif preview then
        preview:close()
        preview = nil
      elseif areas.preview then
        preview = previews.open(areas.preview)
      end

      results:move(areas.results)
      prompt:move(areas.prompt)
      render()
    end,
  })

  -- Wandering off or closing either window counts as closing the picker.
  vim.api.nvim_create_autocmd('WinLeave', {
    group = group,
    buffer = prompt.buffer,
    callback = function()
      session:close()
    end,
  })

  vim.api.nvim_create_autocmd('WinClosed', {
    group = group,
    pattern = { tostring(results.window), tostring(prompt.window) },
    callback = function()
      session:close()
    end,
  })

  session:on('change', render)
  render()

  session:on('error', function(message)
    vim.notify(
      ('%s: %s'):format(session.picker.name, message),
      vim.log.levels.ERROR
    )
  end)

  session:on('close', function()
    vim.api.nvim_del_augroup_by_id(group)

    local is_focused = vim.api.nvim_get_current_win() == prompt.window
    prompt:close()
    results:close()

    if preview then
      preview:close()
    end

    if is_focused and vim.api.nvim_win_is_valid(origin) then
      vim.api.nvim_set_current_win(origin)
    end

    active = nil
  end)
end

return M
