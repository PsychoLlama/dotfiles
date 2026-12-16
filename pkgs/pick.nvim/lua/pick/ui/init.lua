--- @brief
--- Shows a session. Everything it does goes through the session, so a picker
--- works the same without it.

local highlights = require('pick.ui.highlights')
local keys = require('pick.ui.keys')
local layout = require('pick.ui.layout')
local previews = require('pick.ui.preview')
local prompts = require('pick.ui.prompt')
local results_list = require('pick.ui.results')

local M = {}

--- Only one is shown at a time.
local active --- @type pick.Session?

--- @param picker pick.Picker
--- @return pick.ui.Layout
local function compute_layout(picker)
  return layout.compute(
    vim.o.columns,
    vim.o.lines - vim.o.cmdheight,
    picker.preview ~= nil
  )
end

--- Show a session, replacing the one on screen.
--- @param session pick.Session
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

  keys.attach(session, prompt.buffer, function(direction)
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

  local group = vim.api.nvim_create_augroup('pick.ui.' .. prompt.window, {})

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
