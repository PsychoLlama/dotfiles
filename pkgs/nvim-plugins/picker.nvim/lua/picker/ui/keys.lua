--- @brief
--- Maps keys to the picker's actions and the window's own commands.

local config = require('picker.config')

local M = {}

--- @param session picker.Session
--- @param distance integer
local function move(session, distance)
  return function()
    session:move(distance * vim.v.count1)
  end
end

--- List the picker's actions that have a key in a mode, the one on `<cr>`
--- first. Each is listed once.
--- @param picker picker.Picker
--- @param mode 'n'|'i'
--- @return { lhs: string, name: string }[]
function M.hints(picker, mode)
  local keys = {}

  for _, key in ipairs(config.resolve_keys(picker.keys, picker.actions)) do
    if key.mode == mode then
      local lhs = vim.fn.keytrans(vim.keycode(key.lhs))
      table.insert(keys, { lhs = lhs, name = key.name })
    end
  end

  table.sort(keys, function(a, b)
    if (a.lhs == '<CR>') ~= (b.lhs == '<CR>') then
      return a.lhs == '<CR>'
    elseif a.name ~= b.name then
      return a.name < b.name
    end

    return a.lhs < b.lhs
  end)

  return vim.list.unique(keys, function(key)
    return key.name
  end)
end

--- @param session picker.Session
--- @param prompt picker.ui.Prompt
--- @param scroll_preview fun(direction: 1|-1)
function M.attach(session, prompt, scroll_preview)
  local names = {
    close = function()
      session:close()
    end,

    -- Results are listed from the bottom up.
    up = move(session, 1),
    down = move(session, -1),

    preview_up = function()
      scroll_preview(-1)
    end,

    preview_down = function()
      scroll_preview(1)
    end,
  }

  for name in pairs(session.picker.actions) do
    names[name] = function()
      session:run(name)
    end
  end

  for _, key in ipairs(config.resolve_keys(session.picker.keys, names)) do
    vim.keymap.set(key.mode, key.lhs, function()
      -- Neovim doesn't report changes while more keys are waiting.
      session:search(prompt:text())
      names[key.name]()
    end, {
      buffer = prompt.buffer,
      nowait = true,
      desc = ('Picker: %s'):format(key.name),
    })
  end
end

return M
