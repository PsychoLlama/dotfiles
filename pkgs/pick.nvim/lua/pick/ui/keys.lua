--- @brief
--- Keymaps for getting around. Actions are mapped by the picker.

local M = {}

--- @param session pick.Session
--- @param distance integer
local function move(session, distance)
  return function()
    session:move(distance * vim.v.count1)
  end
end

--- @param session pick.Session
--- @param buffer integer
function M.attach(session, buffer)
  local function map(modes, lhs, rhs, desc)
    vim.keymap.set(modes, lhs, rhs, {
      buffer = buffer,
      nowait = true,
      desc = desc,
    })
  end

  local function close()
    session:close()
  end

  -- Results are listed from the bottom up.
  local up, down = move(session, 1), move(session, -1)

  map({ 'n', 'i' }, '<up>', up, 'Select the result above')
  map({ 'n', 'i' }, '<c-p>', up, 'Select the result above')
  map('n', 'k', up, 'Select the result above')

  map({ 'n', 'i' }, '<down>', down, 'Select the result below')
  map({ 'n', 'i' }, '<c-n>', down, 'Select the result below')
  map('n', 'j', down, 'Select the result below')

  map({ 'n', 'i' }, '<c-c>', close, 'Close the picker')
  map('n', '<esc>', close, 'Close the picker')

  for lhs, action in pairs(session.picker.keys or {}) do
    map({ 'n', 'i' }, lhs, function()
      session:run(action)
    end, ('Run `%s`'):format(action))
  end
end

return M
