--- @param mode string
--- @param lhs string
--- @param name string An adapter from `surround.operator`.
--- @param opts table?
--- @param desc string
local function map(mode, lhs, name, opts, desc)
  vim.keymap.set(mode, lhs, function()
    return require('surround.operator')[name](opts)
  end, { expr = true, desc = desc })
end

local own_lines = { own_lines = true }

map('n', 'ys', 'add', nil, 'Surround a motion')
map('n', 'yS', 'add', own_lines, 'Surround a motion, on separate lines')
map('n', 'yss', 'add_line', nil, 'Surround the line')
map('n', 'ySs', 'add_line', own_lines, 'Surround the line, on separate lines')
map('n', 'ySS', 'add_line', own_lines, 'Surround the line, on separate lines')
map('n', 'ds', 'delete', nil, 'Delete surrounding')
map('n', 'cs', 'replace', nil, 'Change surrounding')
map('n', 'cS', 'replace', own_lines, 'Change surrounding, on separate lines')
map('x', 'S', 'visual', nil, 'Surround the selection')
map('x', 'gS', 'visual', { flip = true }, 'Surround, flipping the layout')
