local actions = require('navitron.actions')
local navitron = require('navitron')
local picker = require('picker')

--- Search below the directory on screen.
--- @param name string
local function find(name)
  return function()
    picker.open(picker.pickers[name], { cwd = vim.b.navitron.path })
  end
end

navitron.setup({
  actions = {
    [actions.find_file] = find('files'),
    [actions.find_directory] = find('directories'),
  },
})

vim.api.nvim_set_keymap('n', '<leader>[', '', {
  noremap = true,
  silent = true,
  desc = 'Explore parent directory',
  callback = function()
    if vim.tbl_contains({ 'navitron', 'netrw' }, vim.o.filetype) then
      return
    end

    local current_file = vim.fn.expand('%:p')
    local parent_directory = vim.fn.fnamemodify(current_file, ':p:h')
    navitron.open(parent_directory)
  end,
})
