local pick = require('pick')

vim.keymap.set('n', '<leader>f', function()
  pick.open(pick.pickers.files)
end, { desc = 'Find files' })
