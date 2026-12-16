local pick = require('pick')

vim.keymap.set('n', '<c-space>', function()
  local palette = pick.groups.palette({
    name = 'pickers',
    children = {
      require('editor.pickers'),
      unpack(pick.groups.builtin.children),
    },
  })

  -- Search below the directory on screen, if there is one.
  pick.open(palette, { cwd = vim.tbl_get(vim.b, 'navitron', 'path') })
end, { desc = 'Open a picker' })

vim.keymap.set('n', '<leader>f', function()
  pick.open(pick.pickers.files)
end, { desc = 'Find files' })

vim.keymap.set('n', '<leader>b', function()
  pick.open(pick.pickers.buffers)
end, { desc = 'Find buffers' })
