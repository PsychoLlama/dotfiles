local picker = require('picker')

vim.keymap.set('n', '<c-space>', function()
  local palette = picker.groups.palette({
    name = 'pickers',
    children = {
      require('editor.pickers.git'),
      require('editor.pickers'),
      require('editor.pickers.projects'),
      picker.groups.builtin,
    },
  })

  -- Search below the directory on screen, if there is one.
  picker.open(palette, { cwd = vim.tbl_get(vim.b, 'navitron', 'path') })
end, { desc = 'Open a picker' })

vim.keymap.set('n', '<leader>f', function()
  picker.open(picker.pickers.files)
end, { desc = 'Find files' })

vim.keymap.set('n', '<leader>b', function()
  picker.open(picker.pickers.buffers)
end, { desc = 'Find buffers' })

vim.keymap.set('n', '<leader>o', function()
  picker.open(require('editor.pickers.projects'))
end, { desc = 'Open a project' })
