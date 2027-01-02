return function()
  vim.keymap.set('n', '<leader>mp', function()
    local opened, err = require('mdr').open()
    if not opened then
      vim.notify(('mdr.nvim: %s'):format(err), vim.log.levels.ERROR)
    end
  end, { desc = 'Preview Markdown' })
end
