return function()
  vim.keymap.set('n', '<leader>mp', function()
    local opened, err = require('mdv').open()
    if not opened then
      vim.notify(('mdv.nvim: %s'):format(err), vim.log.levels.ERROR)
    end
  end, { desc = 'Preview Markdown' })
end
