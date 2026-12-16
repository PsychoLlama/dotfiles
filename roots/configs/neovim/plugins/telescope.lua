local actions = require('telescope.actions')
local telescope = require('telescope')

telescope.setup({
  defaults = {
    path_display = { 'filename_first' },
    layout_strategy = 'vertical',
    layout_config = {
      height = { padding = 0 },
      width = { padding = 0 },
    },
    mappings = {
      n = {
        ['<c-c>'] = actions.close,
      },
    },
  },
})
