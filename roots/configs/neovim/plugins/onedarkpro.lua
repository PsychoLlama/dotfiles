-- Color scheme (VS Code's One Dark Pro theme)
local odp = require('onedarkpro')
local odp_helpers = require('onedarkpro.helpers')
local colors = odp_helpers.get_colors('onedark')
local bg_color = '#1e1e1e'

odp.setup({
  options = {
    transparency = true,
  },
  colors = {
    onedark = {
      bg = bg_color,
    },
  },
  highlights = {
    -- Editor built-ins. See `:h highlight-groups` for details.
    CursorLineNr = {
      fg = colors.blue,
    },

    FloatTitle = {
      bg = bg_color,
      fg = colors.blue,
    },
  },
  styles = {
    comments = 'italic',
  },
})

odp.load()

-- Clear the cursor line. I only use it for the cursor line number.
vim.api.nvim_set_hl(0, 'CursorLine', {})

vim.api.nvim_set_hl(0, 'FloatBorder', {
  bg = bg_color,
  fg = colors.black,
  blend = 20,
})

vim.api.nvim_set_hl(0, 'FloatTitle', {
  fg = colors.blue,
  bg = bg_color,
  blend = 20,
})

vim.api.nvim_set_hl(0, 'NormalFloat', {
  bg = bg_color,
  blend = 20,
})

-- Popup menus. Matches floating windows.
local selected_bg = odp_helpers.lighten('bg', 10, 'onedark')

vim.api.nvim_set_hl(0, 'Pmenu', { link = 'NormalFloat' })
vim.api.nvim_set_hl(0, 'PmenuKind', { fg = colors.blue })
vim.api.nvim_set_hl(0, 'PmenuMatch', { fg = colors.blue })
vim.api.nvim_set_hl(0, 'PmenuSel', { bg = selected_bg, fg = 'NONE' })
vim.api.nvim_set_hl(0, 'PmenuKindSel', { bg = selected_bg, fg = colors.blue })
vim.api.nvim_set_hl(0, 'PmenuMatchSel', { fg = colors.blue })
