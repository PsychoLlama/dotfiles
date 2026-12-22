-- Color scheme (VS Code's One Dark Pro theme)
local odp = require('onedarkpro')
local odp_helpers = require('onedarkpro.helpers')
local colors = odp_helpers.get_colors('onedark')
local bg_color = '#1e1e1e'

--- Every plugin is styled by default, installed or not.
local function get_installed_plugins()
  local supported = require('onedarkpro.config').config.plugins

  -- These style more than the plugin they're named after.
  local enabled = {
    all = false,
    diffview = true, -- Patches
    lsp_semantic_tokens = true,
    nvim_lsp = true, -- Diagnostics
    render_markdown = true, -- Headings
    treesitter = true,
  }

  for _, plugin in ipairs(require('core.pkg').list()) do
    -- The suffix is inconsistent: `gitsigns`, but `flash_nvim`.
    local name = plugin.name:gsub('%W', '_')
    local short_name = name:gsub('_nvim$', '')

    for _, key in ipairs({ name, short_name }) do
      if supported[key] ~= nil then
        enabled[key] = true
      end
    end
  end

  return enabled
end

odp.setup({
  plugins = get_installed_plugins(),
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

    PickerBorder = { fg = colors.gray },
    PickerTitle = { fg = colors.gray },
    PickerCaret = { fg = colors.purple },
    PickerMatch = { fg = colors.green },
    PickerSelection = { bg = bg_color, fg = colors.purple },
    PickerPreviewLine = { link = 'PickerSelection' },

    StatusLine = { fg = colors.fg, bg = colors.bg_statusline },
    StatusLineNC = { fg = colors.fg },
    StatuslineNormal = { fg = colors.fg_gutter, bg = colors.green },
    StatuslineInsert = { fg = colors.fg_gutter, bg = colors.blue },
    StatuslineVisual = { fg = colors.fg_gutter, bg = colors.yellow },
    StatuslineReplace = { fg = colors.fg_gutter, bg = colors.red },
    StatuslineCommand = { fg = colors.fg_gutter, bg = colors.purple },
  },
  styles = {
    comments = 'italic',
  },
})

odp.load({ theme = 'onedark' })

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
local selected_bg = '#3e4451'

vim.api.nvim_set_hl(0, 'Pmenu', { link = 'NormalFloat' })
vim.api.nvim_set_hl(0, 'PmenuKind', { fg = colors.blue })
vim.api.nvim_set_hl(0, 'PmenuMatch', { fg = colors.blue })
vim.api.nvim_set_hl(0, 'PmenuSel', { bg = selected_bg, fg = 'NONE' })
vim.api.nvim_set_hl(0, 'PmenuKindSel', { bg = selected_bg, fg = colors.blue })
vim.api.nvim_set_hl(0, 'PmenuMatchSel', { fg = colors.blue })
