--- @brief
--- Accents follow the mode. The plain style is `StatusLine` itself.

local M = {}

--- Where each accent gets its color by default.
local ACCENTS = {
  StatuslineNormal = 'Function',
  StatuslineInsert = 'String',
  StatuslineVisual = 'Constant',
  StatuslineReplace = 'DiagnosticError',
  StatuslineCommand = 'Statement',
  StatuslineTerminal = 'StatuslineInsert',
}

--- By the first character of the mode. See `:help mode()`.
local MODES = {
  ['v'] = 'StatuslineVisual',
  ['V'] = 'StatuslineVisual',
  ['\22'] = 'StatuslineVisual',
  ['s'] = 'StatuslineVisual',
  ['S'] = 'StatuslineVisual',
  ['\19'] = 'StatuslineVisual',
  ['i'] = 'StatuslineInsert',
  ['R'] = 'StatuslineReplace',
  ['c'] = 'StatuslineCommand',
  ['r'] = 'StatuslineCommand',
  ['!'] = 'StatuslineCommand',
  ['t'] = 'StatuslineTerminal',
}

--- @param name string
local function get(name)
  return vim.api.nvim_get_hl(0, { name = name, link = false })
end

--- Define the highlight groups. Anything already set by the user wins.
function M.define()
  vim.api.nvim_set_hl(0, 'StatuslineDirectory', {
    link = 'Dimmed',
    default = true,
  })

  for name, source in pairs(ACCENTS) do
    if source:match('^Statusline') then
      vim.api.nvim_set_hl(0, name, { link = source, default = true })
    else
      local color = get(source)

      vim.api.nvim_set_hl(0, name, {
        fg = color.fg,
        ctermfg = color.ctermfg,
        reverse = true,
        default = true,
      })
    end
  end

  for name in pairs(ACCENTS) do
    local accent = get(name)
    local cterm = accent.cterm or {}
    local edge = {
      fg = accent.reverse and accent.fg or accent.bg,
      ctermfg = cterm.reverse and accent.ctermfg or accent.ctermbg,
    }

    -- Separators blend the accent into whatever the plain background is.
    vim.api.nvim_set_hl(0, name .. 'Edge', edge)
    vim.api.nvim_set_hl(
      0,
      name .. 'EdgeInverse',
      vim.tbl_extend('error', edge, { reverse = true })
    )
  end
end

--- @param mode string
--- @return string group
function M.accent(mode)
  return MODES[mode:sub(1, 1)] or 'StatuslineNormal'
end

return M
