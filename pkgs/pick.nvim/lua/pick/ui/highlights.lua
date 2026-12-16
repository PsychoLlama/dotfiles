local M = {}

local LINKS = {
  PickNormal = 'Normal',
  PickBorder = 'FloatBorder',
  PickTitle = 'FloatTitle',
  PickCaret = 'Special',
  PickCount = 'NonText',
  PickDirectory = 'Comment',
  PickError = 'DiagnosticError',
  PickMatch = 'Special',
  PickPreviewLine = 'Visual',
  PickSelection = 'Visual',
}

--- Define the highlight groups. Anything already set by the user wins.
function M.define()
  for name, target in pairs(LINKS) do
    vim.api.nvim_set_hl(0, name, { link = target, default = true })
  end
end

return M
