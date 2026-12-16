local M = {}

local LINKS = {
  PickerNormal = 'Normal',
  PickerBorder = 'FloatBorder',
  PickerTitle = 'FloatTitle',
  PickerAction = 'Comment',
  PickerCaret = 'Special',
  PickerCount = 'NonText',
  PickerDirectory = 'Comment',
  PickerError = 'DiagnosticError',
  PickerKey = 'NonText',
  PickerMatch = 'Special',
  PickerPreviewLine = 'Visual',
  PickerSelection = 'Visual',
  PickerSeparator = 'NonText',
}

--- Define the highlight groups. Anything already set by the user wins.
function M.define()
  for name, target in pairs(LINKS) do
    vim.api.nvim_set_hl(0, name, { link = target, default = true })
  end
end

return M
