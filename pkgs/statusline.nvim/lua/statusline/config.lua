local components = require('statusline.components')

local M = {}

--- @class statusline.Config
--- @field active? statusline.Layout The focused window.
--- @field inactive? statusline.Layout Every other window.
--- @field separators? statusline.Glyphs Drawn where the style changes.
--- @field dividers? statusline.Glyphs Drawn between components in one style.

--- @class statusline.Layout
--- @field left? statusline.Entry[]
--- @field right? statusline.Entry[]

--- @class statusline.Glyphs
--- @field left? string
--- @field right? string

--- @alias statusline.Entry statusline.Component | statusline.StyledComponent

--- @class statusline.StyledComponent
--- @field [1] statusline.Component
--- @field style? statusline.Style Default: `plain`.

--- @alias statusline.Style
--- | 'plain' The statusline's own colors
--- | 'accent' Colored by mode

--- @class statusline.Item
--- @field render statusline.Render
--- @field shrink? statusline.Shrink
--- @field style statusline.Style

--- @class statusline.ResolvedLayout
--- @field left statusline.Item[]
--- @field right statusline.Item[]

--- @class statusline.ResolvedConfig
--- @field active statusline.ResolvedLayout
--- @field inactive statusline.ResolvedLayout
--- @field separators { left: string, right: string }
--- @field dividers { left: string, right: string }

--- @return string
local function progress_status()
  return vim.ui.progress_status()
end

local defaults = {
  active = {
    left = {
      { components.mode, style = 'accent' },
      components.path,
      components.diagnostics,
    },
    right = {
      progress_status,
      components.filetype,
      { components.progress, style = 'accent' },
      { components.location, style = 'accent' },
    },
  },
  inactive = {
    left = { components.path },
    right = { components.location },
  },
  separators = { left = '\u{e0b0}', right = '\u{e0b2}' },
  dividers = { left = '\u{e0b1}', right = '\u{e0b3}' },
}

--- @param entry statusline.Entry
--- @return statusline.Item
local function resolve_entry(entry)
  local component, style = entry, 'plain'

  if type(entry) == 'table' and entry[1] ~= nil then
    component, style = entry[1], entry.style or style
  end

  if type(component) == 'function' then
    component = { render = component }
  end

  if type(component) ~= 'table' or type(component.render) ~= 'function' then
    error('statusline: Not a component: ' .. vim.inspect(component), 0)
  end

  if style ~= 'plain' and style ~= 'accent' then
    error('statusline: Unknown style: ' .. vim.inspect(style), 0)
  end

  return {
    render = component.render,
    shrink = component.shrink,
    style = style,
  }
end

--- @param opts statusline.Config
--- @return statusline.ResolvedConfig
local function resolve(opts)
  local config = {}

  for _, name in ipairs({ 'active', 'inactive' }) do
    local layout = vim.tbl_extend('force', defaults[name], opts[name] or {})

    config[name] = {
      left = vim.tbl_map(resolve_entry, layout.left),
      right = vim.tbl_map(resolve_entry, layout.right),
    }
  end

  for _, name in ipairs({ 'separators', 'dividers' }) do
    config[name] = vim.tbl_extend('force', defaults[name], opts[name] or {})
  end

  return config
end

local config --- @type statusline.ResolvedConfig?

--- @param opts? statusline.Config
function M.set(opts)
  opts = opts or {}

  for name in pairs(defaults) do
    vim.validate(name, opts[name], 'table', true)
  end

  config = resolve(opts)
end

--- @return statusline.ResolvedConfig
function M.get()
  config = config or resolve({})
  return config
end

return M
