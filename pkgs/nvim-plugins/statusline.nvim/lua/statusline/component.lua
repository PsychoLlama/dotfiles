local M = {}

--- @class statusline.ComponentSpec
--- @field render statusline.Render
--- @field shrink? statusline.Shrink Fit {width} columns.

--- @alias statusline.Component statusline.Render | statusline.ComponentSpec

--- @class statusline.Configurable<T>: statusline.ComponentSpec
--- @field with fun(opts: T): statusline.Configurable<T> Copy it with other options.

--- Define a component with options.
--- @generic T: table
--- @param defaults T
--- @param build fun(opts: T): statusline.ComponentSpec
--- @return statusline.Configurable<T>
function M.define(defaults, build)
  local component = build(defaults) --[[@as statusline.Configurable]]

  function component.with(opts)
    return M.define(vim.tbl_deep_extend('force', defaults, opts), build)
  end

  return component
end

return M
