local component = require('statusline.component')

--- @class statusline.PathOpts
--- @field ellipsis? string Stands in for directories that don't fit.
--- @field unnamed? string
--- @field modified? string
--- @field readonly? string

--- @type statusline.PathOpts
local defaults = {
  ellipsis = '...',
  unnamed = '[No Name]',
  modified = '[+]',
  readonly = '[-]',
}

--- @param ctx statusline.Context
--- @return string?
local function get_path(ctx)
  local name = vim.api.nvim_buf_get_name(ctx.buf)

  if name == '' then
    return nil
  elseif name:match('^%a[%w+.-]*://') then
    return name
  end

  -- Asking for the window's directory ignores `:bcd`. Directory listings point
  -- it at themselves, and nothing is relative to itself.
  local cwd = vim.fn.getcwd(ctx.win)
  local relative = vim.fs.relpath(cwd, name)

  if relative and relative ~= '.' then
    return relative .. (name:match('/$') or '')
  end

  return vim.fn.fnamemodify(name, ':~')
end

--- Drop leading directories until it fits. The last segment always stays.
--- @param path string
--- @param width integer
--- @param ellipsis string
--- @return string
local function truncate(path, width, ellipsis)
  local shortened = path

  while vim.api.nvim_strwidth(shortened) > width do
    -- A trailing slash is part of the last segment.
    local rest = path:match('^/*[^/]*/+([^/].*)$')

    if not rest then
      return path
    end

    path = rest
    shortened = ellipsis .. '/' .. rest
  end

  return shortened
end

return component.define(defaults, function(opts)
  --- @param ctx statusline.Context
  --- @return string
  local function get_flags(ctx)
    local bo = vim.bo[ctx.buf]

    -- The rest aren't files, so there is nothing to save.
    if bo.buftype ~= '' and bo.buftype ~= 'acwrite' then
      return ''
    end

    local flags = (bo.modified and opts.modified or '')
      .. ((bo.readonly or not bo.modifiable) and opts.readonly or '')

    return flags == '' and '' or ' ' .. flags
  end

  return {
    render = function(ctx)
      return (get_path(ctx) or opts.unnamed) .. get_flags(ctx)
    end,

    shrink = function(ctx, width)
      local path = get_path(ctx)
      local flags = get_flags(ctx)

      if not path then
        return opts.unnamed .. flags
      end

      local available = width - vim.api.nvim_strwidth(flags)
      return truncate(path, available, opts.ellipsis) .. flags
    end,
  }
end)
