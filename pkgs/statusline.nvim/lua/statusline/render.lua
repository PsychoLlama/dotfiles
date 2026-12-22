--- @brief
--- Turns components into a 'statusline' string. If they don't fit, the ones
--- that can shrink are asked to.

local M = {}

--- @class statusline.RenderOpts
--- @field win? integer Default: the current window.
--- @field active? boolean Default: whether {win} is the current window.
--- @field width? integer Columns to fill. Default: the statusline's width.

--- @class statusline.Context
--- @field win integer
--- @field buf integer
--- @field active boolean Whether the window is focused.
--- @field width integer Columns the whole statusline has.

--- @class statusline.Chunk
--- @field [1] string
--- @field [2]? string Highlight group. Inherits what it doesn't set.

--- @alias statusline.Content string | statusline.Chunk[] | nil
--- @alias statusline.Render fun(ctx: statusline.Context): statusline.Content
--- @alias statusline.Shrink fun(ctx: statusline.Context, width: integer): statusline.Content

--- @class statusline.Block
--- @field item statusline.Item
--- @field chunks statusline.Chunk[]
--- @field width integer

--- Components show literal text, not 'statusline' items.
--- @param text string
--- @return string
local function escape(text)
  return (vim.fn.strtrans(text):gsub('%%', '%%%%'))
end

--- @param chunks statusline.Chunk[]
--- @return integer
local function measure(chunks)
  local width = 0

  for _, chunk in ipairs(chunks) do
    width = width + vim.api.nvim_strwidth(vim.fn.strtrans(chunk[1]))
  end

  return width
end

--- An error in 'statusline' resets the option, so report it instead.
--- @param fn fun(...): statusline.Content
--- @return statusline.Chunk[]
local function evaluate(fn, ...)
  local ok, content = pcall(fn, ...)

  if not ok then
    local message = 'statusline: ' .. tostring(content)
    vim.schedule(function()
      vim.notify_once(message, vim.log.levels.ERROR)
    end)

    return {}
  end

  if type(content) == 'table' then
    return content
  end

  return { { content or '' } }
end

--- @param items statusline.Item[]
--- @param ctx statusline.Context
--- @return statusline.Block[]
local function to_blocks(items, ctx)
  local blocks = {}

  for _, item in ipairs(items) do
    local chunks = evaluate(item.render, ctx)
    local width = measure(chunks)

    if width > 0 then
      table.insert(blocks, { item = item, chunks = chunks, width = width })
    end
  end

  return blocks
end

--- Find what goes between a block and its neighbor, or the empty middle.
--- @param blocks statusline.Block[]
--- @param index integer
--- @param side 'left'|'right'
--- @param config statusline.ResolvedConfig
--- @return string glyph
--- @return boolean is_separator Whether the style changes here.
local function get_boundary(blocks, index, side, config)
  local neighbor = blocks[side == 'left' and index + 1 or index - 1]
  local style = neighbor and neighbor.item.style or 'plain'

  if style ~= blocks[index].item.style then
    return config.separators[side], true
  end

  return neighbor and config.dividers[side] or '', false
end

--- @param blocks statusline.Block[]
--- @param side 'left'|'right'
--- @param config statusline.ResolvedConfig
--- @return integer
local function measure_side(blocks, side, config)
  local width = 0

  for index, block in ipairs(blocks) do
    local glyph = get_boundary(blocks, index, side, config)
    width = width + block.width + 2 + vim.api.nvim_strwidth(glyph)
  end

  return width
end

--- @param block statusline.Block
--- @param accent string Highlight group.
--- @return string
local function draw_block(block, accent)
  local parts = {}

  for _, chunk in ipairs(block.chunks) do
    local text, group = escape(chunk[1]), chunk[2]

    if group then
      text = ('%%#(%%$%s$%s%%#)'):format(group, text)
    end

    table.insert(parts, text)
  end

  local style = block.item.style == 'accent' and '%#' .. accent .. '#' or '%*'

  return style .. ' ' .. table.concat(parts) .. ' '
end

--- @param blocks statusline.Block[]
--- @param side 'left'|'right'
--- @param accent string Highlight group.
--- @param config statusline.ResolvedConfig
--- @return string
local function draw_side(blocks, side, accent, config)
  local parts = {}

  for index, block in ipairs(blocks) do
    local glyph, is_separator = get_boundary(blocks, index, side, config)
    local boundary = escape(glyph)

    if is_separator then
      local is_accent = block.item.style == 'accent'
      local group = accent .. (is_accent and 'Edge' or 'EdgeInverse')
      boundary = ('%%*%%$%s$%s'):format(group, boundary)
    end

    if side == 'right' then
      table.insert(parts, boundary)
    end

    table.insert(parts, draw_block(block, accent))

    if side == 'left' then
      table.insert(parts, boundary)
    end
  end

  return table.concat(parts)
end

--- @param ctx statusline.Context
--- @return string
local function draw(ctx)
  local config = require('statusline.config').get()
  local layout = ctx.active and config.active or config.inactive
  local left = to_blocks(layout.left, ctx)
  local right = to_blocks(layout.right, ctx)

  for _, blocks in ipairs({ left, right }) do
    for _, block in ipairs(blocks) do
      if block.item.shrink then
        local excess = measure_side(left, 'left', config)
          + measure_side(right, 'right', config)
          - ctx.width

        if excess > 0 then
          local target = math.max(block.width - excess, 0)
          block.chunks = evaluate(block.item.shrink, ctx, target)
          block.width = measure(block.chunks)
        end
      end
    end
  end

  local mode = vim.api.nvim_get_mode().mode
  local accent = require('statusline.highlights').accent(mode)

  -- If it still doesn't fit, cut into the right side.
  return draw_side(left, 'left', accent, config)
    .. '%*%<%='
    .. draw_side(right, 'right', accent, config)
end

--- @param opts? statusline.RenderOpts
--- @return string
function M.render(opts)
  opts = opts or {}

  local current = vim.api.nvim_get_current_win()
  local win = opts.win or current
  win = win == 0 and current or win

  local active = opts.active
  if active == nil then
    active = win == current
  end

  local is_global = vim.o.laststatus == 3

  local ctx = {
    win = win,
    buf = vim.api.nvim_win_get_buf(win),
    active = active,
    width = opts.width
      or is_global and vim.o.columns
      or vim.api.nvim_win_get_width(win),
  }

  if win == current then
    return draw(ctx)
  end

  -- Functions unaware of `ctx` read the current window.
  return vim.api.nvim_win_call(win, function()
    return draw(ctx)
  end)
end

return M
