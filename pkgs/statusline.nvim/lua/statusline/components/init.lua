--- @brief
--- Built-in components.

local M = {}

M.diagnostics = require('statusline.components.diagnostics')
M.mode = require('statusline.components.mode')
M.path = require('statusline.components.path')

--- @param ctx statusline.Context
function M.filetype(ctx)
  return vim.bo[ctx.buf].filetype
end

--- How far the cursor is through the buffer.
--- @param ctx statusline.Context
function M.progress(ctx)
  local line = vim.api.nvim_win_get_cursor(ctx.win)[1]
  local total = vim.api.nvim_buf_line_count(ctx.buf)

  if line == 1 then
    return 'Top'
  elseif line == total then
    return 'Bot'
  end

  return ('%2d%%'):format(math.floor(line / total * 100))
end

--- Line and column, in characters.
--- @param ctx statusline.Context
function M.location(ctx)
  local column = vim.fn.charcol('.', ctx.win)
  local line = vim.api.nvim_win_get_cursor(ctx.win)[1]

  return ('%3d:%-2d'):format(line, column)
end

return M
