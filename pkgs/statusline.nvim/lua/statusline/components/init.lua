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

--- Line and column, in characters.
--- @param ctx statusline.Context
function M.location(ctx)
  local column = vim.fn.charcol('.', ctx.win)
  local line = vim.api.nvim_win_get_cursor(ctx.win)[1]

  return ('%3d:%-2d'):format(line, column)
end

return M
