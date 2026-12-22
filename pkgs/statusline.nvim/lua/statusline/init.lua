--- @brief
--- Public API. The statusline is a list of components on either side.

local M = {}

M.components = require('statusline.components')

--- Draw the statusline in every window. Anything left out keeps its default.
--- @param opts? statusline.Config
function M.setup(opts)
  require('statusline.config').set(opts)
  require('statusline.highlights').define()

  local group = vim.api.nvim_create_augroup('statusline.nvim')

  vim.api.nvim_create_autocmd('ColorScheme', {
    group = group,
    desc = 'Restore highlight groups cleared by the color scheme',
    callback = function()
      require('statusline.highlights').define()
    end,
  })

  -- Neovim already redraws for the cursor, edits, and diagnostics.
  vim.api.nvim_create_autocmd({
    'DirChanged',
    'ModeChanged',
    'Progress',
    'TermClose',
  }, {
    group = group,
    desc = 'Redraw the statusline',
    callback = function()
      M.redraw()
    end,
  })

  vim.go.statusline = "%{%v:lua.require'statusline'._draw()%}"
end

--- Render a window's statusline without showing it.
--- @param opts? statusline.RenderOpts
--- @return string format See |'statusline'|.
function M.render(opts)
  return require('statusline.render').render(opts)
end

local redraw_pending = false

--- Redraw soon. Call it when something a component shows has changed.
function M.redraw()
  if redraw_pending then
    return
  end

  redraw_pending = true

  vim.schedule(function()
    redraw_pending = false
    vim.cmd.redrawstatus({ bang = true })
  end)
end

--- @package
--- @return string
function M._draw()
  local win = vim.api.nvim_get_current_win()

  return M.render({
    win = win,
    active = win == tonumber(vim.g.actual_curwin),
  })
end

return M
