local M = {}

--- @class pick.ui.window.Opts
--- @field area pick.ui.Area
--- @field title string
--- @field enter boolean

--- @param area pick.ui.Area
--- @return vim.api.keyset.win_config
local function place(area)
  return vim.tbl_extend('error', { relative = 'editor' }, area)
end

--- Open a floating window on a new buffer. Closing one wipes the other.
--- @param opts pick.ui.window.Opts
--- @return integer window
--- @return integer buffer
function M.open(opts)
  local buffer = vim.api.nvim_create_buf(false, true)
  vim.bo[buffer].bufhidden = 'wipe'

  local window = vim.api.nvim_open_win(
    buffer,
    opts.enter,
    vim.tbl_extend('error', place(opts.area), {
      style = 'minimal',
      border = 'rounded',
      title = (' %s '):format(opts.title),
      title_pos = 'center',

      -- Enter and leave handlers are for real files, and they add up.
      noautocmd = true,
    })
  )

  vim.wo[window].wrap = false
  vim.wo[window].winhighlight = table.concat({
    'NormalFloat:PickNormal',
    'FloatBorder:PickBorder',
    'FloatTitle:PickTitle',
  }, ',')

  return window, buffer
end

--- @param window integer
--- @param area pick.ui.Area
function M.move(window, area)
  vim.api.nvim_win_set_config(window, place(area))
end

--- @param window integer
function M.close(window)
  if vim.api.nvim_win_is_valid(window) then
    vim.api.nvim_win_close(window, true)
  end
end

return M
