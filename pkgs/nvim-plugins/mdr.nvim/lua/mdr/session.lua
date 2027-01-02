--- @brief
--- Ties a buffer to the server its preview reads from.

local config = require('mdr.config')
local protocol = require('mdr.protocol')
local server_ = require('mdr.server')

--- Milliseconds to wait for tabs to close before quitting anyway.
local QUIT_TIMEOUT = 250

local M = {}

--- Every preview, by buffer.
--- @type table<integer, mdr.Server>
local servers = {}

--- @param buf? integer
--- @return integer
local function resolve(buf)
  return (buf and buf ~= 0) and buf or vim.api.nvim_get_current_buf()
end

--- @param buf integer
--- @return string event
local function snapshot(buf)
  local name = vim.fs.basename(vim.api.nvim_buf_get_name(buf))
  local lines = vim.api.nvim_buf_get_lines(buf, 0, -1, true)

  return protocol.document(
    name ~= '' and name or '[No Name]',
    table.concat(lines, '\n') .. '\n'
  )
end

--- Publish a buffer now and on every edit.
--- @param buf integer
--- @param server mdr.Server
local function follow(buf, server)
  local attached, scheduled = false, false
  local update --- @type fun()

  -- One command can report thousands of edits.
  local function on_edit()
    if servers[buf] ~= server then
      return true -- Detach.
    end

    if not scheduled then
      scheduled = true
      vim.schedule(update)
    end
  end

  function update()
    scheduled = false
    if servers[buf] ~= server then
      return
    end

    if not vim.api.nvim_buf_is_loaded(buf) then
      M.close(buf)
      return
    end

    if not attached then
      attached = vim.api.nvim_buf_attach(buf, false, {
        on_lines = on_edit,
        on_reload = on_edit,
        -- `:edit` unloads the buffer before loading it again. Wait and see.
        on_detach = function()
          attached = false
          on_edit()
        end,
      })
    end

    server:publish(snapshot(buf))
  end

  update()
end

--- @param buf? integer
--- @return boolean opened
--- @return string? err
function M.open(buf)
  buf = resolve(buf)
  if not vim.api.nvim_buf_is_loaded(buf) then
    return false, ('buffer %d is not loaded'):format(buf)
  end

  local origin = config.get().origin
  local server = servers[buf]
  if not server then
    local started, err = server_.start(origin)
    if not started then
      return false, err
    end

    server = started
    servers[buf] = server
    follow(buf, server)
  end

  local opened, err = vim.ui.open(protocol.page_url(origin, server))
  if not opened then
    return false, err
  end

  return true
end

--- @param buf? integer
function M.close(buf)
  buf = resolve(buf)

  local server = servers[buf]
  if server then
    servers[buf] = nil
    server:close(protocol.close())
  end
end

vim.api.nvim_create_autocmd('VimLeavePre', {
  group = vim.api.nvim_create_augroup('mdr', {}),
  desc = 'Close every Markdown preview',
  callback = function()
    local closing = vim.tbl_values(servers) --- @type mdr.Server[]
    vim.iter(vim.tbl_keys(servers)):each(M.close)

    vim.wait(QUIT_TIMEOUT, function()
      --- @param server mdr.Server
      return vim.iter(closing):all(function(server)
        return server:is_idle()
      end)
    end, 5)
  end,
})

return M
