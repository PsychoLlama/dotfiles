--- @brief
--- A stand-in for the browser.

local M = {}

--- @class mdr.tests.Client
--- @field received string Everything so far, headers included.
--- @field ended boolean Whether the server hung up.
--- @field socket uv.uv_tcp_t

--- Send a request and collect what comes back.
--- @param port integer
--- @param target string
--- @return mdr.tests.Client
function M.get(port, target)
  local socket = assert(vim.uv.new_tcp())
  local client = { received = '', ended = false, socket = socket }

  socket:connect('127.0.0.1', port, function(connect_err)
    assert(not connect_err, connect_err)
    socket:read_start(function(err, chunk)
      if err or not chunk then
        client.ended = true
        socket:close()
      else
        client.received = client.received .. chunk
      end
    end)
    socket:write(('GET %s HTTP/1.1\r\nHost: test\r\n\r\n'):format(target))
  end)

  return client
end

--- @param message string
--- @param condition fun(): any
function M.eventually(message, condition)
  assert(vim.wait(1000, condition, 1), 'never happened: ' .. message)
end

--- @param client mdr.tests.Client
--- @param text string
function M.receives(client, text)
  M.eventually('received ' .. text, function()
    return client.received:find(text, 1, true)
  end)
end

return M
