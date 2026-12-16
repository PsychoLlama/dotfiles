--- @brief
--- Just enough HTTP to talk to `fzf --listen` over a unix socket.

local M = {}

--- @param method 'GET'|'POST'
--- @param path string
--- @param body? string
--- @return string
local function encode(method, path, body)
  local lines = { ('%s %s HTTP/1.1'):format(method, path), 'Host: fzf' }

  -- `fzf` rejects an explicit length of zero.
  if body then
    table.insert(lines, ('Content-Length: %d'):format(#body))
  end

  return table.concat(lines, '\r\n') .. '\r\n\r\n' .. (body or '')
end

--- @param response string
--- @return string? body `nil` unless the request succeeded.
local function decode(response)
  if not response:match('^HTTP/%d%.%d 200 ') then
    return nil
  end

  local _, headers_end = response:find('\r\n\r\n', 1, true)
  return headers_end and response:sub(headers_end + 1)
end

--- Send a request and wait for the response. Resumes on the main loop.
--- @async
--- @param socket string
--- @param method 'GET'|'POST'
--- @param path string
--- @param body? string
--- @return string? body `nil` if the server is gone or refused.
function M.request(socket, method, path, body)
  --- @param done fun(response: string)
  local response = vim.async.await(function(done)
    local pipe = assert(vim.uv.new_pipe(false))
    local chunks = {}

    local function close()
      if not pipe:is_closing() then
        pipe:close()
      end
    end

    local finish = vim.schedule_wrap(function()
      close()
      done(table.concat(chunks))
    end)

    pipe:connect(socket, function(connect_err)
      if connect_err then
        return finish()
      end

      pipe:read_start(function(read_err, chunk)
        if read_err or not chunk then
          return finish()
        end

        table.insert(chunks, chunk)
      end)

      pipe:write(encode(method, path, body))
    end)

    return {
      close = function(_, on_close)
        close()
        if on_close then
          on_close()
        end
      end,
    }
  end)

  return decode(response --[[@as string]])
end

return M
