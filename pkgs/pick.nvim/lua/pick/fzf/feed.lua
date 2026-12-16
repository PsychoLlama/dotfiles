--- @brief
--- Runs a command with its output going straight into a named pipe. Nothing
--- passes through Lua, however much it prints.

local uv = vim.uv

local M = {}

--- @class pick.fzf.feed.Opts
--- @field command string[]
--- @field cwd string
--- @field pipe string Path to a named pipe.
--- @field on_error fun(message: string) Not called after `close()`.

--- @class pick.fzf.Feed
--- @field close fun()

--- @param opts pick.fzf.feed.Opts
--- @return pick.fzf.Feed
function M.start(opts)
  local closed, opened = false, false
  local process --- @type uv.uv_process_t?

  local fail = vim.schedule_wrap(function(message)
    if not closed then
      opts.on_error(message)
    end
  end)

  --- @param output integer File descriptor.
  local function spawn(output)
    local name = opts.command[1]
    local stderr = assert(uv.new_pipe(false))
    local messages = {}
    local exit_code --- @type integer?

    local function finish()
      if exit_code and exit_code ~= 0 and stderr:is_closing() then
        local reason = vim.trim(table.concat(messages))
        fail(
          reason ~= '' and reason
            or ('`%s` exited with code %d'):format(name, exit_code)
        )
      end
    end

    --- @diagnostic disable-next-line: missing-fields
    local handle, err = uv.spawn(name, {
      args = vim.list_slice(opts.command, 2),
      cwd = opts.cwd,
      stdio = { nil, output, stderr },
    }, function(code)
      if process then
        process:close()
        process = nil
      end

      exit_code = code
      finish()
    end)

    if not handle then
      stderr:close()
      return fail(('could not run `%s`: %s'):format(name, err))
    end

    process = handle --[[@as uv.uv_process_t]]
    stderr:read_start(function(_, chunk)
      if not chunk then
        stderr:close()
        finish()
      elseif #messages < 10 then
        table.insert(messages, chunk)
      end
    end)
  end

  -- Waits for a reader.
  uv.fs_open(opts.pipe, 'w', 0, function(err, output)
    opened = true

    if not output then
      return fail(('could not open a pipe: %s'):format(err))
    end

    if not closed then
      spawn(output)
    end

    uv.fs_close(output)
  end)

  return {
    close = function()
      closed = true

      if process then
        process:kill('sigterm')
      end

      -- The reader may never come. Stand in for it so the open returns.
      if not opened then
        local flags = uv.constants.O_RDONLY + uv.constants.O_NONBLOCK
        local reader = uv.fs_open(opts.pipe, flags, 0)
        if reader then
          uv.fs_close(reader)
        end
      end
    end,
  }
end

return M
