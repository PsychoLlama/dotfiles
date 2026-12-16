--- @brief
--- Fills a named pipe with candidates.

local process = require('pick.process')

local uv = vim.uv

local M = {}

--- @class pick.fzf.feed.Opts
--- @field command string[] Prints straight into the pipe. Nothing passes
---   through Lua, however much it is.
--- @field cwd string
--- @field pipe string Path to a named pipe.
--- @field on_error fun(message: string) Not called after `close()`.

--- @class pick.fzf.Feed
--- @field close fun()

--- @param opts pick.fzf.feed.Opts
--- @return pick.fzf.Feed
function M.start(opts)
  local closed, opened = false, false
  local source --- @type pick.Process?

  --- @param output integer File descriptor.
  local function run(output)
    source = process.spawn({
      command = opts.command,
      cwd = opts.cwd,
      output = output,
      on_exit = function(code, message)
        if code ~= 0 then
          opts.on_error(
            message ~= '' and message
              or ('`%s` exited with code %d'):format(opts.command[1], code)
          )
        end
      end,
    })
  end

  -- Waits for a reader.
  uv.fs_open(opts.pipe, 'w', 0, function(_, output)
    opened = true

    -- Without an output, the pipe is gone, and so is whoever wanted it.
    if not output then
      return
    end

    if not closed then
      run(output)
    end

    uv.fs_close(output)
  end)

  return {
    close = function()
      closed = true

      if source then
        source.close()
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
