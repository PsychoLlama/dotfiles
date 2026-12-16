--- @brief
--- Runs a command and reports how it went. Callbacks arrive on the main loop,
--- and never after `close()`.

local uv = vim.uv

local M = {}

--- Error output to keep. The rest is dropped.
local MAX_ERROR_CHUNKS = 10

--- @class picker.process.Opts
--- @field command string[]
--- @field cwd string
--- @field output? integer File descriptor to print to, instead of `on_output`.
--- @field on_output? fun(chunk: string)
--- @field on_exit fun(code?: integer, message: string) `code` is missing if it
---   never ran. `message` is its error output.

--- @class picker.Process
--- @field close fun() Stop the command.

--- @alias picker.process.Spawn fun(opts: picker.process.Opts): picker.Process

--- @param opts picker.process.Opts
--- @return picker.Process
function M.spawn(opts)
  local closed = false
  local name = opts.command[1]
  local stdout = not opts.output and assert(uv.new_pipe(false)) or nil
  local stderr = assert(uv.new_pipe(false))

  local errors = {}
  local running = { process = true, stderr = true, stdout = stdout and true }
  local exit_code --- @type integer?

  local function report(code, message)
    vim.schedule(function()
      if not closed then
        opts.on_exit(code, message)
      end
    end)
  end

  -- Output can still arrive after the process exits.
  local function finish(part)
    running[part] = nil
    if next(running) == nil then
      report(exit_code, vim.trim(table.concat(errors)))
    end
  end

  local handle --- @type uv.uv_process_t?
  local err --- @type string|integer|nil
  --- @diagnostic disable-next-line: missing-fields
  handle, err = uv.spawn(name, {
    args = vim.list_slice(opts.command, 2),
    cwd = opts.cwd,
    stdio = { nil, opts.output or stdout, stderr },
  }, function(code)
    exit_code = code
    assert(handle):close()
    finish('process')
  end)

  if not handle then
    stderr:close()
    if stdout then
      stdout:close()
    end

    report(nil, ('could not run `%s`: %s'):format(name, err))
    return { close = function() end }
  end

  stderr:read_start(function(_, chunk)
    if not chunk then
      stderr:close()
      finish('stderr')
    elseif #errors < MAX_ERROR_CHUNKS then
      table.insert(errors, chunk)
    end
  end)

  if stdout then
    stdout:read_start(function(_, chunk)
      if not chunk then
        stdout:close()
        return finish('stdout')
      end

      vim.schedule(function()
        if not closed then
          opts.on_output(chunk)
        end
      end)
    end)
  end

  return {
    close = function()
      closed = true

      if running.process then
        handle:kill('sigterm')
      end

      -- Don't read what it printed before it noticed.
      if stdout and running.stdout and not stdout:is_closing() then
        stdout:close()
      end
    end,
  }
end

return M
