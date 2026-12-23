--- @brief
--- Runs a full-screen program where nobody can see it. Neovim's terminal
--- emulator answers the program's queries, which it would otherwise wait on.

local M = {}

--- @class picker.fzf.terminal.Opts
--- @field command string[]
--- @field env table<string, string>
--- @field on_bell fun()
--- @field on_exit fun(code: integer) Not called after `close()`.

--- @class picker.fzf.Terminal
--- @field close fun()

--- @param opts picker.fzf.terminal.Opts
--- @return picker.fzf.Terminal
function M.open(opts)
  local closed = false
  local pid --- @type integer?
  local buffer = vim.api.nvim_create_buf(false, true)

  local function close()
    closed = true

    -- `fzf` misses gentler signals while it starts.
    if pid then
      vim.uv.kill(pid, 'sigkill')
      pid = nil
    end

    if vim.api.nvim_buf_is_valid(buffer) then
      vim.api.nvim_buf_delete(buffer, { force = true })
    end
  end

  vim.api.nvim_buf_call(buffer, function()
    local job = vim.fn.jobstart(opts.command, {
      term = true,
      env = opts.env,

      -- Nothing is displayed. Keep redraws cheap.
      width = 20,
      height = 4,

      on_stdout = function(_, lines)
        if closed then
          return
        end

        for _, line in ipairs(lines) do
          if line:find('\a', 1, true) then
            return opts.on_bell()
          end
        end
      end,

      on_exit = function(_, code)
        pid = nil

        if not closed then
          close()
          opts.on_exit(code)
        end
      end,
    })

    pid = vim.fn.jobpid(job)
  end)

  return { close = close }
end

return M
