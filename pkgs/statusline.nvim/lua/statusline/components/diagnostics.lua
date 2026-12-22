local component = require('statusline.component')

--- @class statusline.DiagnosticsOpts
--- @field icons? { error?: string, warn?: string, info?: string, hint?: string }

--- @type statusline.DiagnosticsOpts
local defaults = {
  icons = {
    error = '\u{f015a} ',
    warn = '\u{f002a} ',
    info = '\u{f02fd} ',
    hint = '\u{f0336} ',
  },
}

local LEVELS = {
  { name = 'error', group = 'DiagnosticError' },
  { name = 'warn', group = 'DiagnosticWarn' },
  { name = 'info', group = 'DiagnosticInfo' },
  { name = 'hint', group = 'DiagnosticHint' },
}

--- Last known counts by buffer.
local cache = {} --- @type table<integer, table<integer, integer>>

--- Hold still while typing, like the rest of the diagnostics UI.
--- @param buf integer
--- @return table<integer, integer>
local function count(buf)
  local typing = vim.api.nvim_get_mode().mode:sub(1, 1) == 'i'
  local frozen = typing and not vim.diagnostic.config().update_in_insert

  if not (frozen and cache[buf]) then
    cache[buf] = vim.diagnostic.count(buf)
  end

  return cache[buf]
end

return component.define(defaults, function(opts)
  return {
    render = function(ctx)
      local counts = count(ctx.buf)
      local chunks = {}

      for _, level in ipairs(LEVELS) do
        local total = counts[vim.diagnostic.severity[level.name:upper()]]

        if total then
          if #chunks > 0 then
            table.insert(chunks, { ' ' })
          end

          local text = opts.icons[level.name] .. total
          table.insert(chunks, { text, level.group })
        end
      end

      return chunks
    end,
  }
end)
