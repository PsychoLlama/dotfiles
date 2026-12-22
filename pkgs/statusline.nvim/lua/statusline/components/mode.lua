local component = require('statusline.component')

--- @class statusline.ModeOpts
--- @field names? table<string, string> By mode. See `:help mode()`.

--- @type statusline.ModeOpts
local defaults = {
  names = {
    ['n'] = 'NORMAL',
    ['no'] = 'O-PENDING',
    ['v'] = 'VISUAL',
    ['V'] = 'V-LINE',
    ['\22'] = 'V-BLOCK',
    ['s'] = 'SELECT',
    ['S'] = 'S-LINE',
    ['\19'] = 'S-BLOCK',
    ['i'] = 'INSERT',
    ['R'] = 'REPLACE',
    ['Rv'] = 'V-REPLACE',
    ['c'] = 'COMMAND',
    ['cv'] = 'EX',
    ['r'] = 'PROMPT',
    ['rm'] = 'MORE',
    ['r?'] = 'CONFIRM',
    ['!'] = 'SHELL',
    ['t'] = 'TERMINAL',
  },
}

return component.define(defaults, function(opts)
  return {
    render = function()
      local mode = vim.api.nvim_get_mode().mode

      -- Longer modes are variants of shorter ones.
      for length = #mode, 1, -1 do
        local name = opts.names[mode:sub(1, length)]
        if name then
          return name
        end
      end

      return mode
    end,
  }
end)
