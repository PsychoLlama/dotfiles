--- @brief
--- Triggers that load a plugin: events, commands, and keymaps. Registering one
--- returns a function that removes it.

local M = {}

--- @class core.pkg.DeferSpec
--- @field event? string|string[] Autocmd event(s) to trigger loading
--- @field pattern? string|string[] Pattern for event matching (e.g., filetype)
--- @field cmd? string|string[] Command(s) that trigger loading
--- @field keys? string|string[]|core.pkg.KeySpec[] Keymap(s) that trigger loading
--- @field ft? string|string[] Filetype(s) that trigger loading (shorthand for FileType event)

--- @class core.pkg.KeySpec
--- @field [1] string The key sequence
--- @field mode? string|string[] Mode(s) for the keymap (default: 'n')
--- @field desc? string Description for the keymap

--- Register a temporary command that loads the plugin on first use
--- @param plugin core.pkg.Plugin
--- @param cmd string Command name
--- @return fun()
local function register_command_trigger(plugin, cmd)
  -- Create a temporary command that loads the plugin and re-executes
  vim.api.nvim_create_user_command(cmd, function(opts)
    plugin:load()
    -- Re-execute the command now that the real one is loaded
    local args = opts.args ~= '' and (' ' .. opts.args) or ''
    vim.cmd(cmd .. args)
  end, {
    nargs = '*',
    complete = function()
      plugin:load()
      -- Return completions from the real command
      return vim.fn.getcompletion(cmd .. ' ', 'cmdline')
    end,
  })

  return function()
    pcall(vim.api.nvim_del_user_command, cmd)
  end
end

--- Register a temporary keymap that loads the plugin on first use
--- @param plugin core.pkg.Plugin
--- @param key string|core.pkg.KeySpec Key specification
--- @return fun()
local function register_key_trigger(plugin, key)
  local lhs, modes, desc
  if type(key) == 'string' then
    lhs = key
    modes = { 'n' }
    desc = 'Load ' .. plugin.name
  else
    lhs = key[1]
    modes = type(key.mode) == 'string' and { key.mode }
      or (key.mode or { 'n' })
    desc = key.desc or ('Load ' .. plugin.name)
  end

  for _, mode in
    ipairs(modes --[[@as string[] ]])
  do
    vim.keymap.set(mode, lhs, function()
      plugin:load()
      -- Re-trigger the keymap using lazy.nvim's approach:
      -- - Prepend <Ignore> so Neovim processes the key transparently
      -- - Use 'i' mode to insert at front of typeahead buffer
      local feed =
        vim.api.nvim_replace_termcodes('<Ignore>' .. lhs, true, true, true)
      vim.api.nvim_feedkeys(feed, 'i', false)
    end, { desc = desc })
  end

  return function()
    pcall(vim.keymap.del, modes, lhs)
  end
end

--- Register an autocmd that loads the plugin on event
--- @param plugin core.pkg.Plugin
--- @param event string|string[] Event(s)
--- @param pattern? string|string[] Pattern(s)
--- @return fun()
local function register_event_trigger(plugin, event, pattern)
  local id = vim.api.nvim_create_autocmd(event, {
    pattern = pattern or '*',
    once = true,
    callback = function()
      plugin:load()
    end,
  })

  return function()
    pcall(vim.api.nvim_del_autocmd, id)
  end
end

--- Load a plugin once any of its triggers fire.
--- @param plugin core.pkg.Plugin
--- @return fun() cancel Removes every trigger.
function M.register(plugin)
  local spec = plugin.defer or {}

  --- @type fun()[]
  local cleanups = {}

  if spec.cmd then
    local cmds = type(spec.cmd) == 'string' and { spec.cmd } or spec.cmd
    for _, cmd in
      ipairs(cmds --[[@as string[] ]])
    do
      table.insert(cleanups, register_command_trigger(plugin, cmd))
    end
  end

  if spec.keys then
    local keys = type(spec.keys) == 'string' and { spec.keys } or spec.keys
    for _, key in
      ipairs(keys --[[@as (string|core.pkg.KeySpec)[] ]])
    do
      table.insert(cleanups, register_key_trigger(plugin, key))
    end
  end

  if spec.ft then
    table.insert(
      cleanups,
      register_event_trigger(plugin, 'FileType', spec.ft)
    )
  end

  if spec.event then
    table.insert(
      cleanups,
      register_event_trigger(plugin, spec.event, spec.pattern)
    )
  end

  return function()
    for _, cleanup in ipairs(cleanups) do
      cleanup()
    end
  end
end

return M
