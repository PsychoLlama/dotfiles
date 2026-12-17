--- @brief
--- The plugin entity. `core.pkg` owns which ones exist.

--- @alias core.pkg.Status
--- | 'pending' Waiting for `core.pkg.load()`
--- | 'deferred' Waiting for a trigger
--- | 'loaded' On the runtime path
--- | 'disabled' Never loads

--- @alias core.pkg.ConfigHook fun(opts: table): unknown

--- @class core.pkg.PluginSpec
--- @field source? string Path to the plugin's source code
--- @field config? string | core.pkg.ConfigHook Config file or function
--- @field opts? table Given to the config if it's a function
--- @field defer? core.pkg.DeferSpec Lazy-loading triggers

--- @class core.pkg.Plugin
--- @field name string Unique plugin name
--- @field status core.pkg.Status
--- @field source string Path to the plugin's source code
--- @field config? string File the config is defined in
--- @field opts table Given to the config if it's a function
--- @field defer? core.pkg.DeferSpec Lazy-loading triggers
--- @field package packed string Where `:packadd` finds the plugin
--- @field package hook? core.pkg.ConfigHook Config given as a function
--- @field package configured? boolean
--- @field package cancel_triggers? fun()
local Plugin = {}

--- Fields shown when printing a plugin. The rest are readable, but hidden.
local visible = { name = true, status = true, source = true, config = true }

local M = {}

--- @param name string
--- @param packed string Where `:packadd` finds the plugin
--- @return core.pkg.Plugin
function M.new(name, packed)
  local hidden = setmetatable({ opts = {}, packed = packed }, {
    __index = Plugin,
  })

  local plugin = { name = name, status = 'pending', source = packed }

  return setmetatable(plugin, {
    __index = hidden,
    __newindex = function(self, key, value)
      if visible[key] then
        rawset(self, key, value)
      else
        hidden[key] = value
      end
    end,

    -- Keeps `vim.inspect()` from printing the metatable.
    __metatable = false,
  })
end

--- @param hook core.pkg.ConfigHook
--- @return string?
local function defined_in(hook)
  local path = debug.getinfo(hook, 'S').source:match('^@(.*)')
  return path and vim.fs.normalize(path)
end

--- Change what the spec mentions. `opts` are merged.
--- @param spec core.pkg.PluginSpec
function Plugin:_update(spec)
  self.source = spec.source or self.source
  self.defer = spec.defer or self.defer

  if spec.opts then
    self.opts = vim.tbl_deep_extend('force', self.opts, spec.opts)
  end

  local config = spec.config

  if type(config) == 'function' then
    self.hook = config
    self.config = defined_in(config)
  elseif config then
    self.hook = nil
    self.config = config
  end
end

--- Source the files Neovim would have sourced at startup.
--- @param source string
local function source_plugin_files(source)
  for _, dir in ipairs({ 'plugin', 'after/plugin' }) do
    local files = vim.fs.find(function(name)
      return name:match('%.vim$') or name:match('%.lua$')
    end, {
      path = vim.fs.joinpath(source, dir),
      type = 'file',
      limit = math.huge,
    })

    table.sort(files)

    for _, file in ipairs(files) do
      vim.cmd.source(vim.fn.fnameescape(file))
    end
  end
end

--- Put the plugin on the runtime path without running its config.
---
--- During startup this only registers the plugin: Neovim sources `plugin/`
--- files for everything on the runtime path once `init.lua` finishes, and
--- sourcing them here as well would run each one twice.
function Plugin:_activate()
  self:_cancel()
  self.status = 'loaded'

  local starting = vim.v.vim_did_init == 0

  if self.source == self.packed then
    vim.cmd.packadd({ self.name, bang = starting })
    return
  end

  vim.opt.runtimepath:prepend(self.source)
  local after = vim.fs.joinpath(self.source, 'after')

  if vim.fn.isdirectory(after) == 1 then
    vim.opt.runtimepath:append(after)
  end

  if not starting then
    source_plugin_files(self.source)
  end
end

--- Run the config, once.
function Plugin:_configure()
  if self.configured then
    return
  end

  self.configured = true
  local hook = self.hook or (self.config and dofile(self.config))

  if type(hook) == 'function' then
    hook(self.opts)
  end
end

--- Load once a trigger fires.
function Plugin:_wait()
  self.status = 'deferred'
  self.cancel_triggers = require('core.pkg._defer').register(self)
end

--- Stop waiting for triggers.
function Plugin:_cancel()
  if self.cancel_triggers then
    self.cancel_triggers()
    self.cancel_triggers = nil
  end
end

--- Load the plugin now and run its config. Does nothing if already loaded.
function Plugin:load()
  if self.status == 'loaded' then
    return
  end

  self:_activate()
  self:_configure()
end

return M
