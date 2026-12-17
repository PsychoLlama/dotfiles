--- @brief
--- A minimal plugin loader built around native packages. This module decides
--- if, when, and how to load them.

local Plugin = require('core.pkg._plugin')

--- In load order.
--- @type core.pkg.Plugin[]
local plugins = {}

local M = {}

--- Register the plugins installed by nix.
--- @param manifest table[]
function M._set_manifest(manifest)
  plugins = vim.tbl_map(function(entry)
    local plugin = Plugin.new(entry.name, entry.source)
    plugin:_update(entry)
    return plugin
  end, manifest)
end

--- Run the config of every loaded plugin.
function M._eval_configs()
  for _, plugin in ipairs(plugins) do
    if plugin.status == 'loaded' then
      plugin:_configure()
    end
  end
end

--- Get every known plugin, sorted by name. Includes those not loaded.
--- @return core.pkg.Plugin[]
function M.list()
  local sorted = vim.list_slice(plugins)

  table.sort(sorted, function(a, b)
    return a.name < b.name
  end)

  return sorted
end

--- Get a plugin by its exact name.
--- @param name string
--- @return core.pkg.Plugin?
function M.get(name)
  for _, plugin in ipairs(plugins) do
    if plugin.name == name then
      return plugin
    end
  end
end

--- Find an optional package on `&packpath`.
--- @param name string
--- @return string?
local function find_package(name)
  return vim.fn.globpath(vim.o.packpath, 'pack/*/opt/' .. name, true, true)[1]
end

--- Use a plugin, installed or not. An existing plugin keeps whatever `spec`
--- leaves out. A new one is looked up on `&packpath` unless given a `source`.
--- @param name string
--- @param spec? core.pkg.PluginSpec
--- @return core.pkg.Plugin
function M.use(name, spec)
  spec = spec or {}
  local plugin = M.get(name)

  if not plugin then
    local source = spec.source or find_package(name)

    if not source then
      error(('`%s` is not installed and has no `source`'):format(name), 2)
    end

    plugin = Plugin.new(name, find_package(name) or '')
    plugin.source = source
    table.insert(plugins, plugin)
  elseif plugin.status == 'loaded' or plugin.status == 'deferred' then
    error(('`%s` is already %s'):format(name, plugin.status), 2)
  end

  plugin.status = 'pending'
  plugin:_update(spec)

  return plugin
end

--- Keep a plugin from loading. Does nothing if it isn't installed.
--- @param name string
function M.disable(name)
  local plugin = M.get(name)

  if not plugin then
    return
  end

  if plugin.status == 'loaded' then
    error(('`%s` is already loaded'):format(name), 2)
  end

  plugin:_cancel()
  plugin.status = 'disabled'
end

--- Load every pending plugin, or register its triggers if deferred. Configs
--- run after the vimrc finishes.
function M.load()
  for _, plugin in ipairs(plugins) do
    if plugin.status == 'pending' then
      if plugin.defer then
        plugin:_wait()
      else
        plugin:_activate()
      end
    end
  end
end

return M
