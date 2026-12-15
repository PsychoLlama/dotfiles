local M = {}

--- @class core.pkg.Plugin
--- @field type 'pack' | 'path' Loading strategy
--- @field name string Unique plugin name
--- @field source string Path to the plugin's source code
--- @field config nil | string | core.pkg.ConfigHook Optional config file or function
--- @field opts table Given options if the config returns a function
--- @field defer nil | core.pkg.DeferSpec Lazy-loading triggers
--- @type core.pkg.Plugin[]
local plugin_manifest = {}

--- Set the plugin manifest
--- @param manifest core.pkg.Plugin[]
function M.set_manifest(manifest)
  plugin_manifest = manifest
end

--- Get the plugin manifest
function M.get_manifest()
  return plugin_manifest
end

--- Put a plugin on the runtime path.
---
--- During startup this only registers the plugin: Neovim sources `plugin/`
--- files for everything on the runtime path once `init.lua` finishes, and
--- sourcing them here as well would run each one twice. Afterwards nothing
--- else will, so `:packadd` sources them itself.
--- @param plugin core.pkg.Plugin
function M.add_to_runtime(plugin)
  if plugin.type == 'pack' then
    vim.cmd.packadd({ plugin.name, bang = vim.v.vim_did_init == 0 })
    return
  end

  vim.opt.runtimepath:prepend(plugin.source)
  local after = vim.fs.joinpath(plugin.source, 'after')

  if vim.fn.isdirectory(after) == 1 then
    vim.opt.runtimepath:append(after)
  end
end

--- @alias core.pkg.ConfigHook fun(opts: table): unknown
--- Load config files for all active plugins (non-deferred only).
function M.eval_configs()
  local plugins = require('core.pkg').list_active()

  for _, plugin in ipairs(plugins) do
    -- Skip deferred plugins - their configs run when they load
    if not plugin.defer and plugin.config then
      --- @type string | core.pkg.ConfigHook
      local callback = plugin.config

      if type(callback) == 'string' then
        callback = dofile(callback)
      end

      if type(callback) == 'function' then
        callback(plugin.opts)
      end
    end
  end
end

return M
