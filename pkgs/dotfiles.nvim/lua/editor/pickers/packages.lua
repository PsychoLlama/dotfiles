--- @param plugin core.pkg.Plugin
--- @return string?
local function config_file(plugin)
  local config = plugin.config
  return type(config) == 'string' and config or nil
end

--- @param path string
local function edit(path)
  vim.cmd.edit(vim.fn.fnameescape(path))
end

--- @type picker.Picker<core.pkg.Plugin>
return {
  name = 'packages',

  source = {
    items = function()
      local pkg = require('core.pkg')
      local plugins = {}

      -- Active plugins can override bundled ones.
      for _, plugin in ipairs(pkg.list_bundled()) do
        plugins[plugin.name] = plugin
      end

      for _, plugin in ipairs(pkg.list_active()) do
        plugins[plugin.name] = plugin
      end

      local sorted = vim.tbl_values(plugins)
      table.sort(sorted, function(a, b)
        return a.name < b.name
      end)

      return sorted
    end,

    text = function(plugin)
      return plugin.name
    end,
  },

  preview = function(plugin)
    local previews = require('picker').previews
    local config = config_file(plugin)

    if config then
      return previews.file({ path = config })
    end

    return previews.directory({ path = plugin.source })
  end,

  actions = {
    open = function(plugin)
      edit(config_file(plugin) or plugin.source)
    end,

    source = function(plugin)
      edit(plugin.source)
    end,
  },

  keys = {
    n = { ['<c-s>'] = 'source' },
    i = { ['<c-s>'] = 'source' },
  },
}
