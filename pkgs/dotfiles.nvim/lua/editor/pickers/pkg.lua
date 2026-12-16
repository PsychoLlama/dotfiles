--- @param plugin core.pkg.Plugin
--- @return string?
local function config_file(plugin)
  local config = plugin.config

  if type(config) == 'string' and vim.uv.fs_stat(config) then
    return config
  end
end

--- @param path string
local function edit(path)
  vim.cmd.edit(vim.fn.fnameescape(path))
end

--- @type picker.Picker<core.pkg.Plugin>
return {
  name = 'pkg',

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
    local config = config_file(plugin)

    if not config then
      return { lines = { 'No config file' } }
    end

    return require('picker').previews.file({ path = config })
  end,

  actions = {
    config = function(plugin)
      local config = config_file(plugin)

      if config then
        edit(config)
      else
        vim.notify(
          ('`%s` has no config file'):format(plugin.name),
          vim.log.levels.WARN
        )
      end
    end,

    source = function(plugin)
      edit(plugin.source)
    end,
  },

  keys = {
    n = { ['<cr>'] = 'config', ['<c-s>'] = 'source' },
    i = { ['<cr>'] = 'config', ['<c-s>'] = 'source' },
  },
}
