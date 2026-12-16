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
    return { lines = vim.split(vim.inspect(plugin), '\n'), filetype = 'lua' }
  end,

  actions = {
    open = function(plugin)
      vim.cmd.edit(vim.fn.fnameescape(plugin.source))
    end,
  },
}
