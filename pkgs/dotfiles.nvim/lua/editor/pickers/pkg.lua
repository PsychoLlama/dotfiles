--- @param path string
local function edit(path)
  vim.cmd.edit(vim.fn.fnameescape(path))
end

--- @type picker.Picker<core.pkg.Plugin>
return {
  name = 'pkg',

  source = {
    items = function()
      return require('core.pkg').list()
    end,

    text = function(plugin)
      return plugin.name
    end,
  },

  preview = function(plugin)
    local config = plugin.config

    if not config then
      return { lines = { 'No config file' } }
    end

    return require('picker').previews.file({ path = config })
  end,

  actions = {
    config = function(plugin)
      local config = plugin.config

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
