--- @type picker.Picker<vim.lsp.Config>
return {
  name = 'lsp',

  source = {
    items = function()
      local servers = vim.lsp.get_configs({ enabled = true })
      table.sort(servers, function(a, b)
        return a.name < b.name
      end)

      return servers
    end,

    text = function(server)
      return server.name
    end,
  },

  preview = function(server)
    return { lines = vim.split(vim.inspect(server), '\n'), filetype = 'lua' }
  end,

  actions = {
    restart = function(server)
      if #vim.lsp.get_clients({ name = server.name }) > 0 then
        vim.cmd.lsp({ 'restart', server.name })
      else
        vim.notify(('`%s` is not running'):format(server.name))
      end
    end,

    -- Every server shares one log. The newest entries are last.
    logs = function()
      require('picker').actions.file.open({
        path = vim.lsp.log.get_filename(),
      })
      vim.cmd.normal({ 'G', bang = true })
    end,
  },

  keys = {
    n = { ['<cr>'] = 'restart', ['<c-l>'] = 'logs' },
    i = { ['<cr>'] = 'restart', ['<c-l>'] = 'logs' },
  },
}
