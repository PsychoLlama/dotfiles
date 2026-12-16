--- @type picker.Picker<vim.lsp.Config>
return {
  name = 'servers',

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
  },

  keys = {
    n = { ['<cr>'] = 'restart' },
    i = { ['<cr>'] = 'restart' },
  },
}
