--- @class picker.Buffer: picker.File
--- @field buffer integer

--- @type picker.Picker<picker.Buffer>
return {
  name = 'buffers',

  source = {
    ranking = 'path',

    items = function()
      local current = vim.api.nvim_get_current_buf()
      local buffers = vim.tbl_filter(function(info)
        return info.bufnr ~= current
      end, vim.fn.getbufinfo({ buflisted = 1 }))

      table.sort(buffers, function(a, b)
        return a.lastused > b.lastused
      end)

      return vim.tbl_map(function(info)
        return { buffer = info.bufnr, path = info.name }
      end, buffers)
    end,

    text = function(item)
      return item.path == '' and '[No Name]'
        or vim.fn.fnamemodify(item.path, ':~:.')
    end,
  },

  format = require('picker.format').path,
  preview = require('picker.previews').file,
  actions = require('picker.actions').file,
}
