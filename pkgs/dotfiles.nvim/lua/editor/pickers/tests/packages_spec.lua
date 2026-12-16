local loader = require('core.pkg._loader')
local packages = require('editor.pickers.packages')
local pkg = require('core.pkg')

describe('editor.pickers.packages', function()
  local list_active = pkg.list_active

  after_each(function()
    loader.set_manifest({})
    pkg.list_active = list_active
  end)

  it('lists deferred plugins, preferring active versions', function()
    loader.set_manifest({
      { name = 'b', source = '/store/b', type = 'pack', opts = {} },
      { name = 'a', source = '/store/a', type = 'pack', opts = {} },
    })

    --- @diagnostic disable-next-line: duplicate-set-field
    pkg.list_active = function()
      return { { name = 'b', source = '/local/b', type = 'path', opts = {} } }
    end

    local sources = vim.tbl_map(function(plugin)
      return plugin.source
    end, packages.source.items({ cwd = '/' }))

    assert.same({ '/store/a', '/local/b' }, sources)
  end)
end)
