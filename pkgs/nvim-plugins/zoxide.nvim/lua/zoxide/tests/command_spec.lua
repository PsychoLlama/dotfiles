local stub = require('luassert.stub')

local here = vim.fs.dirname(debug.getinfo(1, 'S').source:sub(2))
local plugin_file =
  vim.fs.normalize(vim.fs.joinpath(here, '../../../plugin/zoxide.lua'))

describe(':Z', function()
  before_each(function()
    package.loaded['zoxide'] = nil
    vim.cmd.source(plugin_file)
  end)

  after_each(function()
    require('zoxide.driver').set(nil)
  end)

  it('does not load the plugin when defined', function()
    assert.is_nil(package.loaded['zoxide'])
  end)

  it('forwards each pattern to `jump`', function()
    local jump = stub(require('zoxide'), 'jump')

    vim.cmd('Z dot nvim')

    assert.stub(jump).was.called_with({ 'dot', 'nvim' })
  end)

  describe('completion', function()
    before_each(function()
      require('zoxide.driver').set({
        query = function()
          return {
            { path = '/a/dotfiles', score = 2 },
            { path = '/b/my dotfiles', score = 1 },
          }
        end,
      })
    end)

    it('suggests the ranked matches for a lone pattern', function()
      assert.same(
        { '/a/dotfiles', '/b/my\\ dotfiles' },
        vim.fn.getcompletion('Z dot', 'cmdline')
      )
    end)

    it('suggests nothing beside other patterns', function()
      assert.same({}, vim.fn.getcompletion('Z dot nv', 'cmdline'))
    end)
  end)
end)
