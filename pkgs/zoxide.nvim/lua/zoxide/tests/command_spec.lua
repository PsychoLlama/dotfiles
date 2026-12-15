local stub = require('luassert.stub')

local here = vim.fs.dirname(debug.getinfo(1, 'S').source:sub(2))
local plugin_file =
  vim.fs.normalize(vim.fs.joinpath(here, '../../../plugin/zoxide.lua'))

describe(':Z', function()
  before_each(function()
    package.loaded['zoxide'] = nil
    vim.cmd.source(plugin_file)
  end)

  it('does not load the plugin when defined', function()
    assert.is_nil(package.loaded['zoxide'])
  end)

  it('forwards each pattern to `jump`', function()
    local jump = stub(require('zoxide'), 'jump')

    vim.cmd('Z dot nvim')

    assert.stub(jump).was.called_with({ 'dot', 'nvim' })
  end)
end)
