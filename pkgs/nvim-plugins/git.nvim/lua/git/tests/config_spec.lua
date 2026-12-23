local cli = require('git.cli')
local config = require('git.config')
local stub = require('luassert.stub')
local support = require('git.tests.support')

describe('git.config.get', function()
  local snapshot

  before_each(function()
    snapshot = assert:snapshot()
  end)

  after_each(function()
    snapshot:revert()
  end)

  it('returns the value', function()
    support.stub_git({ config = 'Some One\n' })

    assert.equal('Some One', config.get('user.name'))
  end)

  it('reports a missing setting', function()
    stub(cli, 'run', function()
      return nil, cli.error('command_failed', '')
    end)

    local value, err = config.get('user.name')

    assert.is_nil(value)
    assert.equal('not_configured', err and err.code)
  end)
end)
