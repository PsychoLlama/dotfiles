local cli = require('git.cli')
local commit = require('git.commit')
local stub = require('luassert.stub')

describe('git.commit.show', function()
  local snapshot
  local args --- @type string[]

  before_each(function()
    snapshot = assert:snapshot()
    stub(cli, 'run', function(given)
      args = given
      return 'commit abc'
    end)
  end)

  after_each(function()
    snapshot:revert()
  end)

  it('shows the entire commit by default', function()
    assert.equal('commit abc', commit.show('abc'))
    assert.same({ 'abc', '--' }, vim.list_slice(args, #args - 1))
    assert.is_false(vim.list_contains(args, '--follow'))
  end)

  it('follows a path through renames', function()
    commit.show('abc', { path = 'a.lua' })

    assert.same(
      { '--follow', 'abc', '--', 'a.lua' },
      vim.list_slice(args, #args - 3)
    )
  end)
end)
