local status = require('git.status')
local support = require('git.tests.support')

describe('git.status.files', function()
  local snapshot

  before_each(function()
    snapshot = assert:snapshot()
  end)

  after_each(function()
    snapshot:revert()
  end)

  it('separates staged changes from unstaged ones', function()
    support.stub_git({
      status = 'M  a.lua\0 M b.lua\0MM c.lua\0 A d.lua\0?? new file\0',
    })

    assert.same({
      { path = 'a.lua', staged = 'modified' },
      { path = 'b.lua', unstaged = 'modified' },
      { path = 'c.lua', staged = 'modified', unstaged = 'modified' },
      { path = 'd.lua', unstaged = 'added' },
      { path = 'new file', unstaged = 'untracked' },
    }, status.files())
  end)

  it('includes where a renamed file came from', function()
    support.stub_git({ status = 'RM new\0old\0D  gone\0' })

    assert.same({
      {
        path = 'new',
        staged = 'renamed',
        unstaged = 'modified',
        previous_path = 'old',
      },
      { path = 'gone', staged = 'deleted' },
    }, status.files())
  end)

  it('recognizes every kind of conflict', function()
    support.stub_git({ status = 'UU a\0AA b\0DU c\0' })

    assert.same({
      { path = 'a', unstaged = 'unmerged' },
      { path = 'b', unstaged = 'unmerged' },
      { path = 'c', unstaged = 'unmerged' },
    }, status.files())
  end)

  it('passes errors along', function()
    support.stub_git({})

    local files, err = status.files()

    assert.is_nil(files)
    assert.equal('command_failed', err and err.code)
  end)
end)
