local diff = require('git.diff')
local support = require('git.tests.support')

describe('git.diff.files', function()
  local snapshot

  before_each(function()
    snapshot = assert:snapshot()
  end)

  after_each(function()
    snapshot:revert()
  end)

  it('returns what happened to each file', function()
    support.stub_git({ diff = 'A\0new file\0M\0lua/a.lua\0D\0gone\0' })

    assert.same({
      { path = 'new file', status = 'added' },
      { path = 'lua/a.lua', status = 'modified' },
      { path = 'gone', status = 'deleted' },
    }, diff.files())
  end)

  it('includes where a renamed file came from', function()
    support.stub_git({ diff = 'R087\0old\0new\0M\0other\0' })

    assert.same({
      { path = 'new', status = 'renamed', previous_path = 'old' },
      { path = 'other', status = 'modified' },
    }, diff.files())
  end)

  it('returns nothing when nothing changed', function()
    support.stub_git({ diff = '' })

    assert.same({}, diff.files({ from = 'abc', paths = { 'a.lua' } }))
  end)

  it('adds untracked files on request', function()
    support.stub_git({
      diff = 'M\0a.lua\0',
      status = ' M a.lua\0?? new file\0',
    })

    assert.same({
      { path = 'a.lua', status = 'modified' },
      { path = 'new file', status = 'untracked' },
    }, diff.files({ untracked = true }))
  end)

  it('passes errors along', function()
    support.stub_git({})

    local files, err = diff.files()

    assert.is_nil(files)
    assert.equal('command_failed', err and err.code)
  end)
end)
