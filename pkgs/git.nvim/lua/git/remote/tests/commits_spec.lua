local remote = require('git.remote')
local support = require('git.remote.tests.support')

describe('git.remote.published_commit', function()
  local snapshot

  before_each(function()
    snapshot = assert:snapshot()
  end)

  after_each(function()
    snapshot:revert()
  end)

  it('returns the current commit when it is published', function()
    support.stub_git({ ['rev-list'] = '', ['rev-parse'] = 'aaa\n' })

    assert.equal('aaa', remote.published_commit('origin'))
  end)

  it('returns what the unpublished commits build on', function()
    support.stub_git({ ['rev-list'] = 'aaa bbb ddd\nbbb ccc\n' })

    assert.equal('ccc', remote.published_commit('origin'))
  end)

  it('reports a branch the remote knows nothing about', function()
    support.stub_git({ ['rev-list'] = 'aaa bbb\nbbb \n' })

    local commit, err = remote.published_commit('origin')

    assert.is_nil(commit)
    assert.equal('not_published', err and err.code)
  end)
end)
