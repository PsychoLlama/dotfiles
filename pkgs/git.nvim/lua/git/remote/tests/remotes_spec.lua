local remote = require('git.remote')
local support = require('git.remote.tests.support')

describe('git.remote', function()
  local snapshot

  local ORIGIN = {
    name = 'origin',
    url = 'git@github.com:me/repo.git',
    address = { protocol = 'ssh', host = 'github.com', path = 'me/repo' },
  }
  local UPSTREAM = {
    name = 'upstream',
    url = 'https://github.com/them/repo',
    address = { protocol = 'https', host = 'github.com', path = 'them/repo' },
  }

  --- Print remotes the way `git remote --verbose` does.
  --- @param remotes git.Remote[]
  local function verbose(remotes)
    local output = ''
    for _, entry in ipairs(remotes) do
      output = output
        .. ('%s\t%s (fetch)\n'):format(entry.name, entry.url)
        .. ('%s\tpush-url (push)\n'):format(entry.name)
    end

    return output
  end

  before_each(function()
    snapshot = assert:snapshot()
  end)

  after_each(function()
    snapshot:revert()
  end)

  describe('list', function()
    it('returns the fetch URL of each remote', function()
      support.stub_git({ remote = verbose({ ORIGIN, UPSTREAM }) })

      assert.same({ ORIGIN, UPSTREAM }, remote.list())
    end)

    it('returns nothing when there are no remotes', function()
      support.stub_git({ remote = '' })

      assert.same({}, remote.list())
    end)

    it('tolerates partial clones and remotes without a URL', function()
      support.stub_git({
        remote = 'empty\t\norigin\t/srv/repo (fetch) [blob:none]\n',
      })

      assert.same({ { name = 'origin', url = '/srv/repo' } }, remote.list())
    end)

    it('passes errors along', function()
      support.stub_git({})

      local remotes, err = remote.list()

      assert.is_nil(remotes)
      assert.equal('command_failed', err and err.code)
    end)
  end)

  describe('get', function()
    it('finds a remote by name', function()
      support.stub_git({ remote = verbose({ ORIGIN, UPSTREAM }) })

      assert.same(UPSTREAM, remote.get('upstream'))
    end)

    it('reports an unknown name', function()
      support.stub_git({ remote = verbose({ ORIGIN }) })

      local found, err = remote.get('nope')

      assert.is_nil(found)
      assert.equal('no_remote', err and err.code)
    end)
  end)
end)
