local git_remote = require('git.remote')
local permalink = require('editor.permalink')
local stub = require('luassert.stub')

describe('editor.permalink', function()
  local snapshot

  --- @param name string
  --- @param host? string
  --- @return git.Remote
  local function remote(name, host)
    return {
      name = name,
      url = 'url-of-' .. name,
      address = host
        and { protocol = 'ssh', host = host, path = name .. '/r' },
    }
  end

  --- @param remotes git.Remote[]
  local function stub_remotes(remotes)
    stub(git_remote, 'list', function()
      return remotes
    end)
  end

  before_each(function()
    snapshot = assert:snapshot()

    stub(vim.uv, 'fs_realpath', function(path)
      return path
    end)
    stub(vim.fs, 'root', function()
      return '/repo'
    end)
    stub(git_remote, 'published_commit', function(name)
      return name .. '-commit'
    end)
  end)

  after_each(function()
    snapshot:revert()
  end)

  it('prefers `origin`', function()
    stub_remotes({
      remote('fork', 'github.com'),
      remote('origin', 'github.com'),
    })

    assert.equal(
      'https://github.com/origin/r/blob/origin-commit/lua/a.lua#L3-L9',
      permalink.url('/repo/lua/a.lua', { 3, 9 })
    )
  end)

  it('settles for the only remote', function()
    stub_remotes({ remote('fork', 'github.com') })

    assert.equal(
      'https://github.com/fork/r/blob/fork-commit/a.lua',
      permalink.url('/repo/a.lua')
    )
  end)

  --- @param message string
  local function assert_fails(message)
    local url, err = permalink.url('/repo/a.lua')

    assert.is_nil(url)
    assert.equal(message, err)
  end

  it('refuses to guess between remotes', function()
    stub_remotes({ remote('a', 'github.com'), remote('b', 'github.com') })

    assert_fails('None of the remotes are named `origin`.')
  end)

  it('reports having no remotes', function()
    stub_remotes({})

    assert_fails('This repository has no remotes.')
  end)

  it('reports an unknown host', function()
    stub_remotes({ remote('origin') })

    assert_fails("Don't know how to link to `url-of-origin`.")
  end)

  it('passes git errors along', function()
    stub(git_remote, 'list', function()
      return nil, { code = 'command_failed', message = 'oh no' }
    end)

    assert_fails('oh no')
  end)
end)
