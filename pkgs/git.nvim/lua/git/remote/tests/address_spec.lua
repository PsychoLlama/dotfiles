local address = require('git.remote.address')

describe('git.remote.address', function()
  it('understands every way to spell a URL', function()
    for url, protocol in pairs({
      ['git@github.com:owner/repo.git'] = 'ssh',
      ['github.com:owner/repo'] = 'ssh',
      ['ssh://git@GitHub.com:22/owner/repo.git'] = 'ssh',
      ['https://github.com/owner/repo'] = 'https',
      ['https://github.com/owner/repo.git/'] = 'https',
      ['https://user:token@github.com/owner/repo.git'] = 'https',
    }) do
      assert.same(
        { protocol = protocol, host = 'github.com', path = 'owner/repo' },
        address.parse(url),
        url
      )
    end
  end)

  it('ignores local paths', function()
    assert.is_nil(address.parse('/srv/repo.git'))
    assert.is_nil(address.parse('../repo.git'))
    assert.is_nil(address.parse('file:///srv/repo.git'))
  end)
end)
