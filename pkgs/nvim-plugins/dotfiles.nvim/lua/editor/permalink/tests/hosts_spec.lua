local hosts = require('editor.permalink.hosts')

describe('editor.permalink.hosts', function()
  --- @param host string
  --- @param lines? [integer, integer]
  --- @param path? string
  local function url(host, lines, path)
    return hosts.url(
      { protocol = 'ssh', host = host, path = 'o/r' },
      { commit = 'abc', path = path or 'a.lua', lines = lines }
    )
  end

  it('links to a file', function()
    assert.equal('https://github.com/o/r/blob/abc/a.lua', url('github.com'))
    assert.equal('https://gitlab.com/o/r/-/blob/abc/a.lua', url('gitlab.com'))
  end)

  it('links to a line', function()
    assert.equal(
      'https://github.com/o/r/blob/abc/a.lua#L3',
      url('github.com', { 3, 3 })
    )
    assert.equal(
      'https://gitlab.com/o/r/-/blob/abc/a.lua#L3',
      url('gitlab.com', { 3, 3 })
    )
  end)

  it('links to a range', function()
    assert.equal(
      'https://github.com/o/r/blob/abc/a.lua#L3-L9',
      url('github.com', { 3, 9 })
    )
    assert.equal(
      'https://gitlab.com/o/r/-/blob/abc/a.lua#L3-9',
      url('gitlab.com', { 3, 9 })
    )
  end)

  it('escapes the path', function()
    assert.equal(
      'https://github.com/o/r/blob/abc/a%20dir/b%23.lua',
      url('github.com', nil, 'a dir/b#.lua')
    )
  end)

  it('returns nothing for an unknown host', function()
    assert.is_nil(url('example.com'))
  end)
end)
