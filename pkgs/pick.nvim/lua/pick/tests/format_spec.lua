local format = require('pick.format')

describe('pick.format', function()
  it('puts the name before the directory', function()
    assert.same({
      { text = 'c.lua', offset = 4 },
      { text = '  ' },
      { text = 'a/b/', offset = 0, hl = 'PickDirectory' },
    }, format.path('a/b/c.lua'))
  end)

  it('treats a trailing slash as part of the name', function()
    assert.equal('b/', format.path('a/b/')[1].text)
  end)

  it('leaves bare names alone', function()
    assert.same({ { text = 'a.lua', offset = 0 } }, format.path('a.lua'))
  end)
end)
