local grep = require('pick.pickers.grep')

describe('pick.pickers.grep', function()
  local line = 'src/a:b.lua\0' .. '12:5:    local x = 1:2:3'

  it('points at the match', function()
    assert.same({
      path = '/root/src/a:b.lua',
      line = 12,
      column = 5,
      text = '    local x = 1:2:3',
    }, grep.source.parse(line, { cwd = '/root' }))
  end)

  it('trims indentation, keeping track of the offset', function()
    local content = grep.format(line)[2]

    assert.equal('local x = 1:2:3', content.text)
    assert.equal(content.text, line:sub(content.offset + 1))
  end)

  it('searches for nothing without a query', function()
    assert.is_nil(grep.source.live('', { cwd = '/' }))
  end)
end)
