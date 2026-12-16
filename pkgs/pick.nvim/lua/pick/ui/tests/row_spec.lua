local format = require('pick.format')
local row = require('pick.ui.row')

describe('pick.ui.row', function()
  it('renders the candidate as is by default', function()
    local line, highlights =
      row.render({ text = 'abc', positions = { 0, 2 } })

    assert.equal('abc', line)
    assert.same({
      { group = 'PickMatch', first = 0, last = 1 },
      { group = 'PickMatch', first = 2, last = 3 },
    }, highlights)
  end)

  it('follows matches into rearranged segments', function()
    local line, highlights =
      row.render({ text = 'dir/x', positions = { 0, 4 } }, format.path)

    assert.equal('x  dir/', line)
    assert.same({
      { group = 'PickMatch', first = 0, last = 1 },
      { group = 'PickDirectory', first = 3, last = 7 },
      { group = 'PickMatch', first = 3, last = 4 },
    }, highlights)
  end)

  it('converts characters to bytes', function()
    local _, highlights = row.render({ text = 'éa', positions = { 0, 1 } })

    assert.same({
      { group = 'PickMatch', first = 0, last = 2 },
      { group = 'PickMatch', first = 2, last = 3 },
    }, highlights)
  end)

  it('flattens line breaks', function()
    assert.equal('a b', (row.render({ text = 'a\nb', positions = {} })))
  end)
end)
