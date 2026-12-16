local format = require('pick.format')
local row = require('pick.ui.row')

describe('pick.ui.row', function()
  --- @param text string
  --- @param ... integer[] First and last byte of each match.
  --- @return pick.Row
  local function to_row(text, ...)
    local matches = vim.tbl_map(function(match)
      return { first = match[1], last = match[2] }
    end, { ... })

    return { index = 1, text = text, matches = matches }
  end

  it('renders the candidate as is by default', function()
    local line, highlights = row.render(to_row('abc', { 0, 1 }, { 2, 3 }))

    assert.equal('abc', line)
    assert.same({
      { group = 'PickMatch', first = 0, last = 1 },
      { group = 'PickMatch', first = 2, last = 3 },
    }, highlights)
  end)

  it('follows matches into rearranged segments', function()
    local line, highlights =
      row.render(to_row('dir/xyz', { 0, 1 }, { 3, 5 }), format.path)

    assert.equal('xyz  dir/', line)
    assert.same({
      { group = 'PickMatch', first = 0, last = 1 },
      { group = 'PickDirectory', first = 5, last = 9 },
      { group = 'PickMatch', first = 5, last = 6 },
      { group = 'PickMatch', first = 8, last = 9 },
    }, highlights)
  end)

  it('flattens line breaks', function()
    assert.equal('a b', (row.render(to_row('a\nb'))))
  end)
end)
