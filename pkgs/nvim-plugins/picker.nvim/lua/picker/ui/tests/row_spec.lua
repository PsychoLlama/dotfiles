local format = require('picker.format')
local row = require('picker.ui.row')

describe('picker.ui.row', function()
  --- @param text string
  --- @param ... integer[] First and last byte of each match.
  --- @return picker.Row
  local function to_row(text, ...)
    local matches = vim.tbl_map(function(match)
      return { first = match[1], last = match[2] }
    end, { ... })

    return { index = 1, text = text, matches = matches }
  end

  it('follows matches into rearranged segments', function()
    local line, highlights =
      row.render(to_row('dir/xyz', { 0, 1 }, { 3, 5 }), format.path)

    assert.equal('xyz  dir/', line)
    assert.same({
      { group = 'PickerMatch', first = 0, last = 1 },
      { group = 'PickerDirectory', first = 5, last = 9 },
      { group = 'PickerMatch', first = 5, last = 6 },
      { group = 'PickerMatch', first = 8, last = 9 },
    }, highlights)
  end)

  it('flattens line breaks', function()
    assert.equal('a b', (row.render(to_row('a\nb'))))
  end)
end)
