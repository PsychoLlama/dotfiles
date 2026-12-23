local page = require('picker.fzf.page')

describe('picker.fzf.page', function()
  it('converts character positions to byte ranges', function()
    local parsed = page.parse(
      vim.json.encode({
        matchCount = 1,
        totalCount = 5,
        reading = false,
        progress = 100,
        matches = {
          { index = 3, text = 'éab c', positions = { 0, 1, 4 } },
        },
      }),
      'éac'
    )

    assert.same({
      query = 'éac',
      matched = 1,
      total = 5,
      loading = false,
      rows = {
        {
          index = 4,
          text = 'éab c',
          matches = { { first = 0, last = 3 }, { first = 5, last = 6 } },
        },
      },
    }, parsed)
  end)

  it('recognizes rows that belong to another query', function()
    assert.is_true(page.could_match('abc', 3))
    assert.is_false(page.could_match('abc', 1))
    assert.is_false(page.could_match('a', 3))
    assert.is_false(page.could_match('', 1))
  end)

  it('accounts for search syntax', function()
    assert.is_true(page.could_match('', 0))
    assert.is_true(page.could_match('!abc', 0))
    assert.is_true(page.could_match("^ab 'cd$ !ef", 4))
    assert.is_true(page.could_match('abc bcd', 4))
    assert.is_true(page.could_match('abc | d', 1))
    assert.is_true(page.could_match([[a\ b]], 3))
  end)
end)
