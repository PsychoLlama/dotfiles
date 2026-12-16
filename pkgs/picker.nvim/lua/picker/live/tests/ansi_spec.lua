local ansi = require('picker.live.ansi')

describe('picker.live.ansi', function()
  it('separates text from color', function()
    local plain, colored =
      ansi.parse('\27[0ma\27[0m:\27[0m\27[1m\27[31mbc\27[0md\27[32me\27[m')

    assert.equal('a:bcde', plain)
    assert.same({ { first = 2, last = 4 }, { first = 5, last = 6 } }, colored)
  end)
end)
