local layout = require('pick.ui.layout')

describe('pick.ui.layout', function()
  it('fills the screen, borders included', function()
    local areas = layout.compute(80, 24)

    assert.same({ row = 0, col = 0, width = 78, height = 19 }, areas.results)
    assert.same({ row = 21, col = 0, width = 78, height = 1 }, areas.prompt)
  end)

  it('never shrinks to nothing', function()
    local areas = layout.compute(1, 1)

    assert.equal(1, areas.results.height)
    assert.equal(1, areas.results.width)
  end)
end)
