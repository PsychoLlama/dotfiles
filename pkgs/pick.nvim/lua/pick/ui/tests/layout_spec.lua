local layout = require('pick.ui.layout')

describe('pick.ui.layout', function()
  it('fills the screen, borders included', function()
    local areas = layout.compute(80, 24, true)

    assert.same({ row = 0, col = 0, width = 78, height = 19 }, areas.results)
    assert.same({ row = 21, col = 0, width = 78, height = 1 }, areas.prompt)
  end)

  it('makes room for a preview on tall screens', function()
    local areas = layout.compute(80, 40, true)

    assert.equal(0, areas.preview.row)
    assert.equal(areas.preview.height + 2, areas.results.row)
    assert.equal(
      areas.results.row + areas.results.height + 2,
      areas.prompt.row
    )
    assert.equal(40, areas.prompt.row + 3)

    assert.is_nil(layout.compute(80, 40, false).preview)
    assert.is_nil(layout.compute(80, 39, true).preview)
  end)

  it('never shrinks to nothing', function()
    local areas = layout.compute(1, 1, true)

    assert.equal(1, areas.results.height)
    assert.equal(1, areas.results.width)
  end)
end)
