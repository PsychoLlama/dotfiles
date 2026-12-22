local statusline = require('statusline')

describe('statusline', function()
  it('loads', function()
    assert.is_table(statusline)
  end)
end)
