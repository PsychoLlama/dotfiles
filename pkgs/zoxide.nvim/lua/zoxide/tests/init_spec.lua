local zoxide = require('zoxide')

describe('zoxide', function()
  it('loads', function()
    assert.is_table(zoxide)
  end)
end)
