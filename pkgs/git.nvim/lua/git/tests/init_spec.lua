local git = require('git')

describe('git', function()
  it('loads', function()
    assert.is_table(git)
  end)
end)
