local driver = require('zoxide.driver')
local query = require('zoxide.query')

describe('zoxide.query', function()
  after_each(function()
    driver.set(nil)
  end)

  it('rejects an empty pattern list before reaching the driver', function()
    driver.set({
      query = function()
        error('the driver should not be consulted')
      end,
    })

    assert.has_error(function()
      query.run({})
    end, 'zoxide: expected at least one pattern')
  end)
end)
