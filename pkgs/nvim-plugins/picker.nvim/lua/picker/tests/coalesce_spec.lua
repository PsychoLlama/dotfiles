local coalesce = require('picker.coalesce')

describe('picker.coalesce', function()
  it('collapses calls made during a run into one more', function()
    local runs = 0
    local finish
    local trigger = coalesce(function()
      runs = runs + 1
      vim.async.await(function(done)
        finish = done
      end)
    end)

    trigger()
    trigger()
    trigger()
    assert.equal(1, runs)

    finish()
    assert.is_true(vim.wait(100, function()
      return runs == 2
    end))

    local last = finish
    last()
    vim.wait(10)
    assert.equal(2, runs)
  end)
end)
