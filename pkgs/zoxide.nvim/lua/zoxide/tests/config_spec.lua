local config = require('zoxide.config')

describe('zoxide.config', function()
  after_each(function()
    config.set()
  end)

  it('defaults to `zoxide` on the path', function()
    config.set()

    assert.equal('zoxide', config.get().exe)
  end)

  it('accepts an explicit executable', function()
    config.set({ exe = '/opt/bin/zoxide' })

    assert.equal('/opt/bin/zoxide', config.get().exe)
  end)
end)
