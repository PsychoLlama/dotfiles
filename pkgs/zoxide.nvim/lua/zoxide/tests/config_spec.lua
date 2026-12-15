local config = require('zoxide.config')
local stub = require('luassert.stub')

describe('zoxide.config', function()
  local snapshot
  local notify

  --- @param installed boolean Whether any executable can be found.
  local function stub_executable(installed)
    return stub(vim.fn, 'executable', function()
      return installed and 1 or 0
    end)
  end

  before_each(function()
    snapshot = assert:snapshot()
    notify = stub(vim, 'notify')
  end)

  after_each(function()
    snapshot:revert()
    config.set()
  end)

  it('defaults to `zoxide` on the path', function()
    stub_executable(true)

    config.set()

    assert.equal('zoxide', config.get().exe)
    assert.stub(notify).was.not_called()
  end)

  it('accepts an explicit executable', function()
    local executable = stub_executable(true)

    config.set({ exe = '/opt/bin/zoxide' })

    assert.equal('/opt/bin/zoxide', config.get().exe)
    assert.stub(executable).was.called_with('/opt/bin/zoxide')
  end)

  it('warns when the executable is missing', function()
    stub_executable(false)

    config.set({ exe = '/opt/bin/zoxide' })

    assert.stub(notify).was.called(1)
  end)
end)
