local driver = require('zoxide.driver')
local jump = require('zoxide.jump')
local stub = require('luassert.stub')

describe('zoxide.jump', function()
  local snapshot
  local origin
  local notify

  --- @param paths string[]?
  --- @param err string?
  local function use_driver(paths, err)
    driver.set({
      query = function()
        return paths, err
      end,
    })
  end

  before_each(function()
    snapshot = assert:snapshot()
    origin = vim.fn.getcwd()
    notify = stub(vim, 'notify')
  end)

  after_each(function()
    snapshot:revert()
    driver.set(nil)
    vim.cmd.cd(vim.fn.fnameescape(origin))
  end)

  it('opens the best match and makes it the working directory', function()
    local best = vim.fn.tempname()
    vim.fn.mkdir(best)
    best = assert(vim.uv.fs_realpath(best))
    use_driver({ best, '/somewhere/else' })

    jump.run({ 'dot' })

    assert.equal(best, vim.fn.getcwd())
    assert.equal(best, vim.fs.normalize(vim.api.nvim_buf_get_name(0)))
  end)

  it('warns and stays put when nothing matches', function()
    use_driver({})

    jump.run({ 'dot', 'nvim' })

    assert.stub(notify).was.called(1)
    assert.matches('no match for dot nvim', notify.calls[1].refs[1])
    assert.equal(origin, vim.fn.getcwd())
  end)

  it('warns with the driver error when the lookup fails', function()
    use_driver(nil, '`zoxide` is not installed')

    jump.run({ 'dot' })

    assert.matches('not installed', notify.calls[1].refs[1])
    assert.equal(origin, vim.fn.getcwd())
  end)
end)
