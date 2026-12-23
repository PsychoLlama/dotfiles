local driver = require('zoxide.driver')
local jump = require('zoxide.jump')
local stub = require('luassert.stub')

describe('zoxide.jump', function()
  local snapshot
  local origin
  local notify

  --- @param matches zoxide.Match[]?
  --- @param err string?
  local function use_driver(matches, err)
    driver.set({
      query = function()
        return matches, err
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

  --- @param name? string Appended to the directory's name.
  --- @return string path A directory that exists.
  local function make_dir(name)
    local dir = vim.fn.tempname() .. (name or '')
    vim.fs.mkdir(dir)

    return assert(vim.uv.fs_realpath(dir))
  end

  it('opens the best match and makes it the working directory', function()
    local best = make_dir()
    use_driver({
      { path = best, score = 2 },
      { path = '/somewhere/else', score = 1 },
    })

    jump.run({ 'dot' })

    assert.equal(best, vim.fn.getcwd())
    assert.equal(best, vim.fs.normalize(vim.api.nvim_buf_get_name(0)))
  end)

  it('does not expand special characters in the path', function()
    local best = make_dir(' %odd #dir')
    use_driver({ { path = best, score = 1 } })

    jump.run({ 'odd' })

    assert.equal(best, vim.fn.getcwd())
    assert.equal(best, vim.fs.normalize(vim.api.nvim_buf_get_name(0)))
  end)

  it('takes a lone existing directory literally', function()
    local dir = make_dir()
    use_driver(nil, 'the driver should not be consulted')

    jump.run({ dir })

    assert.equal(dir, vim.fn.getcwd())
    assert.stub(notify).was.not_called()
  end)

  it('warns and stays put when nothing matches', function()
    use_driver({})

    jump.run({ 'dot', 'nvim' })

    assert.stub(notify).was.called(1)
    assert.matches('no match for dot nvim', notify.calls[1].refs[1])
    assert.equal(origin, vim.fn.getcwd())
  end)

  it('warns with the driver error when the lookup fails', function()
    use_driver(nil, 'could not run `zoxide`')

    jump.run({ 'dot' })

    assert.matches('could not run', notify.calls[1].refs[1])
    assert.equal(origin, vim.fn.getcwd())
  end)
end)
