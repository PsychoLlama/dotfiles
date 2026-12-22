local path = require('statusline').components.path

describe('statusline.components.path', function()
  local cwd = vim.fn.getcwd()
  local dir

  before_each(function()
    dir = vim.uv.fs_realpath(vim.fn.tempname():match('^(.*)/'))
      .. '/statusline-path'
    vim.fn.mkdir(dir .. '/one/two', 'p')
    vim.cmd.cd(dir)
  end)

  after_each(function()
    vim.cmd('silent! %bwipeout!')
    vim.cmd.cd(cwd)
    vim.fn.delete(dir, 'rf')
  end)

  local function context()
    return {
      win = vim.api.nvim_get_current_win(),
      buf = vim.api.nvim_get_current_buf(),
      active = true,
      width = 80,
    }
  end

  it('is relative to the working directory', function()
    vim.cmd.edit('one/two/file.txt')
    assert.equal('one/two/file.txt', path.render(context()))
  end)

  it('abbreviates the home directory', function()
    vim.cmd.edit('~/some-file.txt')
    assert.equal('~/some-file.txt', path.render(context()))
  end)

  it('shows directories that are their own working directory', function()
    vim.api.nvim_buf_set_name(0, dir .. '/one/')
    vim.bo.buftype = 'nofile'
    vim.cmd.bcd(dir .. '/one')
    assert.equal('one/', path.render(context()))

    vim.cmd.enew()
    vim.bo.buftype = 'nofile'
    vim.api.nvim_buf_set_name(0, dir .. '/')
    vim.cmd.bcd(dir)
    assert.equal(vim.fn.fnamemodify(dir .. '/', ':~'), path.render(context()))
  end)

  it('drops leading directories to fit', function()
    vim.cmd.edit('first/two/file.txt')

    assert.equal('first/two/file.txt', path.shrink(context(), 18))
    assert.equal('.../two/file.txt', path.shrink(context(), 17))
    assert.equal('.../file.txt', path.shrink(context(), 15))
  end)

  it('always keeps the file name', function()
    vim.cmd.edit('one/two/file.txt')

    assert.equal('.../file.txt', path.shrink(context(), 12))
    assert.equal('file.txt', path.shrink(context(), 11))
    assert.equal('file.txt', path.shrink(context(), 0))
  end)

  it('keeps flags when shrinking', function()
    vim.cmd.edit('one/two/file.txt')
    vim.bo.modified = true
    vim.bo.readonly = true

    assert.equal('one/two/file.txt [+][-]', path.render(context()))
    assert.equal('.../file.txt [+][-]', path.shrink(context(), 19))
  end)

  it('has options', function()
    local custom = path.with({ unnamed = 'scratch', ellipsis = '…' })
    assert.equal('scratch', custom.render(context()))

    vim.cmd.edit('one/two/file.txt')
    assert.equal('…/file.txt', custom.shrink(context(), 10))
  end)
end)
