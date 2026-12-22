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

  --- @param content statusline.Content
  --- @return string
  local function text(content)
    assert(type(content) == 'table')

    return vim.iter(content):fold('', function(result, chunk)
      return result .. chunk[1]
    end)
  end

  it('is relative to the working directory', function()
    vim.cmd.edit('one/two/file.txt')
    assert.equal('one/two/file.txt', text(path.render(context())))
  end)

  it('abbreviates the home directory', function()
    vim.cmd.edit('~/some-file.txt')
    assert.equal('~/some-file.txt', text(path.render(context())))
  end)

  it('shows directories that are their own working directory', function()
    vim.api.nvim_buf_set_name(0, dir .. '/one/')
    vim.bo.buftype = 'nofile'
    vim.cmd.bcd(dir .. '/one')
    assert.equal('one/', text(path.render(context())))

    vim.cmd.enew()
    vim.bo.buftype = 'nofile'
    vim.api.nvim_buf_set_name(0, dir .. '/')
    vim.cmd.bcd(dir)
    assert.equal(
      vim.fn.fnamemodify(dir .. '/', ':~'),
      text(path.render(context()))
    )
  end)

  it('drops leading directories to fit', function()
    vim.cmd.edit('first/two/file.txt')

    assert.equal('first/two/file.txt', text(path.shrink(context(), 18)))
    assert.equal('…/two/file.txt', text(path.shrink(context(), 17)))
    assert.equal('…/file.txt', text(path.shrink(context(), 13)))
  end)

  it('always keeps the file name', function()
    vim.cmd.edit('one/two/file.txt')

    assert.equal('…/file.txt', text(path.shrink(context(), 10)))
    assert.equal('file.txt', text(path.shrink(context(), 9)))
    assert.equal('file.txt', text(path.shrink(context(), 0)))
  end)

  it('keeps flags when shrinking', function()
    vim.cmd.edit('one/two/file.txt')
    vim.bo.modified = true
    vim.bo.readonly = true

    assert.equal('one/two/file.txt [+][-]', text(path.render(context())))
    assert.equal('…/file.txt [+][-]', text(path.shrink(context(), 17)))
  end)

  it('sets the directory apart', function()
    vim.cmd.edit('one/two/file.txt')

    assert.same({
      { 'one/two/', 'StatuslineDirectory' },
      { 'file.txt' },
    }, path.render(context()))

    vim.cmd.edit('file.txt')
    assert.same({ { 'file.txt' } }, path.render(context()))
  end)

  it('shows how a terminal exited', function()
    vim.cmd.terminal('exit 3')
    local buf = vim.api.nvim_get_current_buf()

    assert.is_true(vim.wait(5000, function()
      return text(path.render(context())):match('%[Exit: 3%]$') ~= nil
    end, 5))

    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('has options', function()
    local custom = path.with({ unnamed = 'scratch', ellipsis = '...' })
    assert.equal('scratch', text(custom.render(context())))

    vim.cmd.edit('one/two/file.txt')
    assert.equal('.../file.txt', text(custom.shrink(context(), 12)))
  end)
end)
