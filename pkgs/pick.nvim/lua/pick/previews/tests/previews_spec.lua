local previews = require('pick.previews')

describe('pick.previews', function()
  local directory

  --- @param name string
  --- @param content string
  --- @return string path
  local function write(name, content)
    local path = vim.fs.joinpath(directory, name)
    local file = assert(io.open(path, 'wb'))
    file:write(content)
    file:close()

    return path
  end

  --- @param file pick.File
  --- @return pick.Preview
  local function preview(file)
    local function load()
      return previews.file(file)
    end

    return vim.async.run(load):wait(1000) --[[@as pick.Preview]]
  end

  before_each(function()
    directory = vim.fn.tempname()
    vim.fn.mkdir(directory)
  end)

  after_each(function()
    vim.fn.delete(directory, 'rf')
  end)

  it('shows a file', function()
    local path = write('a.lua', 'one\ntwo\n')

    assert.same(
      { lines = { 'one', 'two' }, filetype = 'lua', line = 2 },
      preview({ path = path, line = 2 })
    )
  end)

  it('explains what it cannot show', function()
    local binary = write('a.bin', 'a\0b')

    assert.same({ 'Binary file' }, preview({ path = binary }).lines)
    assert.same({ 'Not a regular file' }, preview({ path = directory }).lines)
    assert.matches('ENOENT', preview({ path = directory .. '/no' }).lines[1])
  end)

  it('does not highlight long lines', function()
    local path = write('a.lua', ('x'):rep(2000))

    assert.is_nil(preview({ path = path }).filetype)
  end)

  it('prefers the buffer over the file', function()
    local buffer = vim.api.nvim_create_buf(false, true)
    vim.api.nvim_buf_set_lines(buffer, 0, -1, false, { 'unsaved' })

    local shown = preview({ path = '/nonexistent', buffer = buffer })
    vim.api.nvim_buf_delete(buffer, { force = true })

    assert.same({ 'unsaved' }, shown.lines)
  end)

  it('lists directories first', function()
    write('a', '')
    vim.fn.mkdir(vim.fs.joinpath(directory, 'b'))

    assert.same({ 'b/', 'a' }, previews.directory({ path = directory }).lines)
  end)
end)
