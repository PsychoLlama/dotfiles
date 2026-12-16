local file = require('pick.actions.file')

describe('pick.actions.file', function()
  local buffer

  before_each(function()
    buffer = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_lines(buffer, 0, -1, false, { 'one', 'two' })
  end)

  after_each(function()
    vim.cmd.tabonly({ mods = { silent = true } })
    vim.cmd.only({ bang = true, mods = { silent = true } })
    vim.cmd.enew({ bang = true })
    vim.api.nvim_buf_delete(buffer, { force = true })
  end)

  it('shows a buffer at a position', function()
    file.open({ path = '', buffer = buffer, line = 2, column = 3 })

    assert.equal(buffer, vim.api.nvim_get_current_buf())
    assert.same({ 2, 2 }, vim.api.nvim_win_get_cursor(0))
  end)

  it('tolerates lines that no longer exist', function()
    file.open({ path = '', buffer = buffer, line = 100 })

    assert.same({ 2, 0 }, vim.api.nvim_win_get_cursor(0))
  end)

  it('keeps unsaved changes when the file is already open', function()
    vim.api.nvim_buf_set_name(buffer, '/nonexistent/pick-spec.lua')
    file.open({ path = '/nonexistent/pick-spec.lua' })

    assert.equal(buffer, vim.api.nvim_get_current_buf())
    assert.is_true(vim.bo.modified)
  end)

  it('opens splits and tabs', function()
    file.split({ path = '', buffer = buffer })
    file.vsplit({ path = '', buffer = buffer })
    assert.equal(3, #vim.api.nvim_list_wins())

    file.tab({ path = '', buffer = buffer })
    assert.equal(2, #vim.api.nvim_list_tabpages())
  end)
end)
