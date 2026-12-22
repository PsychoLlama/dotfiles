local components = require('statusline').components

describe('statusline.components', function()
  local namespace = vim.api.nvim_create_namespace('statusline-test')

  after_each(function()
    vim.cmd('silent! %bwipeout!')
  end)

  local function context()
    return {
      win = vim.api.nvim_get_current_win(),
      buf = vim.api.nvim_get_current_buf(),
      active = true,
      width = 80,
    }
  end

  it('names modes', function()
    assert.equal('NORMAL', components.mode.render(context()))

    vim.cmd.normal({ 'V', bang = true })
    local custom = components.mode.with({ names = { V = 'lines' } })
    assert.equal('V-LINE', components.mode.render(context()))
    assert.equal('lines', custom.render(context()))
    vim.cmd.normal({ '\27', bang = true })
  end)

  it('tracks the cursor', function()
    vim.api.nvim_buf_set_lines(0, 0, -1, true, { 'a', 'éé', 'c', 'd' })
    assert.equal('Top', components.progress(context()))

    vim.api.nvim_win_set_cursor(0, { 2, 2 })
    assert.equal('50%', components.progress(context()))
    assert.equal('  2:2 ', components.location(context()))

    vim.api.nvim_win_set_cursor(0, { 4, 0 })
    assert.equal('Bot', components.progress(context()))
  end)

  it('counts diagnostics', function()
    local severity = vim.diagnostic.severity
    local function report(...)
      local diagnostics = vim.tbl_map(function(level)
        return { lnum = 0, col = 0, message = '', severity = level }
      end, { ... })
      vim.diagnostic.set(namespace, 0, diagnostics)
    end

    local component = components.diagnostics.with({
      icons = { error = 'E', hint = 'H' },
    })

    assert.same({}, component.render(context()))

    report(severity.HINT, severity.ERROR, severity.ERROR)
    assert.same({
      { 'E2', 'DiagnosticError' },
      { ' ' },
      { 'H1', 'DiagnosticHint' },
    }, component.render(context()))
  end)
end)
