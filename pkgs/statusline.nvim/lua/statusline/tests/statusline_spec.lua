local statusline = require('statusline')

describe('statusline', function()
  --- @param opts? statusline.RenderOpts
  --- @return string
  local function text(opts)
    local format = statusline.render(opts)
    local width = opts and opts.width or 80
    return vim.api.nvim_eval_statusline(format, { maxwidth = width }).str
  end

  --- @param value string
  local function show(value)
    return function()
      return value
    end
  end

  before_each(function()
    statusline.setup({
      active = { left = {}, right = {} },
      inactive = { left = {}, right = {} },
      separators = { left = '>', right = '<' },
      dividers = { left = ')', right = '(' },
    })
  end)

  after_each(function()
    vim.cmd('silent! %bwipeout!')
    vim.go.statusline = ''
    vim.api.nvim_create_augroup('statusline.nvim', {})
  end)

  --- @param active statusline.Layout
  local function setup(active)
    statusline.setup({
      active = vim.tbl_extend('keep', active, { left = {}, right = {} }),
      separators = { left = '>', right = '<' },
      dividers = { left = ')', right = '(' },
    })
  end

  it('works without options', function()
    statusline.setup()

    assert.matches('NORMAL.*%[No Name%].*Top.*1:1', text())
  end)

  it('separates styles and divides components', function()
    setup({
      left = { { show('a'), style = 'accent' }, show('b'), show('c') },
      right = {
        show('d'),
        show('e'),
        { show('f'), style = 'accent' },
        { show('g'), style = 'accent' },
      },
    })

    assert.equal(' a > b ) c     d ( e < f ( g ', text({ width = 29 }))
  end)

  it('leaves out components with nothing to show', function()
    setup({ left = { show('a'), show(''), function() end, show('b') } })

    assert.equal('a ) b', vim.trim(text()))
  end)

  it('shows text literally', function()
    setup({ left = { show('50%(1) %f\n') } })

    assert.equal('50%(1) %f^@', vim.trim(text()))
  end)

  it('highlights chunks', function()
    setup({
      left = {
        function()
          return { { 'bad', 'DiagnosticError' }, { ' fine' } }
        end,
      },
    })

    local result =
      vim.api.nvim_eval_statusline(statusline.render(), { highlights = true })
    local groups = vim.iter(result.highlights):find(function(highlight)
      --- @diagnostic disable-next-line: undefined-field
      return vim.tbl_contains(highlight.groups, 'DiagnosticError')
    end)

    assert.equal(' bad fine ', result.str:sub(1, 10))
    assert.equal(1, groups.start)
  end)

  it('only shrinks what does not fit', function()
    local component = {
      render = show('0123456789'),
      shrink = function(_, width)
        return ('x'):rep(width)
      end,
    }

    setup({ left = { component }, right = { show('end') } })

    assert.equal(' 0123456789  end ', text({ width = 17 }))
    assert.equal(' xxxxxxxxx  end ', text({ width = 16 }))
  end)

  it('uses the inactive layout for other windows', function()
    statusline.setup({
      active = { left = { show('on') }, right = {} },
      inactive = { left = { show('off') }, right = {} },
    })

    local other = vim.api.nvim_get_current_win()
    vim.cmd.vsplit()

    assert.equal('on', vim.trim(text()))
    assert.equal('off', vim.trim(text({ win = other })))
  end)

  it('evaluates components in the window they are for', function()
    local seen = {}
    local other = vim.api.nvim_get_current_win()
    vim.cmd.vsplit()

    setup({
      left = {
        function(ctx)
          seen = { ctx.win, vim.api.nvim_get_current_win() }
        end,
      },
    })
    statusline.render({ win = other, active = true })

    assert.same({ other, other }, seen)
  end)

  it('survives a broken component', function()
    local message
    local notify_once = vim.notify_once
    rawset(vim, 'notify_once', function(text_)
      message = text_
    end)

    setup({
      left = {
        function()
          error('oops')
        end,
        show('rest'),
      },
    })

    assert.equal('rest', vim.trim(text()))
    vim.wait(1000, function()
      return message ~= nil
    end)
    rawset(vim, 'notify_once', notify_once)

    assert.matches('oops', message)
  end)

  it('rejects things that are not components', function()
    assert.error_matches(function()
      --- @diagnostic disable-next-line: assign-type-mismatch
      setup({ left = { 'mode' } })
    end, 'Not a component: "mode"')

    assert.error_matches(function()
      --- @diagnostic disable-next-line: assign-type-mismatch
      setup({ left = { { show('a'), style = 'loud' } } })
    end, 'Unknown style: "loud"')
  end)

  it('keeps highlight groups set by the user', function()
    vim.api.nvim_set_hl(0, 'StatuslineInsert', { fg = 1, bg = 2 })
    statusline.setup()

    local hl = vim.api.nvim_get_hl(0, { name = 'StatuslineInsert' })
    local edge = vim.api.nvim_get_hl(0, { name = 'StatuslineInsertEdge' })

    assert.equal(2, hl.bg)
    assert.equal(2, edge.fg)
  end)

  it('restores highlight groups after changing color schemes', function()
    vim.cmd.colorscheme('habamax')

    local hl = vim.api.nvim_get_hl(0, { name = 'StatuslineNormal' })
    assert.is_true(hl.reverse)
    assert.is_number(hl.fg)
  end)
end)
