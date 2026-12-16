local fake = require('pick.tests.support.backend')
local sessions = require('pick.session')
local ui = require('pick.ui')

describe('pick.ui', function()
  local backend --- @type pick.tests.Backend
  local session --- @type pick.Session<string>
  local origin

  local function open(overrides, opts)
    backend = fake.new()
    session = sessions.start(fake.picker(overrides), opts, backend.start)
    ui.open(session)
  end

  --- @param name string
  --- @return string[]
  local function lines_of(name)
    for _, window in ipairs(vim.api.nvim_list_wins()) do
      local title = vim.api.nvim_win_get_config(window).title

      if title and title[1][1] == (' %s '):format(name) then
        local buffer = vim.api.nvim_win_get_buf(window)
        return vim.api.nvim_buf_get_lines(buffer, 0, -1, false)
      end
    end

    error('no such window: ' .. name)
  end

  --- @return string[] lines From the bottom up.
  local function visible_results()
    return vim.fn.reverse(lines_of('results'))
  end

  local function press(keys)
    vim.api.nvim_feedkeys(vim.keycode(keys), 'xt', false)
  end

  before_each(function()
    origin = vim.api.nvim_get_current_win()
  end)

  after_each(function()
    session:close():wait(100)
  end)

  it('lists the best match next to the prompt', function()
    open()
    backend.publish({ rows = { 'one', 'two' } })

    assert.same(
      { '> one', '  two', '' },
      vim.list_slice(visible_results(), 1, 3)
    )
  end)

  it('scrolls to keep the cursor visible', function()
    local rows = {}
    for index = 1, 100 do
      rows[index] = tostring(index)
    end

    open()
    backend.publish({ rows = rows })
    local height = #visible_results()

    session:move(height)
    assert.equal('  2', visible_results()[1])
    assert.equal(('> %d'):format(height + 1), visible_results()[height])

    session:move(-height)
    assert.equal('> 1', visible_results()[1])
  end)

  it('acts on everything typed before the key', function()
    local searched
    open({
      actions = {
        open = function() end,
      },
    })
    session.run = function()
      searched = session.query
    end

    press('Aabc<cr><esc>')

    assert.equal('abc', searched)
  end)

  it('searches for what is typed', function()
    open(nil, { query = 'ab' })
    press('Ac<esc>')

    vim.api.nvim_exec_autocmds('TextChanged', { buffer = 0 })
    assert.equal('abc', session.query)
  end)

  it('runs actions by key', function()
    local ran
    open({
      actions = {
        open = function(item)
          ran = { item, vim.api.nvim_get_current_win() }
        end,
      },
    })
    backend.publish({ rows = { 'one', 'two' } })

    press('k<cr>')
    vim.wait(100, function()
      return ran ~= nil
    end)

    assert.same({ 'TWO', origin }, ran)
  end)

  it('previews the selected item, cancelling the previous one', function()
    local lines = vim.o.lines
    vim.o.lines = 50

    local finish = {}
    open({
      preview = function(item)
        vim.async.await(function(done)
          finish[item] = done
        end)

        return { lines = { item } }
      end,
    })
    backend.publish({ rows = { 'one', 'two' } })
    session:move(1)

    finish.ONE()
    finish.TWO()
    vim.wait(100, function()
      return lines_of('preview')[1] ~= ''
    end)

    assert.same({ 'TWO' }, lines_of('preview'))
    vim.o.lines = lines
  end)

  it('leaves nothing behind', function()
    local buffers = #vim.api.nvim_list_bufs()
    open()
    press('<esc>')
    session:close():wait(100)

    assert.equal(origin, vim.api.nvim_get_current_win())
    assert.equal(1, #vim.api.nvim_list_wins())
    assert.equal(buffers, #vim.api.nvim_list_bufs())
  end)

  it('replaces the picker on screen', function()
    open()
    local first = session
    open()
    vim.wait(100, function()
      return #vim.api.nvim_list_wins() == 3
    end)

    assert.is_true(first.closed)
    assert.is_false(session.closed)
    assert.equal(3, #vim.api.nvim_list_wins())
  end)
end)
