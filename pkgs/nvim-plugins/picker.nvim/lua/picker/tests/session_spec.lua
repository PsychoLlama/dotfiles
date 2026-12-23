local fake = require('picker.tests.support.backend')
local sessions = require('picker.session')

describe('picker.session', function()
  local backend --- @type picker.tests.Backend
  local session --- @type picker.Session<string>

  local function start(overrides, opts)
    backend = fake.new()
    session = sessions.start(fake.picker(overrides), opts, backend.start)
  end

  after_each(function()
    session:close():wait(100)
  end)

  it('finds list items by index, not by text', function()
    local items = { { id = 1 }, { id = 2 } }
    start({
      source = {
        items = function()
          return items
        end,
        text = function()
          return 'same'
        end,
      },
    })
    backend.publish({ rows = { 'same', 'same' } })

    assert.same({ 'same', 'same' }, backend.opts.candidates:wait(100))
    assert.equal(items[2], session:item(2))
  end)

  it('builds commands from the context', function()
    start({
      source = {
        command = function(ctx)
          return { 'list', ctx.cwd, tostring(ctx.buffer) }
        end,
        parse = string.upper,
      },
    }, { cwd = '/tmp' })

    local buffer = tostring(vim.api.nvim_get_current_buf())
    assert.same({ 'list', '/tmp', buffer }, backend.opts.command)
  end)

  it('keeps the cursor within the results', function()
    start()
    backend.publish({ rows = { 'one', 'two', 'three' } })

    session:move(-1)
    assert.equal(1, session.cursor)

    session:move(10)
    assert.equal(3, session.cursor)

    backend.publish({ rows = { 'one' } })
    assert.equal(1, session.cursor)
  end)

  it('returns to the best match when the query changes', function()
    start()
    backend.publish({ rows = { 'one', 'two' } })
    session:move(1)

    session:search('t')
    session:search('t')

    assert.equal(1, session.cursor)
    assert.same({ 't' }, backend.queries)
  end)

  it('fetches more rows as the cursor nears the end', function()
    local rows = {}
    for index = 1, 256 do
      rows[index] = tostring(index)
    end

    start()
    backend.publish({ rows = rows, matched = 1000 })
    session:move(10)
    assert.same({ 256 }, backend.limits)

    session:move(200)
    assert.same({ 256, 512 }, backend.limits)
  end)

  it('closes, then runs the action on the selected item', function()
    local ran
    start({
      actions = {
        open = function(item, ctx)
          ran = { item, ctx.cwd, session.closed }
        end,
      },
    }, { cwd = '/tmp' })
    backend.publish({ rows = { 'one', 'two' } })
    session:move(1)

    session:run('open'):wait(100)

    assert.same({ 'TWO', '/tmp', true }, ran)
    assert.is_true(backend.closed)
  end)

  it('waits for results matching the query before running', function()
    local ran
    start({
      actions = {
        open = function(item)
          ran = item
        end,
      },
    })
    backend.publish({ rows = { 'stale' } })
    session:search('fresh')

    local task = session:run('open')
    assert.is_nil(ran)

    backend.publish({ query = 'fresh', rows = { 'fresh' } })
    task:wait(100)
    assert.equal('FRESH', ran)
  end)

  it('waits for something to act on while loading', function()
    local ran
    start({
      actions = {
        open = function(item)
          ran = item
        end,
      },
    })
    backend.publish({ rows = {}, loading = true })
    local task = session:run('open')

    backend.publish({ rows = { 'late' }, loading = true })
    task:wait(100)

    assert.equal('LATE', ran)
  end)

  it('forgets the action when the query changes first', function()
    start({
      actions = {
        open = function()
          error('the query changed')
        end,
      },
    })
    local task = session:run('open')

    session:search('other')
    backend.publish({ query = 'other', rows = { 'one' } })
    task:wait(100)

    assert.is_false(session.closed)
  end)

  it('stays open when there is nothing to act on', function()
    start({
      actions = {
        open = function()
          error('nothing is selected')
        end,
      },
    })
    backend.publish({ rows = {} })

    session:run('open'):wait(100)

    assert.is_false(session.closed)
  end)

  it('settles once loaded, and gives up when closed', function()
    start()
    local function settle()
      return session:settle()
    end

    local settled = vim.async.run(settle)

    backend.publish({ rows = { 'one' }, loading = true })
    assert.is_false(settled:completed())

    backend.publish({ rows = { 'one' } })
    assert.is_true(settled:wait(100))

    session:search('never answered')
    local abandoned = vim.async.run(settle)
    session:close()
    assert.is_false(abandoned:wait(100))
  end)
end)
