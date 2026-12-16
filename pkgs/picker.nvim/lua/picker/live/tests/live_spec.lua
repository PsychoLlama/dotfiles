local live = require('picker.live')

describe('picker.live', function()
  local backend --- @type picker.Backend
  local processes --- @type table[]

  before_each(function()
    processes = {}

    backend = live.start({
      cwd = '/',
      query = '',
      live = function(query)
        return query ~= '' and { 'search', query } or nil
      end,
      on_change = function() end,
      on_error = error,
      on_exit = error,
    }, function(opts)
      local index = #processes + 1
      processes[index] = opts
      return {
        close = function()
          processes[index].closed = true
        end,
      }
    end)
  end)

  after_each(function()
    backend:close()
  end)

  --- @return string[]
  local function texts()
    return vim.tbl_map(function(row)
      return row.text
    end, backend:fetch(100).rows)
  end

  it('joins lines split between chunks', function()
    backend:search('a')
    processes[1].on_output('one\ntw')
    assert.same({ 'one' }, texts())
    assert.is_true(backend:fetch(1).loading)

    processes[1].on_output('o\nthree')
    processes[1].on_exit(0, '')
    assert.same({ 'one', 'two', 'three' }, texts())
    assert.is_false(backend:fetch(1).loading)
  end)

  it('keeps old results until the next query has some', function()
    backend:search('a')
    processes[1].on_output('one\n')

    backend:search('b')
    assert.is_true(processes[1].closed)
    assert.equal('a', backend:fetch(1).query)

    processes[2].on_exit(1, '')
    assert.equal('b', backend:fetch(1).query)
    assert.same({}, texts())
    assert.is_nil(backend:fetch(1).error)
  end)

  it('reports a query it cannot answer', function()
    backend:search('(')
    processes[1].on_exit(2, 'regex parse error:\n  (\nerror: unclosed')

    assert.equal('error: unclosed', backend:fetch(1).error)
  end)

  it('stops after enough rows', function()
    backend:search('a')
    processes[1].on_output(('x\n'):rep(20000))

    local page = assert(backend:fetch(1))
    assert.equal(10000, page.matched)
    assert.equal(1, #page.rows)
    assert.is_false(page.loading)
    assert.is_true(processes[1].closed)
  end)
end)
