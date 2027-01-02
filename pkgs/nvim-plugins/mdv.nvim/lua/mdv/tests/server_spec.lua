local server_ = require('mdv.server')
local support = require('mdv.tests.support')

describe('mdv.server', function()
  local server --- @type mdv.Server

  local function connect()
    return support.get(server.port, '/v1/events?token=' .. server.token)
  end

  before_each(function()
    server = assert(server_.start('https://example.com'))
  end)

  after_each(function()
    server:close('')
  end)

  it('sends the latest event on connecting', function()
    server:publish('<old>')
    server:publish('<new>')

    local client = connect()

    support.receives(client, '<new>')
    assert.is_nil(client.received:find('<old>', 1, true))
    assert.truthy(client.received:find('^HTTP/1.1 200 OK\r\n'))
    assert.truthy(
      client.received:find(
        'Access-Control-Allow-Origin: https://example.com\r\n',
        1,
        true
      )
    )
  end)

  it('sends every client what follows', function()
    server:publish('<one>')
    local clients = { connect(), connect() }
    for _, client in ipairs(clients) do
      support.receives(client, '<one>')
    end

    server:publish('<two>')

    for _, client in ipairs(clients) do
      support.receives(client, '<two>')
    end
  end)

  it('refuses clients without the token', function()
    server:publish('<secret>')

    for target, status in pairs({
      ['/v1/events'] = 403,
      ['/v1/events?token='] = 403,
      ['/v1/events?token=wrong'] = 403,
      ['/?token=' .. server.token] = 404,
    }) do
      local client = support.get(server.port, target)
      support.eventually('hung up', function()
        return client.ended
      end)
      assert.equal('HTTP/1.1 ' .. status, client.received:sub(1, 12), target)
      assert.is_nil(client.received:find('<secret>', 1, true))
    end
  end)

  it('skips what a slow client missed', function()
    local size = 8 * 1024 * 1024 -- More than the OS buffers.
    server:publish('<start>')
    local client = connect()
    support.receives(client, '<start>')
    client.socket:read_stop()

    server:publish(('x'):rep(size))
    server:publish('<skipped>')
    server:publish('<last>')
    vim.wait(20)
    client.socket:read_start(function(_, chunk)
      client.received = client.received .. (chunk or '')
    end)

    support.receives(client, '<last>')
    assert.is_nil(client.received:find('<skipped>', 1, true))
    client.socket:close()
  end)

  it('says goodbye before hanging up', function()
    server:publish('<document>')
    local client = connect()
    support.receives(client, '<document>')

    server:close('<bye>')

    support.eventually('hung up', function()
      return client.ended and server:is_idle()
    end)
    assert.truthy(vim.endswith(client.received, '<bye>'))
  end)

  it('forgets clients that leave', function()
    server:publish('<document>')
    local client = connect()
    support.receives(client, '<document>')

    client.socket:close()

    support.eventually('forgotten', function()
      return server:is_idle()
    end)
  end)
end)
