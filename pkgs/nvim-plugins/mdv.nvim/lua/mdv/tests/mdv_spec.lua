local config = require('mdv.config')
local mdv = require('mdv')
local support = require('mdv.tests.support')

describe('mdv', function()
  local buf --- @type integer
  local urls --- @type string[]
  local open = vim.ui.open

  --- Connect the way the page does.
  local function connect()
    local port, token = urls[#urls]:match('#port=(%d+)&token=(%x+)$')
    return support.get(
      assert(tonumber(port)),
      '/v1/events?token=' .. assert(token)
    )
  end

  before_each(function()
    urls = {}
    --- @diagnostic disable-next-line: duplicate-set-field
    vim.ui.open = function(url)
      table.insert(urls, url)
      return {} --[[@as any]]
    end

    buf = vim.api.nvim_create_buf(true, false)
    vim.api.nvim_buf_set_name(buf, '/tmp/mdv/notes.md')
    vim.api.nvim_buf_set_lines(buf, 0, -1, true, { '# Title', '"body"' })
  end)

  after_each(function()
    vim.ui.open = open
    config.set()
    vim.api.nvim_buf_delete(buf, { force = true })
  end)

  it('opens the page with the contents of the buffer', function()
    assert.is_true(mdv.open(buf))

    assert.truthy(
      vim.startswith(
        urls[1],
        'https://markdown.psychollama.io/preview/reader#port='
      )
    )

    local client = connect()
    support.receives(client, '\n\n')
    local body =
      assert(client.received:match('event: document\ndata: (.-)\n'))
    assert.same(
      { name = 'notes.md', text = '# Title\n"body"\n' },
      vim.json.decode(body)
    )
  end)

  it('opens the page somewhere else', function()
    mdv.setup({ origin = 'http://localhost:5173/' })
    mdv.open(buf)

    assert.truthy(
      vim.startswith(urls[1], 'http://localhost:5173/preview/reader#')
    )
  end)

  it('follows unsaved edits', function()
    mdv.open(buf)
    local client = connect()
    support.receives(client, '# Title')

    vim.api.nvim_buf_set_lines(buf, 0, 1, true, { '# Changed' })

    support.receives(client, '# Changed')
  end)

  it('sends many edits at once', function()
    mdv.open(buf)
    local client = connect()
    support.receives(client, '# Title')

    for count = 1, 100 do
      vim.api.nvim_buf_set_lines(buf, 0, 1, true, { '# ' .. count })
    end

    support.receives(client, '# 100\\n')
    local _, events = client.received:gsub('event: document', '')
    assert.equal(2, events)
  end)

  it('reuses the server when opened again', function()
    mdv.open(buf)
    mdv.open(buf)

    assert.equal(2, #urls)
    assert.equal(urls[1], urls[2])
  end)

  it('closes the page', function()
    mdv.open(buf)
    local client = connect()
    support.receives(client, '# Title')

    mdv.close(buf)

    support.receives(client, 'event: close\ndata: {}\n\n')
  end)

  it('closes the page when the buffer goes away', function()
    mdv.open(buf)
    local client = connect()
    support.receives(client, '# Title')

    vim.api.nvim_buf_delete(buf, { force = true, unload = true })

    support.receives(client, 'event: close')
  end)

  it('stays open when the file is reloaded', function()
    local path = vim.fn.tempname() .. '.md'
    vim.fn.writefile({ 'before' }, path)
    vim.cmd.edit(path)
    mdv.open()
    local client = connect()
    support.receives(client, 'before')

    vim.fn.writefile({ 'after' }, path)
    vim.cmd.edit({ bang = true })

    support.receives(client, 'after')
    vim.cmd.bwipeout({ bang = true })
    support.receives(client, 'event: close')
    assert.equal(1, select(2, client.received:gsub('event: close', '')))
  end)

  it('reports a page it could not open', function()
    --- @diagnostic disable-next-line: duplicate-set-field
    vim.ui.open = function()
      return nil, 'no browser'
    end

    local opened, err = mdv.open(buf)

    assert.is_false(opened)
    assert.equal('no browser', err)
  end)
end)
