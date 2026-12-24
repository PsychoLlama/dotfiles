--- @brief
--- The only spec that runs the real `fzf`. Keep it small.

local fzf = require('picker.fzf')

describe('picker.fzf', function()
  local backend --- @type picker.Backend
  local changes, failure

  --- @param command? string[]
  --- @param candidates? async fun(): string[]
  --- @param ranking? picker.Ranking
  local function start(command, candidates, ranking)
    changes, failure = 0, nil

    backend = fzf.start({
      command = command,
      candidates = candidates and vim.async.run(candidates),
      cwd = vim.fn.tempname():match('^(.*)/'),
      query = '',
      ranking = ranking,
      on_change = function()
        changes = changes + 1
      end,
      on_error = function(message)
        failure = message
      end,
      on_exit = function() end,
    })
  end

  --- @param query string
  --- @return picker.Page
  local function wait_for_page(query)
    local page --- @type picker.Page?

    local function fetch()
      return backend:fetch(10)
    end

    vim.wait(2000, function()
      page = vim.async.run(fetch):wait(1000) --[[@as picker.Page?]]

      return page ~= nil and not page.loading and page.query == query
    end, 5)

    return assert(page)
  end

  after_each(function()
    backend:close()
  end)

  it('ranks candidates and reports what matched', function()
    start({ 'printf', [[one\0caf\303\251 two\0new\nline\0]] })

    local page = wait_for_page('')
    assert.equal(3, page.total)
    assert.equal('new\nline', page.rows[3].text)

    local changes_before = changes
    backend:search('two')
    page = wait_for_page('two')

    assert.is_true(changes > changes_before)
    assert.equal(1, page.matched)
    assert.same({
      {
        index = 2,
        text = 'café two',
        matches = { { first = 6, last = 9 } },
      },
    }, page.rows)
  end)

  it('answers queries that match by exclusion', function()
    start({ 'printf', [[one\0two\0]] })
    wait_for_page('')

    backend:search('!two')
    assert.equal(1, wait_for_page('!two').matched)

    backend:search("^one | 'missing")
    assert.equal(1, wait_for_page("^one | 'missing").matched)

    backend:search("'on !two one$")
    assert.equal(1, wait_for_page("'on !two one$").matched)
  end)

  it('can break ties by the order given', function()
    start({ 'printf', [[longer/dotfiles\0a/dotfiles\0]] }, nil, 'history')
    wait_for_page('')

    backend:search('dotfiles')

    local page = wait_for_page('dotfiles')
    assert.equal('longer/dotfiles', page.rows[1].text)
  end)

  it('waits for candidates to load', function()
    start(nil, function()
      vim.async.sleep(20)
      return { 'one', 'two' }
    end)

    assert.equal(2, wait_for_page('').total)
  end)

  it('reports candidates that fail to load', function()
    start(nil, function()
      error('no candidates', 0)
    end)

    vim.wait(2000, function()
      return failure ~= nil
    end, 5)

    assert.equal('no candidates', failure)
  end)

  it('reports a command that cannot run', function()
    start({ 'picker-nvim-missing-command' })

    vim.wait(2000, function()
      return failure ~= nil
    end, 5)

    assert.matches('could not run `picker%-nvim%-missing%-command`', failure)
  end)
end)
