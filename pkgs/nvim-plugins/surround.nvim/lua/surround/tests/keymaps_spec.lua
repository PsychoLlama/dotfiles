local here = vim.fs.dirname(debug.getinfo(1, 'S').source:sub(2))
local plugin = vim.fs.abspath(vim.fs.joinpath(here, '../../..'))

describe('surround keymaps', function()
  --- @class surround.tests.Case
  --- @field [1] string Keys to type.
  --- @field [2] string[] Lines before.
  --- @field [3] [integer, integer] Cursor before.
  --- @field [4] string[] Lines after.
  --- @field cursor? [integer, integer] Cursor after.
  --- @field cursors? [integer, integer][] Extra cursors, zero-based.

  -- A second instance, since only typed keys reach multiple cursors.
  --- @param case surround.tests.Case
  --- @return string[] lines
  --- @return [integer, integer] cursor
  --- @return string mode
  local function type_keys(case)
    local channel = vim.fn.jobstart(
      { vim.v.progpath, '--embed', '--headless', '--clean', '-n' },
      { rpc = true }
    )

    local function request(...)
      return vim.rpcrequest(channel, ...)
    end

    request(
      'nvim_exec_lua',
      [[
        local plugin, lines, cursor, cursors = ...
        vim.opt.runtimepath:prepend(plugin)
        vim.cmd.runtime('plugin/surround.lua')
        vim.bo.expandtab = true
        vim.bo.shiftwidth = 2
        vim.api.nvim_buf_set_lines(0, 0, -1, true, lines)
        vim.api.nvim_win_set_cursor(0, cursor)
        vim.o.undolevels = vim.o.undolevels

        local ns = vim.api.nvim_create_namespace('nvim.multicursor')
        for _, extra in ipairs(cursors) do
          vim.api.nvim_buf_set_extmark(0, ns, extra[1], extra[2], {})
        end
      ]],
      { plugin, case[2], case[3], case.cursors or {} }
    )

    -- One at a time: a cursor replays an action once it finishes.
    for key in case[1]:gmatch('%S+') do
      request('nvim_input', key)
      vim.wait(5)
      request('nvim_get_mode')
    end
    vim.wait(20)

    local mode = request('nvim_get_mode').mode
    local lines = request('nvim_buf_get_lines', 0, 0, -1, true)
    local cursor = request('nvim_win_get_cursor', 0)
    vim.fn.jobstop(channel)

    return lines, cursor, mode
  end

  --- @type table<string, surround.tests.Case>
  local cases = {
    ['adds around a motion'] = {
      'y s i w )',
      { 'x foo' },
      { 1, 3 },
      { 'x (foo)' },
      cursor = { 1, 2 },
    },
    ['adds around a bracketed block'] = {
      'y s a b )',
      { 'f(a)' },
      { 1, 2 },
      { 'f((a))' },
    },
    ['repeats an addition'] = {
      'y s i w ) j .',
      { 'foo', 'bar' },
      { 1, 0 },
      { '(foo)', '(bar)' },
    },
    ['undoes in one step'] = { 'y s i w ) u', { 'foo' }, { 1, 0 }, { 'foo' } },
    ['replays in a macro'] = {
      'q a y s i w ) j q @ a',
      { 'foo', 'bar' },
      { 1, 0 },
      { '(foo)', '(bar)' },
    },
    ['adds at every cursor'] = {
      'y s i w )',
      { 'a', 'b' },
      { 1, 0 },
      { '(a)', '(b)' },
      cursors = { { 1, 0 } },
    },
    ['surrounds the line'] = {
      'y s s )',
      { '  foo bar ' },
      { 1, 5 },
      { '  (foo bar) ' },
    },
    ['repeats on a line from any column'] = {
      'y s s ) j $ .',
      { 'a b', 'c d' },
      { 1, 0 },
      { '(a b)', '(c d)' },
    },
    ['surrounds several lines'] = {
      '2 y s s )',
      { '  a', 'b', 'c' },
      { 1, 2 },
      { '  (a', 'b)', 'c' },
    },
    ['gives whole lines their own'] = {
      'y s i p }',
      { '  a', '  b', '', 'c' },
      { 1, 2 },
      { '  {', '    a', '    b', '  }', '', 'c' },
      cursor = { 1, 2 },
    },
    ['adds on separate lines'] = {
      'y S i w }',
      { 'foo bar' },
      { 1, 0 },
      { '{', '  foo', '} bar' },
    },
    ['surrounds the line on separate lines'] = {
      'y S S }',
      { '  foo' },
      { 1, 2 },
      { '  {', '    foo', '  }' },
    },
    ['deletes'] = { 'd s )', { 'f(a)' }, { 1, 2 }, { 'fa' } },
    ['deletes by alias'] = { 'd s b', { 'f(a)' }, { 1, 2 }, { 'fa' } },
    ['deletes an outer pair'] = {
      '2 d s )',
      { '((a) b)' },
      { 1, 2 },
      { '(a) b' },
    },
    ['deletes quotes only'] = {
      'd s "',
      { 'x "a" y' },
      { 1, 3 },
      { 'x a y' },
    },
    ['deletes punctuation, and repeats'] = {
      'd s * j 0 .',
      { 'x *a*', '*b*' },
      { 1, 3 },
      { 'x a', 'b' },
    },
    ['deletes at every cursor'] = {
      'd s *',
      { '*a*', '*b*' },
      { 1, 1 },
      { 'a', 'b' },
      cursors = { { 1, 1 } },
    },
    ['deletes tags'] = {
      'd s t',
      { '<a b=">">x</a>' },
      { 1, 10 },
      { 'x' },
    },
    ['ignores a missing pair'] = { 'd s )', { 'abc' }, { 1, 1 }, { 'abc' } },
    ['ignores missing punctuation'] = {
      'd s *',
      { 'abc' },
      { 1, 1 },
      { 'abc' },
      cursor = { 1, 1 },
    },
    ['does not ask about a missing pair'] = {
      'c s * t x',
      { 'abc' },
      { 1, 1 },
      { 'ac' },
    },
    ['surrounds a single character'] = {
      'y s l )',
      { 'abc' },
      { 1, 1 },
      { 'a(b)c' },
    },
    ['handles the end of a multibyte line'] = {
      'y s i w ) d s )',
      { 'x né' },
      { 1, 2 },
      { 'x né' },
    },
    ['cancels'] = { 'd s <esc>', { '(a)' }, { 1, 1 }, { '(a)' } },
    ['changes, and repeats'] = {
      'c s ) ] j .',
      { '(a)', '(b)' },
      { 1, 1 },
      { '[a]', '[b]' },
    },
    ['changes to a padded pair'] = {
      'c s ) {',
      { '(a)' },
      { 1, 1 },
      { '{ a }' },
    },
    ['changes onto separate lines'] = {
      'c S ) }',
      { 'x (a) y' },
      { 1, 3 },
      { 'x {', '  a', '} y' },
    },
    ['changes to a tag, ending at the bracket'] = {
      'c s " <lt> q >',
      { '"a"' },
      { 1, 1 },
      { '<q>a</q>' },
    },
    ['keeps the attributes of a replaced tag'] = {
      'c s t t b <cr>',
      { '<a href="x">y</a>' },
      { 1, 12 },
      { '<b href="x">y</b>' },
    },
    ['drops the attributes when the tag is closed'] = {
      'c s t t b >',
      { '<a href="x">y</a>' },
      { 1, 12 },
      { '<b>y</b>' },
    },
    ['asks for a tag once'] = {
      'y s i w t b <cr> j 0 .',
      { 'foo', 'bar' },
      { 1, 0 },
      { '<b>foo</b>', '<b>bar</b>' },
    },
    ['asks for a tag once for every cursor'] = {
      'y s i w t b <cr>',
      { 'a', 'b' },
      { 1, 0 },
      { '<b>a</b>', '<b>b</b>' },
      cursors = { { 1, 0 } },
    },
    ['calls a function'] = {
      'y s i w f g <cr>',
      { 'foo' },
      { 1, 0 },
      { 'g(foo)' },
    },
    ['surrounds a selection'] = {
      'v e S )',
      { 'foo bar' },
      { 1, 0 },
      { '(foo) bar' },
    },
    ['surrounds a selection on separate lines'] = {
      'v e g S }',
      { 'foo bar' },
      { 1, 0 },
      { '{', '  foo', '} bar' },
    },
    ['surrounds selected lines'] = {
      'V S }',
      { 'foo', 'bar' },
      { 1, 0 },
      { '{', '  foo', '}', 'bar' },
    },
    ['surrounds selected lines without indenting'] = {
      'V g S }',
      { 'foo' },
      { 1, 0 },
      { '{', 'foo', '}' },
    },
    ['leaves a block selection alone'] = {
      '<c-v> j S )',
      { 'foo', 'bar' },
      { 1, 0 },
      { 'foo', 'bar' },
    },
  }

  for name, case in vim.spairs(cases) do
    it(name, function()
      local lines, cursor, mode = type_keys(case)

      assert.same(case[4], lines)
      assert.equal('n', mode)
      if case.cursor then
        assert.same(case.cursor, cursor)
      end
    end)
  end

  it('load nothing until used', function()
    local loaded = vim.fn.system({
      vim.v.progpath,
      '--headless',
      '--clean',
      '--cmd',
      'set runtimepath^=' .. plugin,
      '-c',
      'runtime plugin/surround.lua',
      '-c',
      'lua io.write(vim.inspect(vim.tbl_filter(function(name) '
        .. 'return vim.startswith(name, "surround") '
        .. 'end, vim.tbl_keys(package.loaded))))',
      '-c',
      'qa!',
    })

    assert.equal('{}', loaded)
  end)
end)
