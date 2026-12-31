local surround = require('surround')

describe('surround', function()
  --- @param lines string[]
  --- @param cursor? [integer, integer]
  local function setup(lines, cursor)
    vim.cmd('enew!')
    vim.bo.expandtab = true
    vim.bo.shiftwidth = 2
    vim.api.nvim_buf_set_lines(0, 0, -1, true, lines)
    vim.api.nvim_win_set_cursor(0, cursor or { 1, 0 })
  end

  --- @return string[]
  local function lines()
    return vim.api.nvim_buf_get_lines(0, 0, -1, true)
  end

  describe('add', function()
    it('surrounds a range', function()
      setup({ 'one two' })

      surround.add(vim.range(0, 0, 4, 0, 7), ')')

      assert.same({ 'one (two)' }, lines())
    end)

    it('takes literal text and a plain table', function()
      setup({ 'one' })

      surround.add({
        start_row = 0,
        start_col = 0,
        end_row = 0,
        end_col = 3,
      }, { '<% ', ' %>' })

      assert.same({ '<% one %>' }, lines())
    end)

    it('edits a buffer that is not current', function()
      setup({ 'current' })
      local buf = vim.api.nvim_create_buf(false, true)
      vim.api.nvim_buf_set_lines(buf, 0, -1, true, { 'other' })

      surround.add(vim.range(buf, 0, 0, 0, 5), '"')

      assert.same({ '"other"' }, vim.api.nvim_buf_get_lines(buf, 0, -1, true))
      assert.same({ 'current' }, lines())
    end)

    it('leaves out the last newline', function()
      setup({ 'one', 'two' })

      surround.add(vim.range(0, 0, 0, 1, 0), ')')

      assert.same({ '(one)', 'two' }, lines())
    end)

    it('indents relative to the first line', function()
      setup({ '  one', '', '    two', 'three' })

      surround.add(vim.range(0, 0, 0, 3, 0), '{', { own_lines = true })

      assert.same(
        { '  {', '    one', '', '      two', '  }', 'three' },
        lines()
      )
    end)

    it('indents with tabs when the buffer does', function()
      setup({ '\tone' })
      vim.bo.expandtab = false

      surround.add(vim.range(0, 0, 0, 0, 4), '}', { own_lines = true })

      assert.same({ '\t{', '\t\tone', '\t}' }, lines())
    end)

    it('can leave the text unindented', function()
      setup({ '  one' })

      surround.add(
        vim.range(0, 0, 0, 0, 5),
        '}',
        { own_lines = true, indent = false }
      )

      assert.same({ '  {', '  one', '  }' }, lines())
    end)

    it('rejects a key that stands for nothing', function()
      setup({ 'one' })

      assert.has_error(function()
        surround.add(vim.range(0, 0, 0, 0, 3), 'q')
      end)
    end)
  end)

  describe('delete', function()
    it('removes the delimiters', function()
      setup({ 'f( a )' })

      surround.delete(vim.range(0, 0, 1, 0, 6), ')')

      assert.same({ 'f a ' }, lines())
    end)

    it('takes the padding when given the opening bracket', function()
      setup({ 'f( a )' })

      surround.delete(vim.range(0, 0, 1, 0, 6), '(')

      assert.same({ 'fa' }, lines())
    end)

    it('keeps extmarks inside the range', function()
      setup({ '(one two)' })
      local ns = vim.api.nvim_create_namespace('surround.tests')
      local id = vim.api.nvim_buf_set_extmark(0, ns, 0, 5, {})

      surround.delete(vim.range(0, 0, 0, 0, 9), ')')

      assert.same({ 0, 4 }, vim.api.nvim_buf_get_extmark_by_id(0, ns, id, {}))
    end)

    it('changes nothing when the delimiters are not there', function()
      setup({ 'one' })

      assert.has_error(function()
        surround.delete(vim.range(0, 0, 0, 0, 3), ')')
      end)
      assert.same({ 'one' }, lines())
    end)
  end)

  describe('replace', function()
    it('swaps the delimiters', function()
      setup({ '"é"' })

      surround.replace(vim.range(0, 0, 0, 0, 4), '"', "'")

      assert.same({ "'é'" }, lines())
    end)

    it('handles empty contents', function()
      setup({ 'f()' })

      surround.replace(vim.range(0, 0, 1, 0, 3), ')', ']')

      assert.same({ 'f[]' }, lines())
    end)

    it('moves the contents onto their own lines', function()
      setup({ '  x (one, two) y' })

      surround.replace(
        vim.range(0, 0, 4, 0, 14),
        ')',
        '}',
        { own_lines = true }
      )

      assert.same({ '  x {', '    one, two', '  } y' }, lines())
    end)

    it('does not indent twice', function()
      setup({ 'x (', '  one', '    two', ')' })

      surround.replace(
        vim.range(0, 0, 2, 3, 1),
        ')',
        '}',
        { own_lines = true }
      )

      assert.same({ 'x {', '  one', '    two', '}' }, lines())
    end)
  end)

  describe('find', function()
    --- @param target string
    --- @param opts? { count?: integer }
    --- @return integer[]?
    local function find(target, opts)
      local range = surround.find(target, opts)

      return range
        and { range.start_row, range.start_col, range.end_row, range.end_col }
    end

    it('includes the delimiters', function()
      setup({ 'f(a, "b c" )' }, { 1, 7 })

      assert.same({ 0, 1, 0, 12 }, find(')'))
      assert.same({ 0, 1, 0, 12 }, find('b'))
      assert.same({ 0, 5, 0, 10 }, find('"'))
    end)

    it('spans lines', function()
      setup({ 'f(', '  a', ')' }, { 2, 2 })

      assert.same({ 0, 1, 2, 1 }, find(')'))
    end)

    it('counts outward', function()
      setup({ '((a))' }, { 1, 2 })

      assert.same({ 0, 0, 0, 5 }, find(')', { count = 2 }))
    end)

    it('matches punctuation from either end', function()
      setup({ 'x *a* y' }, { 1, 2 })
      assert.same({ 0, 2, 0, 5 }, find('*'))

      setup({ 'x *a* y' }, { 1, 4 })
      assert.same({ 0, 2, 0, 5 }, find('*'))
    end)

    it('returns nil when nothing matches', function()
      setup({ 'abc' }, { 1, 1 })

      assert.is_nil(find(')'))
      assert.is_nil(find('*'))
      assert.is_nil(find('q'))
    end)

    it('leaves the cursor and the last selection alone', function()
      setup({ '(one two)', 'three' }, { 2, 1 })
      vim.cmd('normal! Vk\27')
      vim.api.nvim_win_set_cursor(0, { 1, 5 })
      local first, last = vim.fn.getpos("'<"), vim.fn.getpos("'>")

      find(')')

      assert.same({ 1, 5 }, vim.api.nvim_win_get_cursor(0))
      assert.same(first, vim.fn.getpos("'<"))
      assert.same(last, vim.fn.getpos("'>"))
      assert.equal('V', vim.fn.visualmode())
      assert.equal('n', vim.fn.mode())
    end)

    it('leaves `.` alone', function()
      setup({ '(abc)' }, { 1, 1 })
      vim.cmd('normal! x')

      find(')')
      vim.cmd('normal! .')

      assert.same({ '(c)' }, lines())
    end)
  end)
end)
