local path_completion = require('editor.path_completion')

describe('editor.path_completion', function()
  local root

  --- Complete at the end of `line`, the way Neovim would.
  --- @param line string
  --- @return integer start Negative when there is nothing to complete.
  --- @return string[] labels
  local function complete(line)
    vim.api.nvim_buf_set_lines(0, 0, -1, false, { line })
    -- Normal mode can't rest past the last character.
    vim.wo.virtualedit = 'onemore'
    vim.api.nvim_win_set_cursor(0, { 1, #line })

    local start = path_completion.complete(1, '') --[[@as integer]]
    if start < 0 then
      return start, {}
    end

    local items = path_completion.complete(0, line:sub(start + 1)) --[=[@as table[]]=]

    return start,
      vim.tbl_map(function(item)
        return item.abbr
      end, items)
  end

  before_each(function()
    root = vim.fn.tempname()
    vim.fn.mkdir(root .. '/nested', 'p')
    vim.fn.writefile({}, root .. '/alpha.txt')
    vim.fn.writefile({}, root .. '/.hidden')
    vim.fn.writefile({}, root .. '/nested/beta.txt')

    vim.cmd.enew({ bang = true })
    vim.api.nvim_buf_set_name(0, root .. '/buffer.txt')
  end)

  after_each(function()
    vim.cmd.bwipeout({ bang = true })
    vim.fn.delete(root, 'rf')
  end)

  it('lists files beside the buffer', function()
    local start, labels = complete('see ./')

    assert.equal(6, start)
    assert.same({ 'alpha.txt', 'nested/' }, labels)
  end)

  it('completes only the last path segment', function()
    local start, labels = complete('"./nested/be')

    assert.equal(10, start)
    assert.same({ 'beta.txt' }, labels)
  end)

  it('completes absolute paths', function()
    local _, labels = complete(root .. '/al')

    assert.same({ 'alpha.txt' }, labels)
  end)

  it('shows hidden files once a dot is typed', function()
    local _, labels = complete('./.')

    assert.same({ '.hidden' }, labels)
  end)

  it('ignores text that is not a path', function()
    for _, line in ipairs({
      'word',
      './missing/',
      'https://',
      '// comment',
      '//',
      '10 / ',
      '10 /',
      '</',
    }) do
      assert.equal(-2, (complete(line)))
    end
  end)
end)
