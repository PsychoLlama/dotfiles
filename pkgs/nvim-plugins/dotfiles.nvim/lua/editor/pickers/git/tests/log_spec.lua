local git_commit = require('git.commit')
local log = require('editor.pickers.git.log')
local stub = require('luassert.stub')

describe('editor.pickers.git.log', function()
  local snapshot
  local buffer --- @type integer

  --- @return string cwd
  --- @return string pathspec
  --- @return boolean follows
  local function command()
    local args = log.source.command({ cwd = '/cwd', buffer = buffer })
    return args[3], args[#args], vim.list_contains(args, '--follow')
  end

  before_each(function()
    snapshot = assert:snapshot()
    buffer = vim.api.nvim_create_buf(true, false)
  end)

  after_each(function()
    snapshot:revert()
    vim.api.nvim_buf_delete(buffer, { force = true })
  end)

  it('follows the file in the buffer', function()
    vim.api.nvim_buf_set_name(buffer, '/repo/lua/[id].lua')
    assert.same({ '/repo/lua', '[id].lua', true }, { command() })
  end)

  it('shows the directory in the buffer', function()
    vim.api.nvim_buf_set_name(buffer, vim.env.VIMRUNTIME)
    local directory = vim.api.nvim_buf_get_name(buffer)
    assert.same({ directory, '.', false }, { command() })
  end)

  it('falls back to the searched directory', function()
    assert.same({ '/cwd', '.', false }, { command() })

    vim.api.nvim_buf_set_name(buffer, 'fugitive:///repo/.git//abc')
    assert.same({ '/cwd', '.', false }, { command() })
  end)

  it('puts the subject first', function()
    local text = 'abc123\t2026-01-02\tSome One\tFix\ttabs'
    local pieces = {}

    for _, segment in ipairs(log.format(text)) do
      table.insert(pieces, segment.text)

      if segment.offset then
        local last = segment.offset + #segment.text
        assert.equal(segment.text, text:sub(segment.offset + 1, last))
      end
    end

    assert.equal(
      'abc123  Fix\ttabs  Some One  2026-01-02',
      table.concat(pieces)
    )
  end)

  it(
    'previews the entire commit when the file was named differently',
    function()
      vim.api.nvim_buf_set_name(buffer, '/repo/new.lua')
      stub(git_commit, 'show', function(_, opts)
        return opts.path and '' or 'commit abc\n'
      end)

      local preview = log.preview(
        { hash = 'abc' },
        { cwd = '/cwd', buffer = buffer }
      )

      assert.same({ 'commit abc' }, preview and preview.lines)
    end
  )
end)
