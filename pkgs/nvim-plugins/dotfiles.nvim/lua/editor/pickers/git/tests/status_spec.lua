local git_diff = require('git.diff')
local git_status = require('git.status')
local status = require('editor.pickers.git.status')
local stub = require('luassert.stub')

describe('editor.pickers.git.status', function()
  local snapshot
  local notify

  --- @param change git.status.File
  --- @return editor.pickers.git.ChangedFile
  local function file(change)
    return { path = '/repo/' .. change.path, root = '/repo', change = change }
  end

  before_each(function()
    snapshot = assert:snapshot()
    notify = stub(vim, 'notify')
  end)

  after_each(function()
    snapshot:revert()
  end)

  it('lists files by their absolute path', function()
    local change = { path = 'lua/a.lua', staged = 'modified' }
    stub(vim.fs, 'root', '/repo')
    stub(git_status, 'files', function()
      return { change }
    end)

    local items = status.source.items({ cwd = '/repo/lua', buffer = 0 })

    assert.same({ file(change) }, items)
  end)

  it('reports errors', function()
    stub(git_status, 'files', function()
      return nil, { code = 'not_a_repository', message = 'no repo' }
    end)

    assert.has_error(function()
      status.source.items({ cwd = '/', buffer = 0 })
    end, 'no repo')
  end)

  it('shows what is staged before what is not', function()
    local function text(change)
      change.path = 'a'
      return status.source.text(file(change))
    end

    assert.equal('M  a', text({ staged = 'modified' }))
    assert.equal(' M a', text({ unstaged = 'modified' }))
    assert.equal(' ? a', text({ unstaged = 'untracked' }))
  end)

  it('formats rows without shifting the matches', function()
    local text = 'M  lua/a.lua'

    for _, segment in ipairs(status.format(text)) do
      if segment.offset then
        local last = segment.offset + #segment.text
        assert.equal(segment.text, text:sub(segment.offset + 1, last))
      end
    end
  end)

  it('previews both names of a renamed file', function()
    local patch = stub(git_diff, 'patch', function()
      return 'diff\n'
    end)

    local preview = status.preview(
      file({ path = 'new', staged = 'renamed', previous_path = 'old' }),
      { cwd = '/', buffer = 0 }
    )

    assert.same({ 'diff' }, preview and preview.lines)
    assert
      .stub(patch).was
      .called_with({ cwd = '/repo', paths = { 'new', 'old' } })
  end)

  it('does not open deleted files', function()
    local deleted = file({ path = 'gone', staged = 'deleted' })

    status.actions.open(deleted, { cwd = '/', buffer = 0 })

    assert.equal(-1, vim.fn.bufnr(deleted.path))
    assert.stub(notify).was.called(1)
  end)
end)
