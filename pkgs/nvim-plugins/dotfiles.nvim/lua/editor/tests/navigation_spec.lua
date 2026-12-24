local navigation = require('editor.navigation')

describe('editor.navigation', function()
  local opened
  local root

  --- @param path string Relative to `root`.
  local function edit(path)
    vim.cmd.edit(vim.fn.fnameescape(vim.fs.joinpath(root, path)))
  end

  before_each(function()
    opened = nil
    package.loaded['navitron'] = {
      open = function(path)
        opened = path
      end,
    }

    root = vim.fn.tempname()
    vim.fn.mkdir(vim.fs.joinpath(root, '.git'), 'p')
    vim.fn.mkdir(vim.fs.joinpath(root, 'worktree/src'), 'p')
  end)

  after_each(function()
    package.loaded['navitron'] = nil
    vim.cmd.bwipeout({ bang = true })
    vim.fn.delete(root, 'rf')
  end)

  it('opens the repository around the file', function()
    edit('worktree/src/file')
    navigation.open_project_root()

    assert.equal(root, opened)
  end)

  it('stops at a worktree instead of the main checkout', function()
    local worktree = vim.fs.joinpath(root, 'worktree')
    vim.fn.writefile({ 'gitdir: x' }, vim.fs.joinpath(worktree, '.git'))

    edit('worktree/src/file')
    navigation.open_project_root()

    assert.equal(worktree, opened)
  end)
end)
