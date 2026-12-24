local config = require('project.config')
local list = require('project.list')

describe('project.list', function()
  local root

  --- @param path string Relative to `root`.
  --- @param modified integer
  local function make_project(path, modified)
    local dir = vim.fs.joinpath(root, path)
    vim.fn.mkdir(dir, 'p')
    assert(vim.uv.fs_utime(dir, modified, modified))
  end

  --- @return string[]
  local function names()
    return vim.tbl_map(function(project)
      return project.owner .. '/' .. project.name
    end, assert(list.run()))
  end

  before_each(function()
    root = vim.fn.tempname()
    vim.fn.mkdir(root, 'p')
    config.set({ root = root })
  end)

  after_each(function()
    config.reset()
    vim.fn.delete(root, 'rf')
  end)

  it('describes each project', function()
    make_project('me/editor', 100)

    assert.same({
      {
        name = 'editor',
        owner = 'me',
        path = vim.fs.joinpath(root, 'me/editor'),
        modified = 100,
      },
    }, list.run())
  end)

  it('puts the last modified first', function()
    make_project('a/old', 100)
    make_project('b/new', 300)
    make_project('c/middle', 200)

    assert.same({ 'b/new', 'c/middle', 'a/old' }, names())
  end)

  it('only lists visible directories', function()
    make_project('me/editor', 100)
    make_project('me/.cache', 100)
    make_project('.hidden/project', 100)
    vim.fn.writefile({}, vim.fs.joinpath(root, 'file'))
    vim.fn.writefile({}, vim.fs.joinpath(root, 'me/file'))

    assert.same({ 'me/editor' }, names())
  end)

  it('follows symlinks', function()
    local target = vim.fn.tempname()
    vim.fn.mkdir(target)
    vim.fn.mkdir(vim.fs.joinpath(root, 'me'))
    assert(vim.uv.fs_symlink(target, vim.fs.joinpath(root, 'me/link')))

    assert.same({ 'me/link' }, names())
  end)

  it('notices changes right away', function()
    make_project('me/one', 100)
    assert.same({ 'me/one' }, names())

    vim.fn.delete(vim.fs.joinpath(root, 'me/one'), 'd')
    assert.same({}, names())
  end)

  it('reports a root it cannot read', function()
    config.set({ root = vim.fs.joinpath(root, 'missing') })

    local projects, err = list.run()

    assert.is_nil(projects)
    assert.matches('missing', err or '')
  end)

  it('reports missing configuration', function()
    config.reset()

    local projects, err = list.run()

    assert.is_nil(projects)
    assert.matches('setup', err or '')
  end)
end)
