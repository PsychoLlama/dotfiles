local project = require('project')
local projects = require('editor.pickers.projects')
local stub = require('luassert.stub')

describe('editor.pickers.projects', function()
  local snapshot
  local context = { cwd = '/', buffer = 0 }

  --- @type project.Project
  local editor =
    { name = 'editor', owner = 'me', path = '/p/me/editor', modified = 1 }

  before_each(function()
    snapshot = assert:snapshot()
  end)

  after_each(function()
    snapshot:revert()
  end)

  it('lists projects by owner and name', function()
    stub(project, 'list', function()
      return { editor }
    end)

    assert.same({ editor }, projects.source.items(context))
    assert.equal('me/editor', projects.source.text(editor))
  end)

  it('reports errors', function()
    stub(project, 'list', function()
      return nil, 'no projects'
    end)

    assert.has_error(function()
      projects.source.items(context)
    end, 'no projects')
  end)

  it('opens the project', function()
    local open = stub(project, 'open')

    projects.actions.open(editor, context)

    assert.stub(open).was.called_with('/p/me/editor')
  end)
end)
