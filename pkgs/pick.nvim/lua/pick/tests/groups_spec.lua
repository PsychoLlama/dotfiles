local fake = require('pick.tests.support.backend')
local groups = require('pick.groups')

describe('pick.groups', function()
  local function picker(name)
    return fake.picker({ name = name })
  end

  --- @param group pick.Group
  --- @return string[]
  local function names(group)
    local source = groups.palette(group).source
    return vim.tbl_map(source.text, source.items({ cwd = '/' }))
  end

  local tree = {
    name = 'root',
    children = {
      picker('top'),
      {
        name = 'core',
        children = {
          picker('pkg'),
          { name = 'deep', children = { picker('leaf') } },
        },
      },
    },
  }

  it('lists pickers at any depth', function()
    assert.same({ 'top', 'core : pkg', 'core : deep : leaf' }, names(tree))
  end)

  it('rearranges a tree without changing it', function()
    local mapped = groups.map(tree, function(child, path)
      if child.name == 'top' then
        return { name = 'moved', children = { child } }
      elseif path[2] ~= 'deep' then
        return vim.tbl_extend('force', child, { name = 'packages' })
      end

      return nil
    end)

    assert.same({ 'moved : top', 'core : packages' }, names(mapped))
    assert.equal(3, #groups.flatten(tree))
  end)

  it('drops groups left empty', function()
    local mapped = groups.map(tree, function(child, path)
      return #path == 0 and child or nil
    end)

    assert.same({ 'top' }, names(mapped))
  end)
end)
