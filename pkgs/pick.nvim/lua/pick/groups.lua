--- @brief
--- Trees of pickers. Pickers don't know where they are grouped, so a group can
--- be rearranged however you like.

--- @class pick.Groups
local M = {}

--- A picker and the groups leading to it, outermost first.
--- @class pick.groups.Entry
--- @field picker pick.Picker
--- @field path string[]

--- @type pick.Group
M.builtin = {
  name = 'pick',
  children = {
    require('pick.pickers.files'),
    require('pick.pickers.directories'),
    require('pick.pickers.grep'),
    require('pick.pickers.buffers'),
  },
}

--- List every picker in a group, at any depth. Paths leave out the group's own
--- name.
--- @param group pick.Group
--- @return pick.groups.Entry[]
function M.flatten(group)
  local entries = {}

  --- @param children (pick.Picker|pick.Group)[]
  --- @param path string[]
  local function visit(children, path)
    for _, child in ipairs(children) do
      if child.children then
        visit(
          child.children,
          vim.list_extend({ unpack(path) }, { child.name })
        )
      else
        table.insert(entries, { picker = child, path = path })
      end
    end
  end

  visit(group.children, {})

  return entries
end

--- Copy a group, replacing every picker in it. Groups left empty are dropped.
--- @param group pick.Group
--- @param fn fun(picker: pick.Picker, path: string[]): pick.Picker|pick.Group|nil
---   Return `nil` to leave the picker out.
--- @return pick.Group
function M.map(group, fn)
  --- @param parent pick.Group
  --- @param path string[]
  --- @return pick.Group
  local function visit(parent, path)
    local children = {}

    for _, child in ipairs(parent.children) do
      if child.children then
        --- @cast child pick.Group
        local copy =
          visit(child, vim.list_extend({ unpack(path) }, { child.name }))

        if #copy.children > 0 then
          table.insert(children, copy)
        end
      else
        --- @cast child pick.Picker
        children[#children + 1] = fn(child, path)
      end
    end

    return { name = parent.name, children = children }
  end

  return visit(group, {})
end

--- Make a picker that opens the pickers in a group. They search the same
--- directory.
--- @param group pick.Group
--- @return pick.Picker<pick.groups.Entry>
function M.palette(group)
  return {
    name = group.name,

    source = {
      items = function()
        return M.flatten(group)
      end,

      text = function(entry)
        local names = vim.list_extend({ unpack(entry.path) }, {
          entry.picker.name,
        })

        return table.concat(names, ' : ')
      end,
    },

    actions = {
      open = function(entry, ctx)
        require('pick').open(entry.picker, { cwd = ctx.cwd })
      end,
    },
  }
end

return M
