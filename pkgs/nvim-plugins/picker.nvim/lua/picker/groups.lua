--- @brief
--- Trees of pickers. Pickers don't know where they are grouped, so a group can
--- be rearranged however you like.

--- @class picker.Groups
local M = {}

local SEPARATOR = ' › '

--- A picker and the groups leading to it, outermost first.
--- @class picker.groups.Entry
--- @field picker picker.Picker
--- @field path string[]

--- @type picker.Group
M.builtin = {
  name = 'builtin',
  children = {
    require('picker.pickers.files'),
    require('picker.pickers.directories'),
    require('picker.pickers.grep'),
    require('picker.pickers.buffers'),
  },
}

--- List every picker in a group, at any depth. Paths leave out the group's own
--- name.
--- @param group picker.Group
--- @return picker.groups.Entry[]
function M.flatten(group)
  local entries = {}

  --- @param children (picker.Picker|picker.Group)[]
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
--- @param group picker.Group
--- @param fn fun(picker: picker.Picker, path: string[]): picker.Picker|picker.Group|nil
---   Return `nil` to leave the picker out.
--- @return picker.Group
function M.map(group, fn)
  --- @param parent picker.Group
  --- @param path string[]
  --- @return picker.Group
  local function visit(parent, path)
    local children = {}

    for _, child in ipairs(parent.children) do
      if child.children then
        --- @cast child picker.Group
        local copy =
          visit(child, vim.list_extend({ unpack(path) }, { child.name }))

        if #copy.children > 0 then
          table.insert(children, copy)
        end
      else
        --- @cast child picker.Picker
        children[#children + 1] = fn(child, path)
      end
    end

    return { name = parent.name, children = children }
  end

  return visit(group, {})
end

--- Dim the separators between names.
--- @param text string
--- @return picker.Segment[]
local function format_names(text)
  local segments = {}
  local offset = 0

  for name in vim.gsplit(text, SEPARATOR, { plain = true }) do
    if offset > 0 then
      table.insert(segments, { text = SEPARATOR, hl = 'PickerSeparator' })
    end

    table.insert(segments, { text = name, offset = offset })
    offset = offset + #name + #SEPARATOR
  end

  return segments
end

--- Make a picker that opens the pickers in a group. They search the same
--- directory.
--- @param group picker.Group
--- @return picker.Picker<picker.groups.Entry>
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

        return table.concat(names, SEPARATOR)
      end,
    },

    format = format_names,

    actions = {
      open = function(entry, ctx)
        require('picker').open(entry.picker, { cwd = ctx.cwd })
      end,
    },
  }
end

return M
