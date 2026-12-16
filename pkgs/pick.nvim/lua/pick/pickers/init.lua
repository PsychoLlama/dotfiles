--- @brief
--- Built-in pickers, loaded on first use.

--- @class pick.Pickers
--- @field buffers pick.Picker<pick.Buffer>
--- @field directories pick.Picker<pick.Directory>
--- @field files pick.Picker<pick.File>
--- @field grep pick.Picker<pick.Match>

--- @type pick.Pickers
return setmetatable({}, {
  __index = function(pickers, name)
    pickers[name] = require('pick.pickers.' .. name)
    return pickers[name]
  end,
})
