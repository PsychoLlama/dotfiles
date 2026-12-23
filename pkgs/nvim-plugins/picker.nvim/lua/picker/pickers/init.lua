--- @brief
--- Built-in pickers, loaded on first use.

--- @class picker.Pickers
--- @field buffers picker.Picker<picker.Buffer>
--- @field directories picker.Picker<picker.Directory>
--- @field files picker.Picker<picker.File>
--- @field grep picker.Picker<picker.Match>

--- @type picker.Pickers
return setmetatable({}, {
  __index = function(pickers, name)
    pickers[name] = require('picker.pickers.' .. name)
    return pickers[name]
  end,
})
