--- @brief
--- Pickers for the editor itself.

--- @type picker.Group
return {
  name = 'core',
  children = {
    require('editor.pickers.packages'),
    require('editor.pickers.servers'),
  },
}
