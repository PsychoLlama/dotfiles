--- @brief
--- Pickers for the editor itself.

--- @type pick.Group
return {
  name = 'core',
  children = {
    require('editor.pickers.packages'),
    require('editor.pickers.servers'),
  },
}
