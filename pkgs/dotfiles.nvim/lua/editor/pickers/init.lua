--- @brief
--- Pickers for the `core` library, named after its modules.

--- @type picker.Group
return {
  name = 'core',
  children = {
    require('editor.pickers.pkg'),
    require('editor.pickers.lsp'),
  },
}
