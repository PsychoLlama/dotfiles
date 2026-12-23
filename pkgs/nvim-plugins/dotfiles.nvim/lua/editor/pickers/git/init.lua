--- @brief
--- Pickers for the repository around the current buffer.

--- @type picker.Group
return {
  name = 'git',
  children = {
    require('editor.pickers.git.log'),
    require('editor.pickers.git.status'),
  },
}
