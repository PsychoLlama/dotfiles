--- @brief
--- Every project, last modified first.

--- @type picker.Picker<project.Project>
return {
  name = 'projects',

  source = {
    -- Many projects share a name. Prefer the one last worked on.
    ranking = 'history',

    items = function()
      local projects, err = require('project').list()

      return projects or error(err, 0)
    end,

    text = function(project)
      return project.owner .. '/' .. project.name
    end,
  },

  format = function(text)
    return require('picker').format.path(text)
  end,

  preview = function(project)
    return require('picker').previews.directory(project)
  end,

  actions = {
    open = function(project)
      require('project').open(project.path)
    end,
  },
}
