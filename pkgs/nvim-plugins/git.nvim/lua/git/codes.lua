--- @brief
--- The letters git uses for what happened to a file.

--- @type table<string, git.diff.Status>
return {
  A = 'added',
  D = 'deleted',
  M = 'modified',
  R = 'renamed',
  T = 'type_changed',
  U = 'unmerged',
}
