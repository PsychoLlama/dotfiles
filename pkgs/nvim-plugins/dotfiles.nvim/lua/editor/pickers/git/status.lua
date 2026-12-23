--- @brief
--- Files with uncommitted changes: staged, unstaged, or untracked.

local get_target = require('editor.pickers.git.target')

--- Rendering an enormous patch would be noticeable.
local MAX_PREVIEW_LINES = 5000

--- Same as `git status --short`.
--- @type table<git.diff.Status, string>
local LETTERS = {
  added = 'A',
  deleted = 'D',
  modified = 'M',
  renamed = 'R',
  type_changed = 'T',
  unmerged = 'U',
  untracked = '?',
}

--- @class editor.pickers.git.ChangedFile: picker.File
--- @field root string Repository root.
--- @field change git.status.File

--- @param file editor.pickers.git.ChangedFile
--- @return boolean
local function is_deleted(file)
  return file.change.unstaged == 'deleted'
    or (file.change.staged == 'deleted' and not file.change.unstaged)
end

--- @param name 'open'|'split'|'vsplit'|'tab'
--- @return picker.Action<editor.pickers.git.ChangedFile>
local function unless_deleted(name)
  return function(file)
    if is_deleted(file) then
      vim.notify(
        ('`%s` was deleted'):format(file.change.path),
        vim.log.levels.WARN
      )
    else
      require('picker').actions.file[name](file)
    end
  end
end

--- @type picker.Picker<editor.pickers.git.ChangedFile>
return {
  name = 'status',

  source = {
    ranking = 'path',

    items = function(ctx)
      local cwd = get_target(ctx).cwd
      local files, err = require('git.status').files({ cwd = cwd })

      if not files then
        error(assert(err).message, 0)
      end

      local root = vim.fs.root(cwd, '.git') or cwd
      return vim.tbl_map(function(change)
        return {
          path = vim.fs.joinpath(root, change.path),
          root = root,
          change = change,
        }
      end, files)
    end,

    text = function(file)
      local change = file.change
      local staged = LETTERS[change.staged] or ' '
      local unstaged = LETTERS[change.unstaged] or ' '

      return staged .. unstaged .. ' ' .. change.path
    end,
  },

  format = function(text)
    local segments = {
      { text = text:sub(1, 1), hl = 'Added' },
      { text = text:sub(2, 2), hl = 'Removed' },
      { text = '  ' },
    }

    for _, segment in ipairs(require('picker').format.path(text:sub(4))) do
      segment.offset = segment.offset and segment.offset + 3
      table.insert(segments, segment)
    end

    return segments
  end,

  preview = function(file)
    local change = file.change
    if change.unstaged == 'untracked' then
      return require('picker').previews.file(file)
    end

    local patch, err = require('git.diff').patch({
      cwd = file.root,
      paths = { change.path, change.previous_path },
    })

    if not patch then
      return { lines = vim.split(assert(err).message, '\n') }
    elseif patch == '' then
      return { lines = { 'Same as the last commit' } }
    end

    local lines = vim.split(patch, '\n', { trimempty = true })
    return {
      lines = vim.list_slice(lines, 1, MAX_PREVIEW_LINES),
      filetype = 'diff',
    }
  end,

  actions = {
    open = unless_deleted('open'),
    split = unless_deleted('split'),
    vsplit = unless_deleted('vsplit'),
    tab = unless_deleted('tab'),
  },
}
