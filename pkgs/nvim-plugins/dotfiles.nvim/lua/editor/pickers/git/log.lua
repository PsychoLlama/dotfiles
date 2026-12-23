--- @brief
--- Commits that touched the current buffer's file or directory.

--- Rendering an enormous patch would be noticeable.
local MAX_PREVIEW_LINES = 5000

--- @class editor.pickers.git.Commit
--- @field hash string Abbreviated.

--- What to show the history of.
--- @class editor.pickers.git.Target
--- @field cwd string Directory to run `git` in.
--- @field file? string Name of the file in `cwd`. `nil` for the directory.

--- @param ctx picker.Context
--- @return editor.pickers.git.Target
local function get_target(ctx)
  local name = vim.api.nvim_buf_get_name(ctx.buffer)

  if vim.fn.isdirectory(name) == 1 then
    return { cwd = name }
  end

  local is_file = name ~= ''
    and vim.bo[ctx.buffer].buftype == ''
    and not name:find('^%a[%w+.-]*://')

  if is_file then
    return { cwd = vim.fs.dirname(name), file = vim.fs.basename(name) }
  end

  return { cwd = ctx.cwd }
end

--- Show the commit through fugitive.
--- @param name 'open'|'split'|'vsplit'|'tab'
--- @return picker.Action<editor.pickers.git.Commit>
local function with_fugitive(name)
  return function(commit, ctx)
    local git_dir = vim.fn.FugitiveExtractGitDir(get_target(ctx).cwd)
    local url = vim.fn.FugitiveFind(commit.hash, git_dir)
    require('picker').actions.file[name]({ path = url })
  end
end

--- @type picker.Picker<editor.pickers.git.Commit>
return {
  name = 'log',

  source = {
    command = function(ctx)
      local target = get_target(ctx)

      -- stylua: ignore
      local command = {
        'git',
        '-C', target.cwd,
        '--literal-pathspecs',
        'log',
        '-z',
        '--no-color',
        '--no-show-signature',
        '--date=short',
        '--format=%h%x09%ad%x09%an%x09%s',
      }

      if target.file then
        table.insert(command, '--follow')
      end

      return vim.list_extend(command, { '--', target.file or '.' })
    end,

    parse = function(text)
      return { hash = text:match('^%x+') }
    end,
  },

  format = function(text)
    local date_start, author_start, subject_start =
      text:match('^%x+\t()[^\t]*\t()[^\t]*\t()')

    local hash = text:sub(1, date_start - 2)
    local date = text:sub(date_start, author_start - 2)
    local author = text:sub(author_start, subject_start - 2)
    local subject = text:sub(subject_start)

    return {
      { text = hash, offset = 0, hl = 'Identifier' },
      { text = '  ' },
      { text = subject, offset = subject_start - 1 },
      { text = '  ' },
      { text = author, offset = author_start - 1, hl = 'Comment' },
      { text = '  ' },
      { text = date, offset = date_start - 1, hl = 'Comment' },
    }
  end,

  preview = function(commit, ctx)
    local show = require('git.commit').show
    local target = get_target(ctx)
    local text, err =
      show(commit.hash, { cwd = target.cwd, path = target.file or '.' })

    -- The file had another name back then.
    if text == '' then
      text, err = show(commit.hash, { cwd = target.cwd })
    end

    if not text then
      return { lines = vim.split(assert(err).message, '\n') }
    end

    local lines = vim.split(text, '\n', { trimempty = true })
    return {
      lines = vim.list_slice(lines, 1, MAX_PREVIEW_LINES),
      filetype = 'git',
    }
  end,

  actions = {
    open = with_fugitive('open'),
    split = with_fugitive('split'),
    vsplit = with_fugitive('vsplit'),
    tab = with_fugitive('tab'),
  },
}
