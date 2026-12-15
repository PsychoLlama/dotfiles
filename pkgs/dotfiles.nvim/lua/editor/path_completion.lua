--- File paths as a `'complete'` source. See `:help complete-functions`.

local M = {}

--- Split the path under the cursor into its directory and the name being typed.
--- @param text string Line contents before the cursor.
--- @return string|nil directory Includes the trailing slash.
--- @return string name
local function parse(text)
  local path = text:match('[^%s"\'`<>|()%[%]{}=,;:]*$')
  local directory, name = path:match('^(.*/)([^/]*)$')

  return directory, name or ''
end

--- Find the directory on disk. Relative paths start from the buffer's file.
--- @param directory string
--- @return string
local function resolve(directory)
  local expanded = vim.fs.normalize(directory)

  if vim.startswith(expanded, '/') then
    return expanded
  end

  return vim.fs.joinpath(vim.fn.expand('%:p:h'), expanded)
end

--- @param directory string
--- @param text string Line contents before the cursor.
--- @return boolean
local function is_path(directory, text)
  -- URLs and comments.
  if vim.startswith(directory, '//') then
    return false
  end

  -- A lone slash is more often division, a comment, or a closing tag.
  if directory == '/' and not text:match('["\'`=%a:]%s*/[^/]*$') then
    return false
  end

  return vim.fn.isdirectory(resolve(directory)) == 1
end

--- @param findstart 0|1
--- @param base string
--- @return integer|table[]
function M.complete(findstart, base)
  local col = vim.api.nvim_win_get_cursor(0)[2]
  local text = vim.api.nvim_get_current_line():sub(1, col)

  if findstart == 1 then
    local directory, name = parse(text)
    if not directory or not is_path(directory, text) then
      return -2
    end

    return col - #name
  end

  local directory = parse(text)
  if not directory then
    return {}
  end

  local show_hidden = vim.startswith(base, '.')
  local items = {}

  for name, type in vim.fs.dir(resolve(directory)) do
    local is_hidden = vim.startswith(name, '.')

    if
      vim.startswith(name:lower(), base:lower())
      and (show_hidden or not is_hidden)
    then
      table.insert(items, {
        word = name,
        abbr = type == 'directory' and name .. '/' or name,
        kind = type == 'directory' and 'Folder' or 'File',
        user_data = 'path',
      })
    end
  end

  table.sort(items, function(a, b)
    return a.word < b.word
  end)

  return items
end

return M
