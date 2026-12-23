--- @brief
--- Shows the content of a file, without opening it.

local uv = vim.uv

--- Reading more would be noticeable.
local MAX_BYTES = 1024 * 1024

--- Highlighting gives up sooner. It suffers from long lines most.
local MAX_HIGHLIGHTED_BYTES = 256 * 1024
local MAX_HIGHLIGHTED_LINE = 1000

--- @param path string
--- @param done fun(content?: string, problem?: string)
local function read(path, done)
  uv.fs_stat(path, function(stat_err, stat)
    if not stat then
      return done(nil, stat_err)
    elseif stat.type ~= 'file' then
      return done(nil, 'Not a regular file')
    elseif stat.size > MAX_BYTES then
      return done(nil, 'Too large to preview')
    end

    uv.fs_open(path, 'r', 0, function(open_err, file)
      if not file then
        return done(nil, open_err)
      end

      uv.fs_read(file, stat.size, 0, function(read_err, content)
        uv.fs_close(file)
        done(content, read_err)
      end)
    end)
  end)
end

--- @param lines string[]
--- @return boolean
local function can_highlight(lines)
  local bytes = 0

  for _, line in ipairs(lines) do
    bytes = bytes + #line
    if #line > MAX_HIGHLIGHTED_LINE or bytes > MAX_HIGHLIGHTED_BYTES then
      return false
    end
  end

  return true
end

--- @param file picker.File
--- @param lines string[]
--- @param filetype? string
--- @return picker.Preview
local function to_preview(file, lines, filetype)
  return {
    lines = lines,
    line = file.line,
    filetype = can_highlight(lines) and filetype or nil,
  }
end

--- @async
--- @param file picker.File
--- @return picker.Preview
return function(file)
  -- Buffers can have unsaved changes.
  if file.buffer and vim.api.nvim_buf_is_loaded(file.buffer) then
    return to_preview(
      file,
      vim.api.nvim_buf_get_lines(file.buffer, 0, -1, false),
      vim.bo[file.buffer].filetype
    )
  end

  local content, problem --- @type string?, string?
  vim.async.await(function(done)
    read(
      file.path,
      vim.schedule_wrap(function(...)
        content, problem = ...
        done()
      end)
    )
  end)

  if not content then
    return { lines = { problem or 'Could not read the file' } }
  elseif content:find('\0', 1, true) then
    return { lines = { 'Binary file' } }
  end

  local lines = vim.split(content, '\n', { plain = true })
  if #lines > 1 and lines[#lines] == '' then
    table.remove(lines)
  end

  return to_preview(
    file,
    lines,
    vim.filetype.match({ filename = file.path, contents = lines })
  )
end
