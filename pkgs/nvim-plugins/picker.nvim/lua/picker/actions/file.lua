--- @brief
--- Actions for items that point at a file.

--- @class picker.File
--- @field path string Absolute path.
--- @field buffer? integer An existing buffer to show instead of `path`.
--- @field line? integer Where to put the cursor, from one.
--- @field column? integer In bytes, from one.

local M = {}

--- Show the file in the current window.
--- @param file picker.File
function M.open(file)
  -- Unlike `:edit`, this keeps unsaved changes when the file is already open.
  local buffer = file.buffer or vim.fn.bufadd(file.path)
  vim.bo[buffer].buflisted = true
  vim.cmd.buffer(buffer)

  if file.line then
    local last = vim.api.nvim_buf_line_count(buffer)
    local line = math.min(file.line, last)
    vim.api.nvim_win_set_cursor(0, { line, (file.column or 1) - 1 })
    vim.cmd.normal({ 'zz', bang = true })
  end
end

--- Show the file in a horizontal split.
--- @param file picker.File
function M.split(file)
  vim.cmd.split()
  M.open(file)
end

--- Show the file in a vertical split.
--- @param file picker.File
function M.vsplit(file)
  vim.cmd.vsplit()
  M.open(file)
end

--- Show the file in a new tab.
--- @param file picker.File
function M.tab(file)
  vim.cmd('tab split')
  M.open(file)
end

return M
