local M = {}

--- Open a directory and make it the window's working directory.
--- @param path string
function M.run(path)
  -- Not `:edit` and `:lcd`: they expand `%`, `#` and wildcards in the path.
  local buf = vim.fn.bufadd(path)
  vim.bo[buf].buflisted = true
  vim.api.nvim_win_set_buf(0, buf)
  vim.fn.chdir(path, 'window')
end

return M
