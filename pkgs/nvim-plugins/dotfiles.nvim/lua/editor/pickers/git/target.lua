--- @brief
--- Finds what the current buffer shows, and where to run `git` for it.

--- @class editor.pickers.git.Target
--- @field cwd string Directory to run `git` in.
--- @field file? string Name of the file in `cwd`. `nil` for the directory.

--- @param ctx picker.Context
--- @return editor.pickers.git.Target
return function(ctx)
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
