--- @brief
--- Lists what is in a directory.

--- @param directory { path: string }
--- @return picker.Preview
return function(directory)
  local directories, files = {}, {}

  for name, kind in vim.fs.dir(directory.path) do
    if kind == 'directory' then
      table.insert(directories, name .. '/')
    else
      table.insert(files, name)
    end
  end

  table.sort(directories)
  table.sort(files)

  return { lines = vim.list_extend(directories, files) }
end
