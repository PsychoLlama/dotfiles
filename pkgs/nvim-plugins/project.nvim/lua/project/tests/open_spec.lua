local open = require('project.open')

describe('project.open', function()
  local origin

  before_each(function()
    origin = vim.fn.getcwd()
  end)

  after_each(function()
    vim.cmd.cd(vim.fn.fnameescape(origin))
  end)

  it('opens the directory and makes it the working directory', function()
    -- Includes characters that commands would expand.
    local path = vim.fn.tempname() .. ' %odd #dir'
    vim.fn.mkdir(path)
    path = assert(vim.uv.fs_realpath(path))

    open.run(path)

    assert.equal(path, vim.fn.getcwd())
    assert.equal(1, vim.fn.haslocaldir())
    assert.equal(path, vim.fs.normalize(vim.api.nvim_buf_get_name(0)))
  end)
end)
