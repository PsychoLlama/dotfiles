local config = require('project.config')

describe('project.config', function()
  after_each(config.reset)

  it('expands the root', function()
    config.set({ root = '~/projects/' })

    local conf = assert(config.get())
    assert.equal(vim.fs.joinpath(vim.uv.os_homedir(), 'projects'), conf.root)
  end)

  it('requires a root', function()
    assert.has_error(function()
      --- @diagnostic disable-next-line: missing-fields
      config.set({})
    end)
  end)
end)
