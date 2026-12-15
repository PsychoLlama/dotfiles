local cli = require('zoxide.cli')
local stub = require('luassert.stub')

describe('zoxide.cli', function()
  local snapshot

  --- Fake the process `vim.system` would spawn.
  --- @param result { code: integer, stdout?: string, stderr?: string }
  --- @param installed? boolean Whether `zoxide` is on the path. Default: true.
  local function stub_system(result, installed)
    stub(vim.fn, 'executable', function()
      return installed == false and 0 or 1
    end)

    return stub(vim, 'system', function()
      return {
        wait = function()
          return result
        end,
      }
    end)
  end

  before_each(function()
    snapshot = assert:snapshot()
  end)

  after_each(function()
    snapshot:revert()
  end)

  describe('query', function()
    it('returns the ranked matches', function()
      local system = stub_system({ code = 0, stdout = '/a/dot\n/b/dot\n' })

      local paths = cli.query({ 'dot', 'nvim' })

      assert.same({ '/a/dot', '/b/dot' }, paths)
      assert
        .stub(system).was
        .called_with(
          { 'zoxide', 'query', '--list', '--', 'dot', 'nvim' },
          { text = true }
        )
    end)

    it('reports why a lookup failed', function()
      stub_system({ code = 1, stderr = 'zoxide: bad database\n' })

      local paths, err = cli.query({ 'dot' })

      assert.is_nil(paths)
      assert.equal('zoxide: bad database', err)
    end)

    it('reports a missing executable instead of spawning', function()
      local system = stub_system({ code = 0 }, false)

      local paths, err = cli.query({ 'dot' })

      assert.is_nil(paths)
      assert.equal('`zoxide` is not installed', err)
      assert.stub(system).was.not_called()
    end)
  end)
end)
