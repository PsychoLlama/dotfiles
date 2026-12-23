local cli = require('zoxide.cli')
local stub = require('luassert.stub')

describe('zoxide.cli', function()
  local snapshot

  --- Fake the process `vim.system` would spawn.
  --- @param result { code: integer, stdout?: string, stderr?: string }
  local function stub_system(result)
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
      local system =
        stub_system({ code = 0, stdout = '12.5 /a/dot\n   0.4 /b/my dot\n' })

      local matches = cli.query({ 'dot', 'nvim' })

      assert.same({
        { path = '/a/dot', score = 12.5 },
        { path = '/b/my dot', score = 0.4 },
      }, matches)
      assert.stub(system).was.called_with(
        { 'zoxide', 'query', '--list', '--score', '--', 'dot', 'nvim' },
        { text = true }
      )
    end)

    it('reports why a lookup failed', function()
      stub_system({ code = 1, stderr = 'zoxide: bad database\n' })

      local paths, err = cli.query({ 'dot' })

      assert.is_nil(paths)
      assert.equal('zoxide: bad database', err)
    end)

    it('reports a missing executable', function()
      stub(vim, 'system', function()
        error('ENOENT: no such file or directory')
      end)
      stub(vim.fn, 'executable', function()
        return 0
      end)

      local paths, err = cli.query({ 'dot' })

      assert.is_nil(paths)
      assert.equal('`zoxide` is not executable', err)
    end)

    it('reports any other failure to run', function()
      stub(vim, 'system', function()
        error('interrupted')
      end)

      local paths, err = cli.query({ 'dot' })

      assert.is_nil(paths)
      assert.matches('could not run `zoxide`: .*interrupted', err or '')
    end)
  end)
end)
