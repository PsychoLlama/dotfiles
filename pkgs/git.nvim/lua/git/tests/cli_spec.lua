local cli = require('git.cli')
local stub = require('luassert.stub')

describe('git.cli', function()
  local snapshot

  --- Fake the process `vim.system` would spawn.
  --- @param result { code: integer, stdout: string, stderr: string }
  local function stub_system(result)
    return stub(vim, 'system', function(_, _, on_exit)
      on_exit(result)
    end)
  end

  --- @param args string[]
  --- @param opts? git.Opts
  local function run(args, opts)
    return vim.async.run(cli.run, args, opts):wait(1000)
  end

  before_each(function()
    snapshot = assert:snapshot()
  end)

  after_each(function()
    snapshot:revert()
  end)

  it('returns the output untouched', function()
    stub_system({ code = 0, stdout = '\nabc\n', stderr = '' })

    assert.equal('\nabc\n', run({ 'rev-parse' }))
  end)

  it('identifies a missing repository', function()
    stub_system({
      code = 128,
      stdout = '',
      stderr = 'warning: Not a git repository. Use --no-index\nusage: ...\n',
    })

    local stdout, err = run({ 'status' })

    assert.is_nil(stdout)
    assert.same({
      code = 'not_a_repository',
      message = 'not a git repository',
    }, err)
  end)

  it('reports why a command failed', function()
    stub_system({ code = 1, stdout = '', stderr = 'fatal: bad revision\n' })

    local stdout, err = run({ 'log' })

    assert.is_nil(stdout)
    assert.same({
      code = 'command_failed',
      message = 'fatal: bad revision',
    }, err)
  end)

  it('reports a failure to start', function()
    stub(vim, 'system', function()
      error('ENOENT: no such file or directory')
    end)

    local stdout, err = run({ 'log' }, { cwd = '/nope' })

    assert.is_nil(stdout)
    assert.equal('command_failed', err and err.code)
  end)
end)
