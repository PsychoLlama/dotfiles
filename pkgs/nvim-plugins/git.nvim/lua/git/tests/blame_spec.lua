local blame = require('git.blame')
local cli = require('git.cli')
local stub = require('luassert.stub')
local support = require('git.tests.support')

describe('git.blame.lines', function()
  local snapshot

  local COMMITTED = ('a'):rep(40)
  local UNCOMMITTED = ('0'):rep(40)

  before_each(function()
    snapshot = assert:snapshot()
  end)

  after_each(function()
    snapshot:revert()
  end)

  it('returns the commit behind each line', function()
    support.stub_git({
      blame = table.concat({
        COMMITTED .. ' 1 3 2',
        'author Some One',
        'author-mail <one@example.com>',
        'author-time 1700000000',
        'author-tz +0000',
        'committer Somebody Else',
        'summary Fix the thing',
        'boundary',
        'filename a.lua',
        '\tauthor = nil',
        COMMITTED .. ' 2 4',
        '\t',
        UNCOMMITTED .. ' 5 5 1',
        'author Not Committed Yet',
        'summary Version of a.lua from a.lua',
        'filename a.lua',
        '\tlocal x',
        '',
      }, '\n'),
    })

    local commit = {
      hash = COMMITTED,
      author = {
        name = 'Some One',
        email = 'one@example.com',
        time = 1700000000,
      },
      summary = 'Fix the thing',
    }

    assert.same({
      { line = 3, commit = commit },
      { line = 4, commit = commit },
      { line = 5 },
    }, blame.lines('a.lua', { range = { 3, 5 } }))
  end)

  it('blames the given contents', function()
    local run = support.stub_git({ blame = '' })

    local opts = { cwd = '/repo', contents = 'hi\n' }
    blame.lines('a.lua', opts)

    assert.stub(run).was.called_with(
      { 'blame', '--porcelain', '--contents', '-', '--', 'a.lua' },
      opts,
      'hi\n'
    )
  end)

  it('reports an untracked file', function()
    stub(cli, 'run', function()
      return nil,
        cli.error('command_failed', "fatal: no such path 'a.lua' in HEAD")
    end)

    local lines, err = blame.lines('a.lua')

    assert.is_nil(lines)
    assert.equal('not_tracked', err and err.code)
  end)
end)
