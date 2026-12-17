local cli = require('git.cli')
local stub = require('luassert.stub')

local M = {}

--- Fake `git`, keyed by subcommand. One without an answer fails.
--- @param answers table<string, string>
function M.stub_git(answers)
  return stub(cli, 'run', function(args)
    local stdout = answers[args[1]]
    if stdout then
      return stdout
    end

    return nil, cli.error('command_failed', args[1])
  end)
end

return M
