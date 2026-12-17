--- @brief
--- Runs `git`. Every other module goes through here.

local M = {}

--- @alias git.ErrorCode
--- | 'not_a_repository' The directory isn't inside a repository.
--- | 'no_remote' The repository has no such remote.
--- | 'not_published' The remote has none of the branch's commits.
--- | 'not_tracked' The file isn't in the current commit or the index.
--- | 'not_configured' The setting has no value.
--- | 'command_failed' Anything else `git` refused to do.

--- @class git.Error
--- @field code git.ErrorCode Stable. Branch on this.
--- @field message string For people. May change.

--- @class git.Opts
--- @field cwd? string Directory to run in. Default: the working directory.

--- @param code git.ErrorCode
--- @param message string
--- @return git.Error
function M.error(code, message)
  return { code = code, message = message }
end

--- Run `git` to completion.
--- @async
--- @param args string[]
--- @param opts? git.Opts
--- @param stdin? string
--- @return string? stdout
--- @return git.Error? err
function M.run(args, opts, stdin)
  -- Spawning throws when `cwd` is missing.
  local ran, outcome = vim.async.pawait(function(done)
    return vim.system({ 'git', unpack(args) }, {
      cwd = opts and opts.cwd,
      env = {
        GIT_LITERAL_PATHSPECS = '1', -- `[id].ts` is a file, not a pattern.
        GIT_OPTIONAL_LOCKS = '0', -- Don't get in the way of other commands.
        LC_ALL = 'C', -- Errors are matched by their text.
      },
      stdin = stdin,
      text = true,
    }, vim.schedule_wrap(done)) --[[@as vim.async.Closable]]
  end)

  if not ran then
    return nil, M.error('command_failed', tostring(outcome))
  end

  local result = outcome --[[@as vim.SystemCompleted]]
  if result.code ~= 0 then
    local stderr = vim.trim(result.stderr)

    -- Commands word this differently. `git diff` adds its entire usage.
    if stderr:lower():find('not a git repository', 1, true) then
      return nil, M.error('not_a_repository', 'not a git repository')
    end

    return nil, M.error('command_failed', stderr)
  end

  return result.stdout
end

return M
