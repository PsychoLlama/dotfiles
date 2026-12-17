--- @brief
--- Public API for finding out who wrote what. Everything here is async: call it
--- from a `vim.async` task.

local cli = require('git.cli')

local M = {}

--- @class git.Signature
--- @field name string
--- @field email string
--- @field time integer Unix timestamp.

--- @class git.blame.Commit
--- @field hash string
--- @field author git.Signature
--- @field summary string First line of the message.

--- @class git.blame.Line
--- @field line integer
--- @field commit? git.blame.Commit `nil` when the line isn't committed. Lines
---   from the same commit share a table.

--- @class git.blame.LinesOpts: git.Opts
--- @field range? [integer, integer] First and last line. Default: every line.
--- @field contents? string Blame this text as if it were the file's. Default:
---   what's on disk.

--- Parse `git blame --porcelain`. Each line has a header, then its text after a
--- tab. The first line of each commit has the commit's fields in between.
--- @param stdout string
--- @return git.blame.Line[]
local function parse(stdout)
  local lines = {}
  local commits = {} --- @type table<string, git.blame.Commit>
  local commit --- @type git.blame.Commit
  local in_header = true

  for row in vim.gsplit(stdout, '\n', { plain = true, trimempty = true }) do
    if in_header then
      local hash, line = row:match('^(%x+) %d+ (%d+)')
      commit = commits[hash]
        or { hash = hash, author = { name = '', email = '', time = 0 } }
      commits[hash] = commit
      in_header = false

      table.insert(lines, {
        line = tonumber(line),
        commit = not hash:find('^0+$') and commit or nil,
      })
    elseif vim.startswith(row, '\t') then
      in_header = true
    else
      local key, value = row:match('^(%S+) (.*)$')
      if key == 'author' then
        commit.author.name = value
      elseif key == 'author-mail' then
        commit.author.email = value:match('^<(.*)>$')
      elseif key == 'author-time' then
        commit.author.time = assert(tonumber(value))
      elseif key == 'summary' then
        commit.summary = value
      end
    end
  end

  return lines
end

--- Find the commit that last changed each line of a file. Only reads as much
--- history as `range` needs.
--- @async
--- @param path string
--- @param opts? git.blame.LinesOpts
--- @return git.blame.Line[]? lines
--- @return git.Error? err
function M.lines(path, opts)
  opts = opts or {}

  local args = { 'blame', '--porcelain' }
  if opts.range then
    vim.list_extend(args, { '-L', ('%d,%d'):format(unpack(opts.range)) })
  end
  if opts.contents then
    vim.list_extend(args, { '--contents', '-' })
  end
  vim.list_extend(args, { '--', path })

  local stdout, err = cli.run(args, opts, opts.contents)
  if not stdout then
    if assert(err).message:find('no such path', 1, true) then
      return nil,
        cli.error('not_tracked', ('`%s` is not tracked'):format(path))
    end

    return nil, err
  end

  return parse(stdout)
end

return M
