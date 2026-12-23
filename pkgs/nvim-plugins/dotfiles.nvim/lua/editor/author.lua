--- @brief
--- `:Author`. Shows who wrote a line, or how much of a range each person wrote.

local M = {}

--- @class editor.author.Share
--- @field name string
--- @field percentage integer

--- Rank authors by how many lines they own, highest first.
--- @param lines git.blame.Line[]
--- @param me string Name to credit for uncommitted lines.
--- @return editor.author.Share[]
function M.rank(lines, me)
  local counts = {} --- @type table<string, integer>
  for _, line in ipairs(lines) do
    local name = line.commit and line.commit.author.name or me
    counts[name] = (counts[name] or 0) + 1
  end

  local names = vim.tbl_keys(counts)
  table.sort(names, function(a, b)
    if counts[a] == counts[b] then
      return a < b
    end

    return counts[a] > counts[b]
  end)

  local shares = {}
  for _, name in ipairs(names) do
    table.insert(shares, {
      name = name,
      percentage = math.floor(counts[name] / #lines * 100 + 0.5),
    })
  end

  return shares
end

--- @param line git.blame.Line
local function print_line(line)
  local commit = line.commit
  if not commit then
    vim.api.nvim_echo({ { 'Not committed yet.' } }, false, {})
    return
  end

  local date = os.date('%m/%d/%Y', commit.author.time) --[[@as string]]

  vim.api.nvim_echo({
    { commit.hash:sub(1, 7), 'String' },
    { ': ' .. commit.author.name .. ' (' },
    { date, 'Type' },
    { ')\n' .. commit.summary },
  }, false, {})
end

--- @async
--- @param lines git.blame.Line[]
--- @param cwd string
local function print_ownership(lines, cwd)
  local me = require('git.config').get('user.name', { cwd = cwd })
    or '<current user>'

  local chunks = {}
  for i, share in ipairs(M.rank(lines, me)) do
    table.insert(chunks, { (i > 1 and '\n' or '') .. share.name })
    table.insert(chunks, { (' (%d%%)'):format(share.percentage), 'Comment' })
  end

  vim.api.nvim_echo(chunks, false, {})
end

--- The buffer's text, as it would be written.
--- @return string
local function buffer_contents()
  local eol = vim.bo.fileformat == 'dos' and '\r\n' or '\n'
  return table.concat(vim.api.nvim_buf_get_lines(0, 0, -1, true), eol) .. eol
end

--- Show who wrote a range of lines in the current buffer.
--- @param first integer
--- @param last integer
function M.command(first, last)
  local path = vim.uv.fs_realpath(vim.api.nvim_buf_get_name(0))
  if not path or vim.fn.filereadable(path) == 0 then
    vim.notify('Not a file on disk.', vim.log.levels.WARN)
    return
  end

  local cwd = vim.fs.dirname(path)
  local contents = vim.bo.modified and buffer_contents() or nil

  --- @async
  local function run()
    local lines, err = require('git.blame').lines(path, {
      cwd = cwd,
      range = { first, last },
      contents = contents,
    })

    if not lines then
      vim.notify(assert(err).message, vim.log.levels.WARN)
    elseif first == last then
      print_line(lines[1])
    else
      print_ownership(lines, cwd)
    end
  end

  vim.async.run(run):raise_on_error()
end

return M
