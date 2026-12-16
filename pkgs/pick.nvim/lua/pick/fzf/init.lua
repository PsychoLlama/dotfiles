--- @brief
--- Backend that leaves matching and ranking to `fzf`. It runs in a hidden
--- terminal, takes queries over a socket, and rings the terminal bell when
--- there are new results to fetch.
---
--- `fzf` reports a new query before it has the rows for it. To know what the
--- rows match, queries are sent one at a time, each waiting for a bell.

local feed = require('pick.fzf.feed')
local http = require('pick.fzf.http')
local terminal = require('pick.fzf.terminal')

local M = {}

--- Creates the input pipe and rings once it exists. `fzf` can't start until
--- something opens the other end. `exec` leaves no shell behind.
local SCRIPT = [[mkfifo "$0" && printf '\a' && exec fzf "$@" <"$0"]]

--- Convert character positions to byte ranges.
--- @param text string
--- @param positions integer[] Sorted, from zero.
--- @return pick.Range[]
local function to_ranges(text, positions)
  local characters = vim.str_utf_pos(text)
  local ranges = {}

  for _, position in ipairs(positions) do
    local first = characters[position + 1] - 1
    local last = (characters[position + 2] or #text + 1) - 1
    local previous = ranges[#ranges]

    if previous and previous.last == first then
      previous.last = last
    else
      table.insert(ranges, { first = first, last = last })
    end
  end

  return ranges
end

--- The fewest characters a match for a query can highlight.
--- @param query string
--- @return integer
local function min_positions(query)
  -- Either side of an "or" can match.
  if query:find('|', 1, true) then
    return 0
  end

  local longest = 0
  for term in query:gmatch('%S+') do
    -- Negations match without highlighting anything.
    if not vim.startswith(term, '!') then
      local text = term:gsub("[%^'$]", '')
      longest = math.max(longest, vim.fn.strcharlen(text))
    end
  end

  return longest
end

--- @param body string
--- @param query string
--- @param previous_query string
--- @return pick.Page
local function parse_page(body, query, previous_query)
  local state = vim.json.decode(body)
  local best = state.matches[1]

  -- While candidates stream in, a bell can be about the previous query. Its
  -- rows give themselves away by matching too little.
  if best and #(best.positions or {}) < min_positions(query) then
    query = previous_query
  end

  return {
    query = query,
    matched = state.matchCount,
    total = state.totalCount,

    -- Reading finishes before the last rows are ranked.
    loading = state.reading or state.progress < 100,

    rows = vim.tbl_map(function(match)
      return {
        index = match.index + 1,
        text = match.text,
        matches = match.positions and to_ranges(match.text, match.positions)
          or {},
      }
    end, state.matches),
  }
end

--- @param opts pick.Backend.Opts
--- @return pick.Backend
function M.start(opts)
  if vim.fn.executable('fzf') ~= 1 then
    error('pick: `fzf` is not executable', 0)
  end

  local directory = vim.fn.tempname()
  local pipe = vim.fs.joinpath(directory, 'input')
  local socket = vim.fs.joinpath(directory, 'fzf.sock')

  vim.fn.mkdir(directory, 'p')

  local ready = false
  local wanted_query = opts.query
  local answered_query = opts.query
  local previous_query = opts.query
  local pending_query --- @type string?

  --- @async
  local function post_query()
    http.request(socket, 'POST', '/', 'change-query:' .. pending_query)
  end

  local function send_query()
    if ready and not pending_query and wanted_query ~= answered_query then
      pending_query = wanted_query
      vim.async.run(post_query):detach():raise_on_error()
    end
  end

  local input --- @type pick.fzf.Feed?

  local function cleanup()
    if input then
      input.close()
    end

    vim.fn.delete(directory, 'rf')
  end

  local term = terminal.open({
    command = {
      '/bin/sh',
      '-c',
      SCRIPT,
      pipe,
      '--read0',
      '--listen=' .. socket,
      '--query=' .. opts.query,
      '--bind=start,load,result:bell',
    },

    -- Personal defaults could change how it behaves.
    env = { FZF_DEFAULT_OPTS = '', FZF_DEFAULT_OPTS_FILE = '' },

    on_bell = function()
      if not input then
        input = feed.start({
          command = opts.command,
          cwd = opts.cwd,
          pipe = pipe,
          on_error = opts.on_error,
        })
        return
      end

      ready = true

      if pending_query then
        previous_query, answered_query = answered_query, pending_query
        pending_query = nil
      end

      opts.on_change()
      send_query()
    end,

    on_exit = function(code)
      cleanup()
      opts.on_error(('`fzf` exited with code %d'):format(code))
      opts.on_exit()
    end,
  })

  return {
    search = function(_, query)
      wanted_query = query
      send_query()
    end,

    fetch = function(_, limit)
      if not ready then
        return nil
      end

      local query, previous = answered_query, previous_query
      local body = http.request(socket, 'GET', '/?limit=' .. limit)
      return body and parse_page(body, query, previous)
    end,

    close = function()
      term.close()
      cleanup()
    end,
  }
end

return M
