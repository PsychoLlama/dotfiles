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

--- @param body string
--- @param query string
--- @return pick.Page
local function parse_page(body, query)
  local state = vim.json.decode(body)

  return {
    query = query,
    matched = state.matchCount,
    total = state.totalCount,

    -- Reading finishes before the last rows are ranked.
    loading = state.reading or state.progress < 100,

    rows = vim.tbl_map(function(match)
      return { text = match.text, positions = match.positions or {} }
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
      answered_query = pending_query or answered_query
      pending_query = nil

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

      local query = answered_query
      local body = http.request(socket, 'GET', '/?limit=' .. limit)
      return body and parse_page(body, query)
    end,

    close = function()
      term.close()
      cleanup()
    end,
  }
end

return M
