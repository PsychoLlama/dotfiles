--- @brief
--- Backend that leaves matching and ranking to `fzf`. It runs in a hidden
--- terminal, takes queries over a socket, and rings the terminal bell when
--- there are new results to fetch.
---
--- `fzf` doesn't say which query its rows match. To keep track, queries are
--- sent one at a time, each waiting for a bell. That isn't airtight while
--- candidates stream in: a bell can be late, or never come because `fzf` lost
--- the search. Rows that can't match the query give both away.

local feed = require('picker.fzf.feed')
local http = require('picker.fzf.http')
local pages = require('picker.fzf.page')
local terminal = require('picker.fzf.terminal')

local M = {}

--- Creates the input pipe and rings once it exists. `fzf` can't start until
--- something opens the other end. `exec` leaves no shell behind.
local SCRIPT = [[mkfifo "$0" && printf '\a' && exec fzf "$@" <"$0"]]

--- @param opts picker.Backend.Opts
--- @return picker.Backend
function M.start(opts)
  if vim.fn.executable('fzf') ~= 1 then
    error('picker: `fzf` is not executable', 0)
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
  local retried_query --- @type string?

  --- What `fzf` was last given. Retries change it without changing the query.
  local sent_text = opts.query

  --- @param query string
  --- @param text string
  local function post_query(query, text)
    --- @async
    local function post()
      http.request(socket, 'POST', '/', 'change-query:' .. text)
    end

    pending_query = query
    sent_text = text
    vim.async.run(post):detach():raise_on_error()
  end

  local function send_query()
    if not ready or pending_query or wanted_query == answered_query then
      return
    end

    retried_query = nil

    -- It wouldn't search again, so there would be no bell.
    if wanted_query == sent_text then
      answered_query = wanted_query
      opts.on_change()
    else
      post_query(wanted_query, wanted_query)
    end
  end

  local input --- @type picker.fzf.Feed?

  local function cleanup()
    if input then
      input.close()
    elseif opts.candidates then
      opts.candidates:close()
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
      '--scheme=' .. (opts.ranking or 'default'),
      '--bind=start,load,result:bell',
    },

    -- Personal defaults could change how it behaves.
    env = { FZF_DEFAULT_OPTS = '', FZF_DEFAULT_OPTS_FILE = '' },

    on_bell = function()
      if not input then
        input = feed.start({
          command = opts.command,
          candidates = opts.candidates,
          cwd = opts.cwd,
          pipe = pipe,
          on_error = opts.on_error,
        })
        return
      end

      ready = true

      if pending_query then
        if pending_query ~= answered_query then
          previous_query, answered_query = answered_query, pending_query
        end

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
      local is_final_answer = retried_query == query and not pending_query

      local body = http.request(socket, 'GET', '/?limit=' .. limit)
      if not body then
        return nil
      end

      local page, is_current = pages.parse(body, query)
      if is_current or is_final_answer then
        return page
      end

      -- It only searches when the text changes. A space makes no difference.
      local can_retry = not pending_query and retried_query ~= query
      if can_retry and not page.loading and wanted_query == query then
        retried_query = query
        post_query(query, query .. ' ')
      end

      page.query = previous
      return page
    end,

    close = function()
      term.close()
      cleanup()
    end,
  }
end

return M
