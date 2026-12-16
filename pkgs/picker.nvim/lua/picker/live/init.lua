--- @brief
--- Backend for tools that do their own searching. Every query runs the command
--- again, replacing the one before.

local ansi = require('picker.live.ansi')

local M = {}

--- Nobody reads further. Stopping here keeps broad queries cheap.
local MAX_ROWS = 10000

--- @class picker.live.Search
--- @field query string
--- @field lines string[]
--- @field rows picker.Row[] Parsed lines. Filled in as they are fetched.
--- @field partial string[] Pieces of an unfinished line.
--- @field loading boolean
--- @field error? string
--- @field process? picker.Process

--- Add a chunk of output. Copies each byte once, however long the lines are.
--- @param search picker.live.Search
--- @param chunk string
local function append(search, chunk)
  local position = 1

  while #search.lines < MAX_ROWS do
    local line_end = chunk:find('\n', position, true)
    table.insert(search.partial, chunk:sub(position, (line_end or 0) - 1))

    if not line_end then
      break
    end

    table.insert(search.lines, table.concat(search.partial))
    search.partial = {}
    position = line_end + 1
  end
end

--- @param opts picker.Backend.Opts
--- @param spawn? picker.process.Spawn
--- @return picker.Backend
function M.start(opts, spawn)
  spawn = spawn or require('picker.process').spawn

  local closed = false
  local current --- @type picker.live.Search

  -- Keeps the previous results up until there is something to replace them.
  local shown --- @type picker.live.Search?

  --- @param search picker.live.Search
  local function publish(search)
    shown = search
    opts.on_change()
  end

  local function stop()
    if current and current.process then
      current.process.close()
    end
  end

  --- @param query string
  local function run(query)
    stop()

    --- @type picker.live.Search
    local search = {
      query = query,
      lines = {},
      rows = {},
      partial = {},
      loading = true,
    }

    current = search
    local command = opts.live(query)

    if not command then
      search.loading = false
      vim.schedule(function()
        if current == search and not closed then
          publish(search)
        end
      end)

      return
    end

    search.process = spawn({
      command = command,
      cwd = opts.cwd,

      on_output = function(chunk)
        append(search, chunk)

        if #search.lines >= MAX_ROWS then
          search.loading = false
          search.process.close()
        end

        if #search.lines > 0 then
          publish(search)
        end
      end,

      on_exit = function(_, message)
        local last_line = table.concat(search.partial)
        if last_line ~= '' then
          table.insert(search.lines, last_line)
        end

        -- Expected while typing, such as half a regular expression. The last
        -- line tends to say it best.
        if #search.lines == 0 and message ~= '' then
          search.error = message:match('[^\n]+$')
        end

        search.loading = false
        publish(search)
      end,
    })
  end

  run(opts.query)

  return {
    search = function(_, query)
      run(query)
    end,

    fetch = function(_, limit)
      if not shown then
        return nil
      end

      local rows = shown.rows
      for index = #rows + 1, math.min(limit, #shown.lines) do
        local text, matches = ansi.parse(shown.lines[index])
        rows[index] = { index = index, text = text, matches = matches }
      end

      return {
        query = shown.query,
        rows = rows,
        matched = #shown.lines,
        total = #shown.lines,
        loading = shown.loading,
        error = shown.error,
      }
    end,

    close = function()
      closed = true
      stop()
    end,
  }
end

return M
