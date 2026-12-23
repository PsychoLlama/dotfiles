--- @brief
--- A running picker, with or without a window. Owns the query, the results,
--- and the cursor.

local coalesce = require('picker.coalesce')
local source = require('picker.source')

--- Rows to fetch at a time. More are fetched as the cursor nears the end.
local PAGE_SIZE = 256

--- @alias picker.Session.Event
--- | 'change' The rows or cursor changed.
--- | 'error' Something went wrong. Passes a message.
--- | 'close' The session ended. Handlers may be async.

--- @class picker.Session<T>
--- @field picker picker.Picker<T>
--- @field context picker.Context
--- @field query string What to look for. The page may lag behind.
--- @field page picker.Page The latest results.
--- @field cursor integer Rank of the selected row. 1 is the best match.
--- @field package backend picker.Backend
--- @field package to_item fun(row: picker.Row): T
--- @field package limit integer
--- @field package handlers table<string, function[]>
--- @field closed boolean
--- @field package closing? vim.async.Task
--- @field package refresh fun()
--- @field package on_leave integer
local Session = {}
Session.__index = Session

local M = {}

--- @generic T
--- @param picker picker.Picker<T>
--- @param opts? picker.Opts
--- @param start_backend? picker.Backend.Start
--- @return picker.Session<T>
function M.start(picker, opts, start_backend)
  opts = opts or {}

  local query = opts.query or ''
  local cwd = vim.fs.normalize(vim.fs.abspath(opts.cwd or vim.fn.getcwd()))
  local self = setmetatable({
    picker = picker,
    context = { cwd = cwd, buffer = vim.api.nvim_get_current_buf() },
    query = query,
    page = {
      query = query,
      rows = {},
      matched = 0,
      total = 0,
      loading = true,
    },
    cursor = 1,
    closed = false,
    limit = PAGE_SIZE,
    handlers = {},
  }, Session)

  self.refresh = coalesce(function()
    local page = not self.closed and self.backend:fetch(self.limit)

    if page and not self.closed then
      self.page = page
      self.cursor = math.max(1, math.min(self.cursor, #page.rows))
      self:emit('change')
    end
  end)

  local connection = source.connect(picker.source, self.context)
  self.to_item = connection.item

  self.backend = (start_backend or connection.start)({
    command = connection.input.command,
    candidates = connection.input.candidates,
    live = connection.input.live,
    ranking = connection.input.ranking,
    cwd = self.context.cwd,
    query = query,
    on_change = self.refresh,
    on_error = function(message)
      self:emit('error', message)
    end,
    on_exit = function()
      self:close()
    end,
  })

  -- Processes can outlive the editor.
  self.on_leave = vim.api.nvim_create_autocmd('VimLeavePre', {
    callback = function()
      self:close()
    end,
  })

  return self
end

--- Listen for an event.
--- @param event picker.Session.Event
--- @param handler function
--- @return fun() unsubscribe
function Session:on(event, handler)
  -- Replace the list instead of changing it. It may be mid-iteration.
  self.handlers[event] = vim.list_extend({}, self.handlers[event] or {})
  table.insert(self.handlers[event], handler)

  return function()
    self.handlers[event] = vim.tbl_filter(function(other)
      return other ~= handler
    end, self.handlers[event])
  end
end

--- @package
--- @param event picker.Session.Event
--- @param ... any
function Session:emit(event, ...)
  for _, handler in ipairs(self.handlers[event] or {}) do
    handler(...)
  end
end

--- Change the query and go back to the best match.
--- @param query string
function Session:search(query)
  if self.closed or query == self.query then
    return
  end

  self.query = query
  self.cursor = 1
  self.limit = PAGE_SIZE
  self.backend:search(query)
end

--- Move the cursor. Stops at either end.
--- @param distance integer Positive moves towards worse matches.
function Session:move(distance)
  if self.closed then
    return
  end

  local last = math.max(1, #self.page.rows)
  self.cursor = math.max(1, math.min(self.cursor + distance, last))
  self:emit('change')

  local fetched_all = #self.page.rows >= self.page.matched
  if not fetched_all and self.cursor > self.limit - PAGE_SIZE / 2 then
    self.limit = self.limit + PAGE_SIZE
    self.refresh()
  end
end

--- The item at a rank, if there is one.
--- @param rank? integer Defaults to the cursor.
--- @return T?
function Session:item(rank)
  local row = self.page.rows[rank or self.cursor]
  return row and self.to_item(row)
end

--- Load the preview of the selected item, if there is one.
--- @async
--- @return picker.Preview?
function Session:preview()
  local item = self:item()
  local preview = self.picker.preview

  return item and preview and preview(item, self.context)
end

--- Wait for a condition, checked whenever the results change.
--- @package
--- @async
--- @param condition fun(): boolean
--- @return boolean met False if the session closed first.
function Session:wait_until(condition)
  if not self.closed and not condition() then
    vim.async.await(function(done)
      local unsubscribes = {}

      local function unsubscribe()
        for _, fn in ipairs(unsubscribes) do
          fn()
        end
      end

      local function check()
        if self.closed or condition() then
          unsubscribe()
          done()
        end
      end

      table.insert(unsubscribes, self:on('change', check))
      table.insert(unsubscribes, self:on('close', check))

      return {
        close = function(_, on_close)
          unsubscribe()
          if on_close then
            on_close()
          end
        end,
      }
    end)
  end

  return not self.closed
end

--- Wait until everything has loaded and the results match the query.
--- @async
--- @return boolean settled False if the session closed first.
function Session:settle()
  return self:wait_until(function()
    return not self.page.loading and self.page.query == self.query
  end)
end

--- Close the session and run one of the picker's actions on the selected item.
--- Does nothing if there isn't one.
--- @param name string
--- @return vim.async.Task
function Session:run(name)
  local action = self.picker.actions[name]
  if not action then
    error(('picker: `%s` has no action `%s`'):format(self.picker.name, name))
  end

  --- @async
  local function run()
    local query = self.query

    -- Typing can outrun the results. Don't act on the previous query.
    local open = self:wait_until(function()
      local page = self.page
      local answered = page.query == query
        and (page.rows[self.cursor] ~= nil or not page.loading)

      return answered or self.query ~= query
    end)

    -- More typing means the action was for something else.
    local item = open and self.query == query and self:item()
    if item then
      vim.async.await(self:close())
      action(item, self.context)
    end
  end

  return vim.async.run(run):raise_on_error()
end

--- End the session and stop everything it started. Safe to call twice.
--- @return vim.async.Task task Completes once every handler has.
function Session:close()
  --- @async
  local function finish()
    self:emit('close')
  end

  if not self.closed then
    self.closed = true
    self.backend:close()
    vim.api.nvim_del_autocmd(self.on_leave)
    self.closing = vim.async.run(finish):detach():raise_on_error()
  end

  return self.closing
end

return M
