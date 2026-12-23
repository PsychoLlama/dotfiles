--- @brief
--- Stands in for `fzf`. Results appear only when a test publishes them.

local M = {}

--- @class picker.tests.Backend: picker.Backend
--- @field opts? picker.Backend.Opts Set once started.
--- @field queries string[]
--- @field limits integer[]
--- @field closed boolean
--- @field publish fun(page: table) Make a page available to fetch.
--- @field start picker.Backend.Start

--- @return picker.tests.Backend
function M.new()
  local current --- @type picker.Page?

  --- @type picker.tests.Backend
  local backend
  backend = {
    queries = {},
    limits = {},
    closed = false,

    start = function(opts)
      backend.opts = opts
      return backend
    end,

    publish = function(page)
      local rows = {}
      for index, text in ipairs(page.rows or {}) do
        rows[index] = { index = index, text = text, matches = {} }
      end

      current = vim.tbl_extend('force', {
        query = '',
        matched = #rows,
        total = #rows,
        loading = false,
      }, page, { rows = rows })

      backend.opts.on_change()
    end,

    search = function(_, query)
      table.insert(backend.queries, query)
    end,

    fetch = function(_, limit)
      table.insert(backend.limits, limit)
      return current
    end,

    close = function()
      backend.closed = true
    end,
  }

  return backend
end

--- A picker whose items are its candidates, in upper case.
--- @param overrides? table
--- @return picker.Picker<string>
function M.picker(overrides)
  return vim.tbl_extend('force', {
    name = 'fake',
    source = { command = { 'unused' }, parse = string.upper },
    actions = {},
  }, overrides or {})
end

return M
