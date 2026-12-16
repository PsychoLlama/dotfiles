--- @brief
--- Connects each kind of source to the backend that can search it.

local M = {}

--- @class pick.source.Input
--- @field command? string[]
--- @field candidates? string[]
--- @field live? fun(query: string): string[]?

--- @class pick.source.Connection<T>
--- @field start pick.Backend.Start
--- @field input pick.source.Input
--- @field item fun(row: pick.Row): T

--- @generic T
--- @param source pick.Source<T>
--- @param ctx pick.Context
--- @return pick.source.Connection<T>
function M.connect(source, ctx)
  local function parse(row)
    return source.parse(row.text, ctx)
  end

  if source.live then
    return {
      start = require('pick.live').start,
      item = parse,
      input = {
        live = function(query)
          return source.live(query, ctx)
        end,
      },
    }
  end

  if source.items then
    local items = source.items(ctx)

    return {
      start = require('pick.fzf').start,
      input = { candidates = vim.tbl_map(source.text, items) },
      item = function(row)
        return items[row.index]
      end,
    }
  end

  return {
    start = require('pick.fzf').start,
    item = parse,
    input = { command = source.command },
  }
end

return M
