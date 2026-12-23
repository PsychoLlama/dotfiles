--- @brief
--- Connects each kind of source to the backend that can search it.

local M = {}

--- @class picker.source.Input
--- @field command? string[]
--- @field candidates? vim.async.Task<string[]>
--- @field live? fun(query: string): string[]?
--- @field ranking? picker.Ranking

--- @class picker.source.Connection<T>
--- @field start picker.Backend.Start
--- @field input picker.source.Input
--- @field item fun(row: picker.Row): T

--- @generic T
--- @param source picker.Source<T>
--- @param ctx picker.Context
--- @return picker.source.Connection<T>
function M.connect(source, ctx)
  local function parse(row)
    return source.parse(row.text, ctx)
  end

  if source.live then
    return {
      start = require('picker.live').start,
      item = parse,
      input = {
        live = function(query)
          return source.live(query, ctx)
        end,
      },
    }
  end

  if source.items then
    local items = {}

    --- @async
    local function load()
      items = source.items(ctx)
      return vim.tbl_map(source.text, items)
    end

    return {
      start = require('picker.fzf').start,
      input = {
        candidates = vim.async.run(load),
        ranking = source.ranking,
      },
      item = function(row)
        return items[row.index]
      end,
    }
  end

  local command = source.command
  if type(command) == 'function' then
    command = command(ctx)
  end

  return {
    start = require('picker.fzf').start,
    item = parse,
    input = { command = command, ranking = source.ranking },
  }
end

return M
