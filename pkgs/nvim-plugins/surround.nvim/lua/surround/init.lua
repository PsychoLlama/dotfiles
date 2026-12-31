--- @brief
--- Public API. Everything the keymaps do is reachable from here. Submodules
--- load on first use, so requiring this module stays cheap.

local M = {}

--- @class surround.PlainRange Zero-based and end-exclusive, like `vim.Range`.
--- @field buf? integer Defaults to the current buffer.
--- @field start_row integer
--- @field start_col integer
--- @field end_row integer
--- @field end_col integer

--- @alias surround.Range vim.Range | surround.PlainRange

--- @class surround.Opts
--- @field own_lines? boolean Put each delimiter on a line of its own.
--- @field indent? boolean Indent the text between them. Only applies with
---   `own_lines`. Default: `true`.

--- Text on either side, or the key that stands for it, e.g. `)`.
--- @alias surround.Pair string | [string, string]

--- Surround a range.
--- @param range surround.Range
--- @param pair surround.Pair
--- @param opts? surround.Opts
function M.add(range, pair, opts)
  local left, right = require('surround.pairs').resolve(pair)
  require('surround.edit').add(range, left, right, opts)
end

--- Remove the delimiters at the edges of a range.
--- @param range surround.Range Includes the delimiters, as `find` returns it.
--- @param target string The key naming the delimiters, e.g. `)`.
function M.delete(range, target)
  require('surround.edit').replace(range, target, '', '')
end

--- Swap the delimiters at the edges of a range.
--- @param range surround.Range Includes the delimiters, as `find` returns it.
--- @param target string The key naming the current delimiters.
--- @param pair surround.Pair The new ones.
--- @param opts? surround.Opts
function M.replace(range, target, pair, opts)
  local left, right = require('surround.pairs').resolve(pair)
  require('surround.edit').replace(range, target, left, right, opts)
end

--- Find the delimiters around the cursor. Leaves the cursor, the selection
--- marks, and `.` as they were.
--- @param target string The key naming the delimiters, e.g. `)`.
--- @param opts? { count?: integer } `count` picks an outer pair.
--- @return vim.Range? range Includes the delimiters. `nil` if there are none.
function M.find(target, opts)
  return require('surround.target').find(target, opts and opts.count or 1)
end

return M
