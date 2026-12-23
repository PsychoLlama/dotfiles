--- @brief
--- Reads `fzf`'s description of its results.

local M = {}

--- Convert character positions to byte ranges.
--- @param text string
--- @param positions integer[] Sorted, from zero.
--- @return picker.Range[]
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

--- Guess whether a row was matched against a query, from how many characters
--- matched. Terms can overlap, so there is some leeway.
--- @param query string
--- @param count integer
--- @return boolean
function M.could_match(query, count)
  local longest, sum = 0, 0

  for term in query:gmatch('%S+') do
    -- Negations don't highlight anything.
    if not vim.startswith(term, '!') then
      local size = vim.fn.strcharlen((term:gsub("[%^'$]", '')))
      longest = math.max(longest, size)
      sum = sum + size
    end
  end

  -- Either side of an "or" can match.
  local least = query:find('|', 1, true) and 0 or longest

  return least <= count and count <= sum
end

--- @param body string
--- @param query string What the rows should match.
--- @return picker.Page page
--- @return boolean is_current False if the rows are about another query.
function M.parse(body, query)
  local state = vim.json.decode(body)
  local best = state.matches[1]

  local page = {
    query = query,
    matched = state.matchCount,
    total = state.totalCount,

    -- Reading finishes before the last rows are ranked.
    loading = state.reading or state.progress < 100,

    rows = vim.tbl_map(function(match)
      return {
        index = match.index + 1,
        text = match.text,
        matches = to_ranges(match.text, match.positions or {}),
      }
    end, state.matches),
  }

  return page, not best or M.could_match(query, #(best.positions or {}))
end

return M
