--- Reads delimiters from the user.

local pairs_ = require('surround.pairs')

local M = {}

--- Produces the delimiters. Kept between repeats, so nothing is asked twice.
--- @alias surround.Builder fun(attributes: string): string, string

--- @return string? key `nil` when cancelled.
function M.key()
  local ok, key = pcall(vim.fn.getcharstr)

  return ok and key ~= '\27' and key or nil
end

--- @param prompt string
--- @return string? input `nil` when cancelled or empty.
local function ask(prompt)
  local ok, input = pcall(vim.fn.input, prompt)

  return ok and input ~= '' and input or nil
end

--- Typing `>` finishes the tag.
--- @return string?
local function ask_tag()
  local buf = vim.api.nvim_get_current_buf()
  vim.keymap.set('c', '>', '><cr>', { buffer = buf, nowait = true })
  local input = ask('<')
  vim.keymap.del('c', '>', { buffer = buf })

  return input
end

--- @param key string
--- @return surround.Builder? builder `nil` when cancelled or unknown.
function M.builder(key)
  if key == 't' or key == '<' then
    local input = ask_tag()
    return input
      and function(attributes)
        return require('surround.tag').build(input, attributes)
      end
  end

  if key == 'f' or key == 'F' then
    local name = ask('function: ')
    local padding = key == 'F' and ' ' or ''
    return name
      and function()
        return name .. '(' .. padding, padding .. ')'
      end
  end

  local left, right = pairs_.get(key)
  return left and right and function()
    return left, right
  end or nil
end

return M
