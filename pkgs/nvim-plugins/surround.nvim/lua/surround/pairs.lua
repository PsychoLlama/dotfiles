--- What each key stands for.

local M = {}

local aliases = { b = ')', B = '}', r = ']', a = '>' }

--- @type table<string, [string, string]>
local brackets = {
  ['('] = { '( ', ' )' },
  [')'] = { '(', ')' },
  ['['] = { '[ ', ' ]' },
  [']'] = { '[', ']' },
  ['{'] = { '{ ', ' }' },
  ['}'] = { '{', '}' },
  ['>'] = { '<', '>' },
}

--- @param key string
--- @return string key With any alias expanded.
function M.canonical(key)
  return aliases[key] or key
end

--- Look up the text a key stands for. Punctuation stands for itself.
--- @param key string
--- @return string? left `nil` when the key means nothing by itself.
--- @return string? right
function M.get(key)
  key = M.canonical(key)

  local pair = brackets[key]
  if pair then
    return pair[1], pair[2]
  end

  -- `<` asks for a tag. `\128` starts a special key, like an arrow.
  if key == '' or key == '<' or key:find('^[%w%c\128]') then
    return nil
  end

  return key, key
end

--- @param pair surround.Pair
--- @return string left
--- @return string right
function M.resolve(pair)
  if type(pair) == 'table' then
    return pair[1], pair[2]
  end

  local left, right = M.get(pair)
  if not left or not right then
    error(('surround.nvim: no delimiters for %q'):format(pair), 0)
  end

  return left, right
end

return M
