--- HTML and XML tags.

local M = {}

--- Measure the opening tag that starts `text`.
--- @param text string
--- @return integer? length
local function opening_length(text)
  local quote --- @type string?

  for i = 1, #text do
    local char = text:sub(i, i)
    if quote then
      quote = char ~= quote and quote or nil
    elseif char == '"' or char == "'" then
      quote = char
    elseif char == '>' then
      return i
    end
  end
end

--- Split an element's text into its tags.
--- @param text string
--- @return string? opening
--- @return string? closing
function M.parse(text)
  local length = opening_length(text)
  local closing = text:match('.*(</[^>]*>)$')
  if not length or not closing or length + #closing > #text then
    return nil
  end

  return text:sub(1, length), closing
end

--- @param text string An element.
--- @return string attributes With their leading whitespace.
function M.attributes(text)
  local opening = M.parse(text) or ''

  return opening:match('^<[^%s>]+(.*)>$') or ''
end

--- Build tags from what was typed at the prompt.
--- @param input string A name and any attributes. A trailing `>` discards the
---   attributes being replaced.
--- @param attributes string The attributes being replaced.
--- @return string opening
--- @return string closing
function M.build(input, attributes)
  local tag, terminated = input:gsub('>$', '')
  local name = tag:match('^%S*')
  local kept = terminated == 0 and attributes or ''

  return ('<%s%s>'):format(tag, kept), ('</%s>'):format(name)
end

return M
