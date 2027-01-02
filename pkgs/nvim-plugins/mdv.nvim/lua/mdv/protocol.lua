--- @brief
--- The contract with the preview page. It connects back to the address in its
--- URL and reads server-sent events, each with a JSON body.

local M = {}

--- Where the page reads events from.
M.EVENTS_PATH = '/v1/events'

--- @param type string
--- @param body table
--- @return string
local function encode(type, body)
  return ('event: %s\ndata: %s\n\n'):format(type, vim.json.encode(body))
end

--- The document's contents. Replaces whatever the page has.
--- @param name string What to call it.
--- @param text string
--- @return string event
function M.document(name, text)
  return encode('document', { name = name, text = text })
end

--- The preview is over. The page closes itself.
--- @return string event
function M.close()
  return encode('close', vim.empty_dict())
end

--- The page to open. Its address goes in the fragment, which browsers never
--- send to the host.
--- @param origin string
--- @param server { port: integer, token: string }
--- @return string
function M.page_url(origin, server)
  local address = { port = server.port, token = server.token }
  return ('%s/preview/reader#%s'):format(
    origin,
    vim.uri.encode_query(address)
  )
end

return M
