--- @brief
--- Streams events to browsers on this machine. Just enough HTTP for
--- `EventSource`. Nothing here touches the editor, so it all runs off the main
--- loop.

local protocol = require('mdv.protocol')

--- Bytes of request to read before giving up on it.
local MAX_REQUEST = 16 * 1024

--- @class mdv.Stream
--- @field sent? string The last event written.
--- @field writing boolean

--- @class mdv.Server
--- @field port integer
--- @field token string Required from every client. Any site can send requests
---   to this machine.
--- @field package origin string
--- @field package listener uv.uv_tcp_t
--- @field package sockets table<uv.uv_tcp_t, mdv.Stream | false> Every
---   connection. `false` until it asks for the stream.
--- @field package latest? string
--- @field package closed boolean
local Server = {}
Server.__index = Server

local M = {}

--- Listen on a free port. Only reachable from this machine.
--- @param origin string The only site allowed to read responses.
--- @return mdv.Server? server
--- @return string? err
function M.start(origin)
  local listener = assert(vim.uv.new_tcp())
  local self = setmetatable({
    origin = origin,
    token = vim.text.hexencode(assert(vim.uv.random(32))),
    listener = listener,
    sockets = {},
    closed = false,
  }, Server)

  local ok, err = listener:bind('127.0.0.1', 0)
  if ok then
    ok, err = listener:listen(16, function(listen_err)
      if not listen_err then
        self:accept()
      end
    end)
  end
  if not ok then
    listener:close()
    return nil, err
  end

  self.port = assert(listener:getsockname()).port
  return self
end

--- @package
function Server:accept()
  local socket = assert(vim.uv.new_tcp())
  if not self.listener:accept(socket) then
    socket:close()
    return
  end

  self.sockets[socket] = false

  local request = '' --- @type string?
  socket:read_start(function(err, chunk)
    if err or not chunk then
      self:drop(socket)
    elseif request then
      request = request .. chunk
      if request:find('\r\n\r\n', 1, true) then
        self:respond(socket, request)
        request = nil
      elseif #request > MAX_REQUEST then
        self:drop(socket)
      end
    end
  end)
end

--- @package
--- @param socket uv.uv_tcp_t
function Server:drop(socket)
  self.sockets[socket] = nil
  if not socket:is_closing() then
    socket:close()
  end
end

--- Write one last thing and hang up.
--- @package
--- @param socket uv.uv_tcp_t
--- @param data string
function Server:finish(socket, data)
  socket:write(data, function()
    self:drop(socket)
  end)
end

--- @package
--- @param socket uv.uv_tcp_t
--- @param request string
function Server:respond(socket, request)
  local path, query = request:match('^GET ([^ ?]*)%??([^ ]*) HTTP/1%.%d\r\n')
  local token = ('&' .. (query or '')):match('&token=([^&]*)')

  local status = '200 OK'
  if path ~= protocol.EVENTS_PATH then
    status = '404 Not Found'
  elseif token ~= self.token then
    status = '403 Forbidden'
  end

  local head = table.concat({
    'HTTP/1.1 ' .. status,
    'Access-Control-Allow-Origin: ' .. self.origin,
    'Cache-Control: no-store',
    'Connection: close',
    'Content-Type: text/event-stream',
    '\r\n',
  }, '\r\n')

  if status ~= '200 OK' or self.closed then
    self:finish(socket, head)
    return
  end

  socket:write(head)
  self.sockets[socket] = { writing = false }
  self:sync(socket)
end

--- Send the latest event, unless the last one is still on its way. A slow
--- client skips what it missed.
--- @package
--- @param socket uv.uv_tcp_t
function Server:sync(socket)
  local stream = self.sockets[socket]
  if
    self.closed
    or not stream
    or stream.writing
    or stream.sent == self.latest
  then
    return
  end

  stream.writing = true
  stream.sent = self.latest
  socket:write(self.latest, function(err)
    stream.writing = false
    if err then
      self:drop(socket)
    else
      self:sync(socket)
    end
  end)
end

--- Send an event to every client, and to those that connect later. Replaces the
--- one before it.
--- @param event string
function Server:publish(event)
  self.latest = event
  for socket in pairs(self.sockets) do
    self:sync(socket)
  end
end

--- Stop listening, and hang up once every client has the event.
--- @param event string
function Server:close(event)
  if self.closed then
    return
  end

  self.closed = true
  self.listener:close()

  for socket, stream in pairs(self.sockets) do
    if stream then
      self:finish(socket, event)
    else
      self:drop(socket)
    end
  end
end

--- Whether every client has hung up.
--- @return boolean
function Server:is_idle()
  return next(self.sockets) == nil
end

return M
