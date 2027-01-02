--- @brief
--- Markdown render. Public API. Submodules load on first use, so requiring this
--- module stays cheap.

local M = {}

--- Configure the plugin. Optional. Does no I/O, so it is safe to call at
--- startup.
--- @param opts? mdr.Opts
function M.setup(opts)
  require('mdr.config').set(opts)
end

--- Preview a buffer in the browser. Follows every edit, saved or not, until
--- `close` is called or the buffer is unloaded.
--- @param buf? integer Default: the current buffer.
--- @return boolean opened
--- @return string? err Why it failed.
function M.open(buf)
  return require('mdr.session').open(buf)
end

--- Stop previewing a buffer and close its browser tabs. Does nothing when there
--- is no preview.
--- @param buf? integer Default: the current buffer.
function M.close(buf)
  require('mdr.session').close(buf)
end

return M
