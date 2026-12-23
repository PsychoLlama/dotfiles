--- @brief
--- Public API. Everything `:Z` can do is reachable from here. Submodules load
--- on first use, so requiring this module stays cheap.

local M = {}

--- Configure the plugin. Optional: without it, `zoxide` is found on `$PATH`.
--- Does no I/O, so it is safe to call at startup.
--- @param opts? zoxide.Opts
function M.setup(opts)
  require('zoxide.config').set(opts)
end

--- Find directories matching every pattern, best match first.
--- @param patterns string[] Search terms, e.g. `{ 'dot', 'nvim' }`. Passing
---   none is an error.
--- @return zoxide.Match[]? matches Empty when nothing matched.
--- @return string? err Why the lookup failed, when `matches` is `nil`.
function M.query(patterns)
  return require('zoxide.query').run(patterns)
end

--- Suggest directories for a `:Z` command line. Has the signature of a
--- `:command-completion-customlist` function, so another command can reuse it.
--- @param arglead string The argument being completed.
--- @param cmdline string The whole command line.
--- @param cursorpos integer Byte offset of the cursor in `cmdline`.
--- @return zoxide.Completion[] items Best match first.
function M.complete(arglead, cmdline, cursorpos)
  return require('zoxide.complete').run(arglead, cmdline, cursorpos)
end

--- Open the directory best matching `patterns` and make it the window's
--- working directory. A lone pattern naming a real directory is taken
--- literally. Backs `:Z`.
--- @param patterns string[] Search terms. Passing none is an error.
function M.jump(patterns)
  require('zoxide.jump').run(patterns)
end

return M
