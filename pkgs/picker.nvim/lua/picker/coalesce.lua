--- @brief
--- Keeps bursts of work from piling up.

--- Wrap an async function so it never overlaps itself. Calls made during a run
--- collapse into one more run afterwards.
--- @param fn async fun()
--- @return fun() trigger
return function(fn)
  local running, pending = false, false

  --- @async
  local function drain()
    while pending do
      pending = false
      fn()
    end
  end

  return function()
    pending = true

    if running then
      return
    end

    running = true
    vim.async.run(drain):detach():raise_on_error():on_complete(function()
      running = false
    end)
  end
end
