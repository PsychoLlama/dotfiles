--- @brief
--- Settings for every picker. Precedence, lowest first: the defaults here,
--- `setup()`, then the picker.

local M = {}

--- What each key does, by mode. Names refer to the picker's actions, then the
--- commands built into the window. `false` unmaps a key.
--- @class picker.Keys
--- @field n? table<string, string|false> Normal mode.
--- @field i? table<string, string|false> Insert mode.

--- @class picker.Config
--- @field keys? picker.Keys

local shared_keys = {
  ['<cr>'] = 'open',
  ['<c-x>'] = 'split',
  ['<c-v>'] = 'vsplit',
  ['<c-t>'] = 'tab',

  ['<up>'] = 'up',
  ['<c-p>'] = 'up',
  ['<down>'] = 'down',
  ['<c-n>'] = 'down',
  ['<c-c>'] = 'close',

  ['<c-u>'] = 'preview_up',
  ['<c-d>'] = 'preview_down',
}

--- @type picker.Keys
local default_keys = {
  i = shared_keys,
  n = vim.tbl_extend('error', shared_keys, {
    ['k'] = 'up',
    ['j'] = 'down',
    ['<esc>'] = 'close',
  }),
}

local config = {} --- @type picker.Config

--- @param opts? picker.Config
function M.set(opts)
  opts = opts or {}
  vim.validate('keys', opts.keys, 'table', true)

  config = opts
end

--- Decide what each key does. Keys that name something missing are dropped, so
--- shared keys can refer to actions only some pickers have.
--- @param picker_keys? picker.Keys
--- @param names table<string, any> Everything a key can refer to.
--- @return { mode: 'n'|'i', lhs: string, name: string }[]
function M.resolve_keys(picker_keys, names)
  local resolved = {}

  for _, mode in ipairs({ 'n', 'i' }) do
    local by_key = {}

    for _, keys in ipairs({
      default_keys,
      config.keys or {},
      picker_keys or {},
    }) do
      for lhs, name in pairs(keys[mode] or {}) do
        -- The same key can be spelled many ways.
        by_key[vim.keycode(lhs)] = { mode = mode, lhs = lhs, name = name }
      end
    end

    for _, key in pairs(by_key) do
      if key.name and names[key.name] then
        table.insert(resolved, key)
      end
    end
  end

  return resolved
end

return M
