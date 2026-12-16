local config = require('picker.config')

describe('picker.config', function()
  local names = { open = true, close = true, custom = true }

  --- @return string? name
  local function lookup(mode, lhs, picker_keys)
    for _, key in ipairs(config.resolve_keys(picker_keys, names)) do
      if key.mode == mode and key.lhs:lower() == lhs then
        return key.name
      end
    end
  end

  after_each(function()
    config.set()
  end)

  it('provides defaults', function()
    assert.equal('open', lookup('i', '<cr>'))
    assert.equal('close', lookup('n', '<esc>'))
    assert.is_nil(lookup('i', '<esc>'))
  end)

  it('prefers setup over defaults, and the picker over both', function()
    config.set({ keys = { i = { ['<cr>'] = 'custom' } } })
    assert.equal('custom', lookup('i', '<cr>'))
    assert.equal('open', lookup('n', '<cr>'))

    assert.equal('close', lookup('i', '<cr>', { i = { ['<CR>'] = 'close' } }))
  end)

  it('unmaps keys', function()
    assert.is_nil(lookup('n', '<esc>', { n = { ['<esc>'] = false } }))
  end)

  it('drops keys for names that do not exist', function()
    assert.is_nil(lookup('i', '<c-v>'))
  end)
end)
