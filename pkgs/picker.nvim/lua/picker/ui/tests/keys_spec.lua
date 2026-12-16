local fake = require('picker.tests.support.backend')
local keys = require('picker.ui.keys')

describe('picker.ui.keys', function()
  it('hints at actions once each, the one on enter first', function()
    local function noop() end

    local picker = fake.picker({
      actions = { open = noop, archive = noop, unreachable = noop },
      keys = {
        i = { ['<c-a>'] = 'archive', ['<c-o>'] = 'open' },
        n = { ['a'] = 'archive' },
      },
    })

    assert.same({
      { lhs = '<CR>', name = 'open' },
      { lhs = '<C-A>', name = 'archive' },
    }, keys.hints(picker, 'i'))

    assert.same({
      { lhs = '<CR>', name = 'open' },
      { lhs = 'a', name = 'archive' },
    }, keys.hints(picker, 'n'))
  end)
end)
