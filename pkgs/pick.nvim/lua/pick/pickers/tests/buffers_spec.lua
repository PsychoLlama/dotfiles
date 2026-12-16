local buffers = require('pick.pickers.buffers')

describe('pick.pickers.buffers', function()
  it('lists every buffer but the current one', function()
    local named = vim.api.nvim_create_buf(true, false)
    local unnamed = vim.api.nvim_create_buf(true, false)
    local unlisted = vim.api.nvim_create_buf(false, true)
    vim.api.nvim_buf_set_name(named, vim.fn.getcwd() .. '/dir/a.lua')

    local texts = {}
    for _, item in ipairs(buffers.source.items({ cwd = '/' })) do
      texts[item.buffer] = buffers.source.text(item)
    end

    assert.equal('dir/a.lua', texts[named])
    assert.equal('[No Name]', texts[unnamed])
    assert.is_nil(texts[unlisted])
    assert.is_nil(texts[vim.api.nvim_get_current_buf()])

    vim.api.nvim_buf_delete(named, { force = true })
    vim.api.nvim_buf_delete(unnamed, { force = true })
    vim.api.nvim_buf_delete(unlisted, { force = true })
  end)
end)
