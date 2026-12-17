local author = require('editor.author')

describe('editor.author.rank', function()
  --- @param names (string|false)[] `false` for an uncommitted line.
  --- @return git.blame.Line[]
  local function lines(names)
    local result = {}
    for i, name in ipairs(names) do
      table.insert(result, {
        line = i,
        commit = name and {
          hash = 'abc',
          author = { name = name, email = '', time = 0 },
          summary = '',
        } or nil,
      })
    end

    return result
  end

  it('ranks authors by how much they own', function()
    assert.same({
      { name = 'b', percentage = 67 },
      { name = 'a', percentage = 33 },
    }, author.rank(lines({ 'b', 'a', 'b' }), 'me'))
  end)

  it('credits uncommitted lines to me', function()
    assert.same({
      { name = 'me', percentage = 75 },
      { name = 'a', percentage = 25 },
    }, author.rank(lines({ 'me', false, 'a', false }), 'me'))
  end)

  it('breaks ties by name', function()
    assert.same({
      { name = 'a', percentage = 50 },
      { name = 'b', percentage = 50 },
    }, author.rank(lines({ 'b', 'a' }), 'me'))
  end)
end)
