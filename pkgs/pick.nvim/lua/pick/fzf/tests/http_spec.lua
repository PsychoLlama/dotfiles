local http = require('pick.fzf.http')

describe('pick.fzf.http', function()
  it('only sends a length with a body', function()
    assert.equal(
      'GET /?limit=1 HTTP/1.1\r\nHost: fzf\r\n\r\n',
      http.encode('GET', '/?limit=1')
    )

    assert.equal(
      'POST / HTTP/1.1\r\nHost: fzf\r\nContent-Length: 3\r\n\r\n\195\169!',
      http.encode('POST', '/', 'é!')
    )
  end)

  it('extracts the body of a successful response', function()
    assert.equal(
      'a\r\n\r\nb',
      http.decode('HTTP/1.1 200 OK\r\nContent-Length: 6\r\n\r\na\r\n\r\nb')
    )
  end)

  it('rejects failures and empty responses', function()
    assert.is_nil(http.decode('HTTP/1.1 400 Bad Request\r\n\r\nnope'))
    assert.is_nil(http.decode(''))
  end)
end)
