describe('core.pkg', function()
  local pkg
  local root
  local original = {}

  --- Create a plugin directory.
  --- @param path string
  --- @param files? table<string, string>
  local function create(path, files)
    local source = vim.fs.joinpath(root, path)
    vim.fn.mkdir(source, 'p')

    for name, text in pairs(files or {}) do
      local file = vim.fs.joinpath(source, name)
      vim.fn.mkdir(vim.fs.dirname(file), 'p')
      vim.fn.writefile(vim.split(text, '\n'), file)
    end

    return source
  end

  before_each(function()
    original = {
      runtimepath = vim.o.runtimepath,
      packpath = vim.o.packpath,
    }

    root = vim.fs.normalize(vim.fn.tempname())
    package.loaded['core.pkg'] = nil
    pkg = require('core.pkg')
    vim.g.sourced = 0

    vim.opt.packpath:prepend(root)
    pkg._set_manifest({
      {
        name = 'installed',
        source = create('pack/test/opt/installed', {
          ['plugin/installed.lua'] = 'vim.g.sourced = vim.g.sourced + 1',
        }),
        opts = { a = 1, nested = { b = 2 } },
      },
    })
  end)

  after_each(function()
    vim.o.runtimepath = original.runtimepath
    vim.o.packpath = original.packpath
    vim.fn.delete(root, 'rf')
  end)

  it('hides bulky fields when printed', function()
    local plugin = assert(pkg.get('installed'))
    pkg.use('installed', { opts = { c = 3 }, defer = { cmd = 'Installed' } })

    local output = vim.inspect(plugin)

    assert.is_truthy(output:find('source', 1, true))
    assert.is_nil(output:find('opts', 1, true))
    assert.is_nil(output:find('defer', 1, true))
    assert.is_nil(output:find('metatable', 1, true))
  end)

  it('keeps what a spec leaves out', function()
    local before = assert(pkg.get('installed')).source
    local plugin = pkg.use('installed', { opts = { nested = { c = 3 } } })

    assert.equal(before, plugin.source)
    assert.same({ a = 1, nested = { b = 2, c = 3 } }, plugin.opts)
    assert.equal(1, #pkg.list())
  end)

  it('finds packages that nix did not install', function()
    local source = create('pack/test/opt/extra')

    assert.equal(source, pkg.use('extra').source)
  end)

  it('rejects an unknown plugin without a source', function()
    assert.error_matches(function()
      pkg.use('unknown', { opts = {} })
    end, 'not installed')

    assert.is_nil(pkg.get('unknown'))
  end)

  it('reports the file a config function came from', function()
    local this_file = debug.getinfo(1, 'S').source:sub(2)
    local plugin = pkg.use('installed', { config = function() end })

    assert.equal(vim.fs.normalize(this_file), plugin.config)
  end)

  it('runs a config once, with changes made to its opts', function()
    local calls = {}
    local plugin = pkg.use('installed', {
      config = function(opts)
        table.insert(calls, opts.a)
      end,
    })

    plugin.opts.a = 5
    pkg.load()
    pkg._eval_configs()
    plugin:load()

    assert.same({ 5 }, calls)
  end)

  it('never loads a disabled plugin', function()
    pkg.disable('installed')
    pkg.disable('unknown')
    pkg.load()

    assert.equal('disabled', assert(pkg.get('installed')).status)
    assert.equal(0, vim.g.sourced)
  end)

  it('refuses to change a loaded plugin', function()
    pkg.load()

    assert.error_matches(function()
      pkg.use('installed', { opts = {} })
    end, 'already loaded')

    assert.error_matches(function()
      pkg.disable('installed')
    end, 'already loaded')
  end)

  it('sources plugin files of a local checkout after startup', function()
    local source = create('checkout', {
      ['plugin/a.lua'] = 'vim.g.sourced = vim.g.sourced + 10',
      ['after/plugin/b.vim'] = 'let g:sourced += 100',
    })

    pkg.use('installed', { source = source }):load()

    assert.equal(110, vim.g.sourced)
  end)

  it('loads a deferred plugin on its trigger', function()
    local source = create('deferred', {
      ['plugin/deferred.lua'] = [[
        vim.api.nvim_create_user_command('Deferred', function(args)
          vim.g.sourced = args.args
        end, { nargs = '*' })
      ]],
    })

    local plugin =
      pkg.use('deferred', { source = source, defer = { cmd = 'Deferred' } })

    pkg.load()
    assert.equal('deferred', plugin.status)

    vim.cmd('Deferred hello')
    assert.equal('loaded', plugin.status)
    assert.equal('hello', vim.g.sourced)

    vim.api.nvim_del_user_command('Deferred')
  end)

  it('removes triggers when disabled', function()
    pkg.use('installed', { defer = { cmd = 'Installed', keys = 'gX' } })
    pkg.load()
    assert.equal(2, vim.fn.exists(':Installed'))

    pkg.disable('installed')
    assert.equal(0, vim.fn.exists(':Installed'))
    assert.equal('', vim.fn.maparg('gX', 'n'))
  end)
end)
