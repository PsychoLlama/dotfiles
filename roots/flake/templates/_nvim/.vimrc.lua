local repo = vim.fn.expand('<sfile>:h')

require('core.pkg').use('my-plugin', { source = repo })
