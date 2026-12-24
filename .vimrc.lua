local pkg = require('core.pkg')
local plugins = vim.fn.expand('<sfile>:h') .. '/pkgs/nvim-plugins'

for _, source in ipairs(vim.fn.glob(plugins .. '/*.nvim', true, true)) do
  pkg.use(vim.fs.basename(source), { source = source })
end
