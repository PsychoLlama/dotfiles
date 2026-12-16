-- Suggest as I type.
vim.opt.autocomplete = true
vim.opt.completeopt = { 'menuone', 'noselect', 'fuzzy', 'popup' }

-- Prompts own their input. Example: `picker.nvim`.
vim.api.nvim_create_autocmd('InsertEnter', {
  group = vim.api.nvim_create_augroup('prompt-completion', {}),
  callback = function(args)
    if vim.bo[args.buf].buftype == 'prompt' then
      vim.bo[args.buf].autocomplete = false
    end
  end,
})

-- Language servers (through `omnifunc`), paths, then words on screen.
vim.opt.complete = {
  'o',
  "Fv:lua.require'editor.path_completion'.complete",
  '.',
  'w',
}

-- I don't use snippets. Ask servers for plain text.
vim.lsp.config('*', {
  capabilities = {
    textDocument = {
      completion = { completionItem = { snippetSupport = false } },
    },
  },
})

-- It refuses to complete anything without snippets.
vim.lsp.config('jsonls', {
  capabilities = {
    textDocument = {
      completion = { completionItem = { snippetSupport = true } },
    },
  },
})

local item_kind = vim.lsp.protocol.CompletionItemKind

--- @param item table See `:help complete-items`.
--- @return integer group Lower sorts first.
--- @return number score Higher is a better match.
--- @return string text
local function rank(item)
  local lsp_item =
    vim.tbl_get(item, 'user_data', 'nvim', 'lsp', 'completion_item')

  if not lsp_item then
    return item.user_data == 'path' and 2 or 4, 0, item.word
  end

  -- Servers that understand paths know better than the file system. The rest
  -- offer unrelated symbols.
  local is_path = lsp_item.kind == item_kind.File
    or lsp_item.kind == item_kind.Folder

  -- The score is undocumented, so don't depend on it.
  return is_path and 1 or 3,
    item._fuzzy_score or 0,
    lsp_item.sortText or lsp_item.label
end

local function compare_items(a, b)
  local a_group, a_score, a_text = rank(a)
  local b_group, b_score, b_text = rank(b)

  if a_group ~= b_group then
    return a_group < b_group
  elseif a_score ~= b_score then
    return a_score > b_score
  end

  return a_text < b_text
end

vim.api.nvim_create_autocmd('LspAttach', {
  group = vim.api.nvim_create_augroup('lsp-completion', {}),
  callback = function(args)
    vim.lsp.completion.enable(true, args.data.client_id, args.buf, {
      cmp = compare_items,
    })
  end,
})

local function is_selected()
  return vim.fn.complete_info({ 'selected' }).selected ~= -1
end

local function has_text_before_cursor()
  local col = vim.api.nvim_win_get_cursor(0)[2]
  local char = vim.api.nvim_get_current_line():sub(col, col)

  return char:match('%S') ~= nil
end

vim.keymap.set('i', '<tab>', function()
  if vim.fn.pumvisible() == 1 or has_text_before_cursor() then
    return '<c-n>'
  end

  return '<tab>'
end, { expr = true, desc = 'Select next completion, or open the menu' })

vim.keymap.set('i', '<s-tab>', function()
  return vim.fn.pumvisible() == 1 and '<c-p>' or ''
end, { expr = true, desc = 'Select previous completion' })

-- Endwise would otherwise wrap this mapping and treat `<c-y>` as a line break.
vim.g.endwise_no_mappings = true

vim.keymap.set('i', '<cr>', function()
  local visible = vim.fn.pumvisible() == 1

  -- Only an explicit accept applies side effects, such as auto-imports.
  if visible and is_selected() then
    return vim.keycode('<c-y>')
  end

  local line_break = require('nvim-autopairs').autopairs_cr()
  return (visible and vim.keycode('<c-e>') or '')
    .. vim.fn.EndwiseAppend(line_break)
end, {
  expr = true,
  silent = true,
  replace_keycodes = false,
  desc = 'Accept the selected completion, or break the line',
})
