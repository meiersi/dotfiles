-- Minimal Neovim config, mirroring the VSCodeVim setup in VS Code and IdeaVim.
-- Needs Nvim >= 0.12 (vim.pack); for treesitter also the `tree-sitter` CLI and a C compiler.
-- Plugins: :lua vim.pack.update() to update; nvim-pack-lock.json pins revisions.

vim.g.mapleader = ' '
vim.g.maplocalleader = ','

-- Options --------------------------------------------------------------------

local o = vim.opt
o.number = true
o.relativenumber = true -- see smartRelativeLine below
o.scrolloff = 5 -- editor.cursorSurroundingLines
o.expandtab = true
o.shiftwidth = 2
o.softtabstop = 2
o.tabstop = 2
o.wrap = false
o.gdefault = true
o.ignorecase = false
o.hlsearch = true
o.splitright = true
o.splitbelow = true
o.undofile = true
o.list = true
o.listchars = { tab = '▸ ', trail = '·', extends = '❯', precedes = '❮', nbsp = '␣' }
-- vim.useSystemClipboard. In an sbx sandbox this goes through its wl-copy/wl-paste
-- shims; enable them on the host with `sbx settings set clipboard.textCopy true`.
o.clipboard = 'unnamedplus'
o.autowriteall = true
o.timeoutlen = 500

-- Autocommands ---------------------------------------------------------------

local group = vim.api.nvim_create_augroup('config', { clear = true })
local au = function(event, opts)
  vim.api.nvim_create_autocmd(event, vim.tbl_extend('force', { group = group }, opts))
end

-- vim.highlightedyank
au('TextYankPost', { callback = function() vim.hl.on_yank({ timeout = 300 }) end })

-- files.trimTrailingWhitespace
au('BufWritePre', {
  callback = function()
    if not vim.bo.modifiable or vim.bo.binary then return end
    local view = vim.fn.winsaveview()
    vim.cmd([[keeppatterns silent! %s/\s\+$//e]])
    vim.fn.winrestview(view)
  end,
})

-- files.autoSave = onFocusChange
au({ 'FocusLost', 'BufLeave' }, { command = 'silent! wall' })

-- vim.smartRelativeLine: relative numbers only in the focused window in normal mode
au({ 'InsertEnter', 'WinLeave', 'FocusLost' }, {
  callback = function() if vim.wo.number then vim.wo.relativenumber = false end end,
})
au({ 'InsertLeave', 'WinEnter', 'FocusGained' }, {
  callback = function()
    if vim.wo.number and vim.fn.mode() ~= 'i' then vim.wo.relativenumber = true end
  end,
})

-- Reopen files at the last cursor position
au('BufReadPost', {
  callback = function(args)
    local mark = vim.api.nvim_buf_get_mark(args.buf, '"')
    if mark[1] > 0 and mark[1] <= vim.api.nvim_buf_line_count(args.buf) then
      pcall(vim.api.nvim_win_set_cursor, 0, mark)
    end
  end,
})

vim.filetype.add({ extension = { daml = 'daml', journal = 'ledger' } })

-- Keymaps (vim.*ModeKeyBindings) ---------------------------------------------

local map = vim.keymap.set
map('i', 'jj', '<Esc>')
map({ 'n', 'x', 'o' }, 'H', '^')
map({ 'n', 'x', 'o' }, 'L', '$')
map('n', '<Tab>', 'i<Tab><Esc>')
map('n', '<leader>q', '<cmd>q<cr>')
map('n', '<leader>x', '<cmd>x!<cr>')
map('n', '<leader>\\', '<cmd>vsplit<cr>')
map('n', '<leader>/', '<cmd>nohlsearch<cr>')
for _, k in ipairs({ 'h', 'j', 'k', 'l' }) do
  map('n', '<leader>' .. k, '<C-w>' .. k)
end
map('n', '<leader>tt', '<cmd>tabnew<cr>')
map('n', '<leader>tn', '<cmd>tabnext<cr>')
map('n', '<leader>tp', '<cmd>tabprevious<cr>')
map('n', '<leader>to', '<cmd>tabonly<cr>')
map({ 'n', 'x' }, '<leader>y', '"+y')
map({ 'n', 'x' }, '<leader>p', '"+p')
map({ 'n', 'x' }, '<leader>P', '"+P')
-- Without an LSP the "problems" are quickfix entries (e.g. from grep)
map('n', '<leader>n', '<cmd>cnext<cr>')
map('n', '<leader>N', '<cmd>cprevious<cr>')

-- Plugins ----------------------------------------------------------------------

-- Compile treesitter parsers after installing or updating nvim-treesitter.
au('PackChanged', {
  callback = function(ev)
    if ev.data.spec.name == 'nvim-treesitter' and ev.data.kind ~= 'delete' then
      if not ev.data.active then vim.cmd.packadd('nvim-treesitter') end
      vim.cmd('TSUpdate')
    end
  end,
})

vim.pack.add({
  'https://github.com/folke/flash.nvim',
  'https://github.com/kylechui/nvim-surround',
  'https://github.com/chrisgrieser/nvim-spider',
  'https://github.com/ibhagwan/fzf-lua',
  'https://github.com/stevearc/oil.nvim',
  { src = 'https://github.com/nvim-treesitter/nvim-treesitter', version = 'main' },
  'https://github.com/nvim-treesitter/nvim-treesitter-context',
}, { confirm = false })

-- flash.nvim: vim.sneak + vim.easymotion (`s{char}{char}{label}`, also on <leader>s)
require('flash').setup({ modes = { search = { enabled = false } } })
map({ 'n', 'x', 'o' }, 's', function() require('flash').jump() end)
map({ 'n', 'x', 'o' }, '<leader>s', function() require('flash').jump() end)
map('o', 'r', function() require('flash').remote() end)

-- nvim-surround: vim.surround (ys/ds/cs, S in visual mode)
require('nvim-surround').setup()

-- nvim-spider: vim.camelCaseMotion; w/e/b/ge stop at camelCase and snake_case parts
for _, m in ipairs({ 'w', 'e', 'b', 'ge' }) do
  map({ 'n', 'x', 'o' }, m, function() require('spider').motion(m) end)
end

-- fzf-lua: workbench.action.quickOpen and friends
local fzf = require('fzf-lua')
fzf.setup({ defaults = { file_icons = false } })
map('n', '<leader>o', fzf.files)
map('n', '<leader>b', fzf.buffers)
map('n', '<leader>g', fzf.live_grep)
map({ 'n', 'x' }, '<leader>*', fzf.grep_cword)
map('n', '<leader>m', fzf.marks) -- bookmarks: set with m{a-z}/m{A-Z}
map('n', '<leader>r', fzf.resume)
map('n', '<leader>:', fzf.commands)
map('n', '<leader>?', fzf.keymaps)

-- oil.nvim: `-` opens the file's directory as an editable buffer
require('oil').setup({ columns = {}, view_options = { show_hidden = true } })
map('n', '-', '<cmd>Oil<cr>')

-- treesitter: highlighting, indent, and sticky scroll via treesitter-context
local parsers = {
  'bash', 'diff', 'fish', 'git_rebase', 'gitcommit', 'haskell', 'javascript', 'json',
  'lua', 'markdown', 'markdown_inline', 'nix', 'scala', 'toml', 'tsx', 'typescript',
  'vim', 'vimdoc', 'yaml',
}
require('nvim-treesitter').install(parsers)
vim.treesitter.language.register('haskell', 'daml') -- close enough for highlighting
au('FileType', {
  callback = function(args)
    if pcall(vim.treesitter.start, args.buf) then
      vim.bo[args.buf].indentexpr = "v:lua.require'nvim-treesitter'.indentexpr()"
    end
  end,
})
require('treesitter-context').setup({ max_lines = 5 })
