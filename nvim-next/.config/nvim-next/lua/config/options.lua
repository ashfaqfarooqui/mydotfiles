-- Editor options. Comments name the Zed setting each one mirrors.
local o = vim.opt

o.number = true
o.relativenumber = true -- relative_line_numbers
o.scrolloff = 8 -- vertical_scroll_margin
o.tabstop = 4 -- tab_size
o.shiftwidth = 4
o.expandtab = true -- hard_tabs = false
o.wrap = true -- soft_wrap = editor_width
o.linebreak = true
o.breakindent = true
o.ignorecase = true -- use_smartcase_search
o.smartcase = true
o.signcolumn = "yes"
o.cursorline = true
o.splitright = true
o.splitbelow = true
o.undofile = true
o.clipboard = "unnamedplus" -- Zed vim mode yanks to the system clipboard
o.updatetime = 250
o.timeoutlen = 400
o.confirm = true
o.mouse = "a"
o.showmode = false
o.laststatus = 3 -- one global statusline (0.12 default statusline content)

-- Borders on floats and the completion menu
o.winborder = "rounded"
o.pumborder = "rounded"
o.pumheight = 12

-- Insert completion: blink.cmp (plugins/completion.lua).

-- show_whitespaces = selection has no exact equivalent; keep it off.
o.list = false

-- Folds from treesitter, all open by default
o.foldmethod = "expr"
o.foldexpr = "v:lua.vim.treesitter.foldexpr()"
o.foldlevel = 99
o.foldtext = ""

-- Project-local .nvim.lua (Zed: trust_all_worktrees = false; Nvim asks first)
o.exrc = true
