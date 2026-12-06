-- Keymaps: the same leader layout as zed/.config/zed/keymap.json.
local map = function(mode, lhs, rhs, desc)
  vim.keymap.set(mode, lhs, rhs, { desc = desc, silent = true })
end
local P = function(name, opts)
  return function() Snacks.picker[name](opts) end
end

-- Insert / normal basics
map("i", "jk", "<Esc>", "Normal mode")
map("n", "<C-d>", "<C-d>zz", "Half page down, centred")
map("n", "<C-u>", "<C-u>zz", "Half page up, centred")
map("n", "n", "nzzzv", "Next match, centred")
map("n", "N", "Nzzzv", "Previous match, centred")
map("n", "<Esc>", "<cmd>nohlsearch<cr>", "Clear search highlight")
map("x", "J", ":m '>+1<cr>gv=gv", "Move selection down")
map("x", "K", ":m '<-2<cr>gv=gv", "Move selection up")
map("t", "<Esc><Esc>", "<C-\\><C-n>", "Leave terminal mode")

-- Windows: Ctrl-hjkl moves between nvim windows. Alt-hjkl is left free for
-- herdr panes (herdr-app keys.json: alt-h/j/k/l = pane.go).
map("n", "<C-h>", "<C-w>h", "Window left")
map("n", "<C-j>", "<C-w>j", "Window down")
map("n", "<C-k>", "<C-w>k", "Window up")
map("n", "<C-l>", "<C-w>l", "Window right")

-- Same keys from inside a plain shell terminal (not lazygit/opencode, which
-- use Ctrl-hjkl themselves): leave terminal mode and move in one step.
vim.api.nvim_create_autocmd("TermOpen", {
  callback = function(ev)
    local shell = vim.fs.basename(vim.o.shell)
    if not vim.api.nvim_buf_get_name(ev.buf):match(shell .. "$") then return end
    for _, k in ipairs({ "h", "j", "k", "l" }) do
      vim.keymap.set("t", "<C-" .. k .. ">", "<C-\\><C-n><C-w>" .. k, { buffer = ev.buf })
    end
  end,
})

-- Window mode: <leader>ww keeps a which-key popup open, so single keys
-- move (hjkl), resize (< > + - =), swap (x), split (s v) and close (q)
-- until <Esc>.
map("n", "<leader>ww", function()
  require("which-key").show({ keys = "<c-w>", loop = true })
end, "Window mode (sticky)")
map("n", "<leader>wo", "<C-w>o", "Close other windows")
map("n", "<leader>w=", "<C-w>=", "Equalise sizes")
map("n", "<leader>wm", function() Snacks.zen.zoom() end, "Maximise / restore")
map("n", "<leader>wp", "<C-w>p", "Previous window")

-- Completion keys (Tab, S-Tab, C-space, C-e) come from blink.cmp's
-- super-tab preset, see plugins/completion.lua.

-- Files and buffers
map("n", "<leader><space>", P("smart"), "Find files (smart)")
map("n", "<leader>ff", P("files"), "Find files")
map("n", "<leader>fr", P("recent"), "Recent files")
map("n", "<leader>fc", P("files", { cwd = vim.fn.stdpath("config") }), "Config files")
map("n", "<leader>,", P("buffers"), "Buffers")
map("n", "<leader>bb", P("buffers"), "Buffers")
map("n", "<leader>bd", function() Snacks.bufdelete() end, "Delete buffer")
map("n", "<leader>e", function() Snacks.explorer() end, "Explorer")

-- Search
map("n", "<leader>/", P("grep"), "Grep project")
map("n", "<leader>sg", P("grep"), "Grep project")
map("n", "<leader>sw", P("grep_word"), "Grep word under cursor")
map("n", "<leader>ss", P("lsp_symbols"), "Document symbols")
map("n", "<leader>sS", P("lsp_workspace_symbols"), "Workspace symbols")
map("n", "<leader>sh", P("help"), "Help")
map("n", "<leader>sk", P("keymaps"), "Keymaps")
map("n", "<leader>sr", P("resume"), "Resume last picker")

-- Git (hunk and blame keys are in plugins/git.lua)
map("n", "<leader>gg", function() Snacks.lazygit() end, "Lazygit")
map("n", "<leader>gl", function() Snacks.lazygit.log_file() end, "Lazygit file log")
map("n", "<leader>gs", P("git_status"), "Git status")

-- Code
map("n", "<leader>ca", vim.lsp.buf.code_action, "Code action")
map("n", "<leader>cr", vim.lsp.buf.rename, "Rename")
map({ "n", "x" }, "<leader>cf", function() require("conform").format({ async = true }) end, "Format")
map("n", "<leader>cd", P("diagnostics"), "Diagnostics")
map("n", "gd", P("lsp_definitions"), "Go to definition")

-- Agent and terminal
map("n", "<leader>aa", function() Snacks.terminal.toggle("opencode") end, "opencode")
map("n", "<leader>tt", function() Snacks.terminal.toggle() end, "Terminal")
map({ "n", "t" }, "<C-/>", function() Snacks.terminal.toggle() end, "Terminal")

-- Windows
map("n", "<leader>wv", "<C-w>v", "Split right")
map("n", "<leader>ws", "<C-w>s", "Split down")
map("n", "<leader>wq", "<C-w>q", "Close window")

-- UI toggles
map("n", "<leader>uw", "<cmd>set wrap!<cr>", "Toggle wrap")
map("n", "<leader>un", "<cmd>set number! relativenumber!<cr>", "Toggle line numbers")
map("n", "<leader>uh", function()
  vim.lsp.inlay_hint.enable(not vim.lsp.inlay_hint.is_enabled())
end, "Toggle inlay hints")
map("n", "<leader>uu", "<cmd>Undotree<cr>", "Undo tree")
map("n", "<leader>z", function() Snacks.zen() end, "Writing mode")
map("n", "<leader>Z", function() Snacks.zen.zoom() end, "Zoom window")

-- Markdown (buffer-local, so they show only in .md files)
vim.api.nvim_create_autocmd("FileType", {
  pattern = "markdown",
  callback = function(ev)
    local m = function(lhs, rhs, desc)
      vim.keymap.set("n", lhs, rhs, { buffer = ev.buf, desc = desc })
    end
    m("<leader>mp", "<cmd>LivePreview start<cr>", "Preview in browser")
    m("<leader>mc", "<cmd>LivePreview close<cr>", "Close browser preview")
    m("<leader>mr", "<cmd>RenderMarkdown buf_toggle<cr>", "Toggle rendering")
    m("<leader>mi", "<cmd>PasteImage<cr>", "Paste image")
    m("<leader>mt", "<cmd>Mtm<cr>", "Toggle table mode")
  end,
})
