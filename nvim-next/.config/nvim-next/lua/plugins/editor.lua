-- snacks.nvim: picker, explorer, lazygit, terminal, zen, indent guides.
-- Setup runs early (snacks README: "Setup creates some autocmds").
require("snacks").setup({
  picker = { enabled = true },
  explorer = { enabled = true, replace_netrw = true, trash = true },
  lazygit = { enabled = true, configure = true }, -- themes lazygit to match
  terminal = { enabled = true },
  indent = { enabled = true }, -- indent_guides
  input = { enabled = true },
  notifier = { enabled = true },
  bigfile = { enabled = true },
  quickfile = { enabled = true },
  words = { enabled = true }, -- highlight references under the cursor
  zen = {
    enabled = true,
    toggles = { dim = false, git_signs = false, diagnostics = false, inlay_hints = false },
  },
  styles = {
    -- Writing mode: 84 columns gives an 80-column text area (Zed centered_layout)
    zen = { width = 84 },
  },
})

-- Which-key, 250 ms like Zed
require("which-key").setup({
  preset = "modern",
  delay = 250,
  spec = {
    { "<leader>a", group = "agent" },
    { "<leader>b", group = "buffer" },
    { "<leader>c", group = "code" },
    { "<leader>f", group = "file" },
    { "<leader>g", group = "git" },
    { "<leader>h", group = "hunk" },
    { "<leader>m", group = "markdown" },
    { "<leader>s", group = "search" },
    { "<leader>t", group = "terminal" },
    { "<leader>u", group = "ui" },
    { "<leader>w", group = "window" },
  },
})
