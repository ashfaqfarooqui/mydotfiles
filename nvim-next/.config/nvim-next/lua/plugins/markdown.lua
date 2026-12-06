-- Markdown: render in the buffer, live preview in the browser, paste images,
-- list continuation (bullets.vim, configured in plugins.lua), table alignment.

require("render-markdown").setup({
  completions = { lsp = { enabled = true } }, -- checkbox/callout completion
  anti_conceal = { enabled = true }, -- show raw text on the cursor line
  heading = { width = "block", left_pad = 1, right_pad = 2 },
  code = { width = "block", right_pad = 2 },
  pipe_table = { cell = "padded" },
})

require("livepreview.config").set({
  port = 5500,
  browser = "default",
  sync_scroll = true,
  picker = "snacks.picker",
})

require("img-clip").setup({
  default = {
    dir_path = "assets",
    relative_to_current_file = true,
    prompt_for_file_name = true,
  },
})

-- Aligns the table under the cursor on "|" and on leaving insert mode.
require("markdown-table-mode").setup({
  filetype = { "*.md" },
  options = { insert = true, insert_leave = true },
})
