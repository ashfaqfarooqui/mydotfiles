-- Git: signs, hunks and inline blame (Zed git.inline_blame). Lazygit is in snacks.
require("gitsigns").setup({
  current_line_blame = true,
  current_line_blame_opts = { delay = 500 },
  on_attach = function(bufnr)
    local gs = require("gitsigns")
    local function map(mode, l, r, desc)
      vim.keymap.set(mode, l, r, { buffer = bufnr, desc = desc })
    end
    map("n", "]h", function() gs.nav_hunk("next") end, "Next hunk")
    map("n", "[h", function() gs.nav_hunk("prev") end, "Previous hunk")
    map("n", "<leader>hs", gs.stage_hunk, "Stage hunk")
    map("n", "<leader>hr", gs.reset_hunk, "Reset hunk")
    map("n", "<leader>hp", gs.preview_hunk_inline, "Preview hunk")
    map("n", "<leader>hb", function() gs.blame_line({ full = true }) end, "Blame line")
    map("n", "<leader>gd", gs.diffthis, "Diff against index")
    map("n", "<leader>gb", "<cmd>Gitsigns toggle_current_line_blame<cr>", "Toggle inline blame")
    map("n", "<leader>gB", "<cmd>Gitsigns blame<cr>", "Blame file")
  end,
})
