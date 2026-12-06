-- Editing helpers: auto pairs (blink.pairs), surround (mini.surround) and
-- extra text objects (mini.ai).

-- blink.pairs needs its native parser. The README's vim.pack recipe calls
-- download() before setup(); download() is a no-op once the library exists,
-- but skip it entirely when available to keep startup free of the check.
local bp = require("blink.pairs")
if not bp.library_available() then bp.download():pwait(60000) end
bp.setup({
  mappings = {
    enabled = true,
    cmdline = true,
    disabled_filetypes = {},
  },
  highlights = {
    enabled = true, -- rainbow brackets
    cmdline = false, -- needs ui2, which noice replaces
    matchparen = { enabled = true },
  },
})

-- Surround: sa (add), sd (delete), sr (replace), sf/sF (find), sh (highlight).
-- Example: saiw" wraps a word in quotes, sd( removes parentheses, sr'" swaps.
require("mini.surround").setup()

-- Text objects: f function call, a argument, q quote, b bracket, t tag.
-- "next/last" use aN/iN/aL/iL so Nvim 0.12's an/in incremental selection
-- (treesitter nodes, visual mode) keeps working. See :h MiniAi-default-an-in
require("mini.ai").setup({
  n_lines = 500,
  mappings = {
    around_next = "aN",
    inside_next = "iN",
    around_last = "aL",
    inside_last = "iL",
  },
})
