-- blink.cmp v1: insert-mode completion with a docs window and frecency/typo-
-- tolerant ranking. It adds its LSP capabilities itself (plugin/blink-cmp.lua
-- calls vim.lsp.config('*', ...)). The ":" cmdline stays with noice.
require("blink.cmp").setup({
  -- Tab accepts (like Zed), S-Tab jumps back in a snippet, C-space opens the
  -- menu or toggles docs, C-e closes, C-n/C-p or Up/Down move.
  -- super-tab, not "enter": bullets.vim owns <CR> in Markdown.
  keymap = { preset = "super-tab" },
  appearance = { nerd_font_variant = "mono" },
  completion = {
    documentation = { auto_show = true, auto_show_delay_ms = 200 },
    ghost_text = { enabled = true },
    -- keymap doc: with super-tab, do not preselect while a snippet is active
    list = {
      selection = {
        preselect = function() return not require("blink.cmp").snippet_active({ direction = 1 }) end,
      },
    },
    menu = {
      draw = {
        treesitter = { "lsp" }, -- syntax-coloured labels
        components = { -- icons from mini.icons (recipes.md)
          kind_icon = {
            text = function(ctx) return (require("mini.icons").get("lsp", ctx.kind)) end,
            highlight = function(ctx) return select(2, require("mini.icons").get("lsp", ctx.kind)) end,
          },
        },
      },
    },
  },
  sources = { default = { "lsp", "path", "snippets", "buffer" } }, -- snippets: friendly-snippets
  signature = { enabled = false }, -- noice already shows signature help
  cmdline = { enabled = false }, -- noice popup + native wildmenu handle ":"
  fuzzy = { implementation = "prefer_rust_with_warning" },
})
