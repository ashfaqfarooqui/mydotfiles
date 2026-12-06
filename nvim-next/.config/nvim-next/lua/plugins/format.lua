-- Format on :w (Zed format_on_save). The autosave timer writes with
-- :noautocmd, so it does not format, as in Zed.
local no_format = { markdown = true } -- Zed: Markdown format_on_save = off

require("conform").setup({
  formatters_by_ft = {
    lua = { "stylua" },
    python = { "ruff_format" },
    rust = { "rustfmt", lsp_format = "fallback" },
    nix = { "nixfmt" },
    ["*"] = { "trim_whitespace", "trim_newlines" }, -- remove_trailing_whitespace_on_save
  },
  default_format_opts = { lsp_format = "fallback" },
  format_on_save = function(bufnr)
    if no_format[vim.bo[bufnr].filetype] or vim.b[bufnr].no_autoformat then return end
    return { timeout_ms = 1000 }
  end,
})
