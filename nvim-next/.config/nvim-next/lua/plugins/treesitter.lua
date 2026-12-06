-- nvim-treesitter (main branch) only installs parsers. Highlighting and
-- indent are started here, per its README.
local parsers = {
  "bash", "diff", "gitcommit", "html", "json", "latex", "lua", "markdown",
  "markdown_inline", "nix", "python", "query", "regex", "rust", "scala",
  "toml", "vim", "vimdoc", "yaml",
}
require("nvim-treesitter").install(parsers) -- async; no-op when installed

vim.api.nvim_create_autocmd("FileType", {
  callback = function(ev)
    if pcall(vim.treesitter.start, ev.buf) then
      vim.bo[ev.buf].indentexpr = "v:lua.require'nvim-treesitter'.indentexpr()"
    end
  end,
})
