-- All plugins in one vim.pack.add call (installs in parallel).
-- Versions are pinned in nvim-pack-lock.json. Update with :lua vim.pack.update()

-- Hook: rebuild treesitter parsers after the plugin updates.
vim.api.nvim_create_autocmd("PackChanged", {
  callback = function(ev)
    local d = ev.data
    if d.spec.name == "nvim-treesitter" and d.kind == "update" then
      if not d.active then vim.cmd.packadd("nvim-treesitter") end
      vim.cmd("TSUpdate")
    end
  end,
})

-- Must be set before bullets.vim loads.
vim.g.bullets_enabled_file_types = { "markdown", "text", "gitcommit" }
vim.g.bullets_set_mappings = 1

local gh = function(repo) return "https://github.com/" .. repo end

vim.pack.add({
  { src = gh("catppuccin/nvim"), name = "catppuccin" },
  gh("nvim-mini/mini.icons"),
  gh("folke/snacks.nvim"),
  gh("folke/which-key.nvim"),
  gh("MunifTanjim/nui.nvim"),
  gh("folke/noice.nvim"), -- cmdline popup, messages, LSP hover/signature
  gh("lewis6991/gitsigns.nvim"),
  gh("stevearc/conform.nvim"),
  gh("neovim/nvim-lspconfig"), -- data only: lsp/*.lua configs for vim.lsp.enable
  { src = gh("nvim-treesitter/nvim-treesitter"), version = "main" },
  -- Completion: blink.cmp v1 (release tag, so the prebuilt fuzzy binary downloads)
  { src = gh("saghen/blink.cmp"), version = vim.version.range("1.*") },
  gh("rafamadriz/friendly-snippets"),
  -- Editing: auto pairs with rainbow brackets, surround, text objects
  gh("saghen/blink.lib"),
  { src = gh("saghen/blink.pairs"), version = vim.version.range("*") }, -- release tag: prebuilt binary
  gh("nvim-mini/mini.surround"),
  gh("nvim-mini/mini.ai"),
  -- Markdown
  gh("MeanderingProgrammer/render-markdown.nvim"),
  gh("brianhuster/live-preview.nvim"),
  gh("HakonHarnes/img-clip.nvim"),
  gh("bullets-vim/bullets.vim"),
  gh("Kicamon/markdown-table-mode.nvim"),
}, { confirm = false })

require("plugins.ui")
require("plugins.editor")
require("plugins.editing")
require("plugins.completion")
require("plugins.git")
require("plugins.treesitter")
require("plugins.format")
require("plugins.markdown")
