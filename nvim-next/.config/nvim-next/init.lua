-- nvim-next: a native-first Neovim 0.12 config, modelled on the Zed setup.
-- Start it with the `nvim-next` alias (NVIM_APPNAME=nvim-next).
--
-- Order matters: options and leader first, then plugins (vim.pack), then the
-- config that uses the plugins.

vim.g.mapleader = " "
vim.g.maplocalleader = "\\"

-- The cmdline and messages are drawn by noice.nvim (plugins/ui.lua). Do not
-- also enable the 0.12 ui2 (vim._core.ui2): both attach to the same UI events.

require("config.options")
require("plugins") -- vim.pack.add + plugin setup
require("config.lsp")
require("config.autocmds")
require("config.keymaps")
