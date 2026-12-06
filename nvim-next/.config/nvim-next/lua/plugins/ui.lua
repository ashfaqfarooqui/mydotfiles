-- Look: Catppuccin Mocha, icons, dim inactive windows (Zed: inactive_opacity).
require("catppuccin").setup({
  flavour = "mocha",
  dim_inactive = { enabled = true, shade = "dark", percentage = 0.15 },
  auto_integrations = true,
  integrations = {
    snacks = { enabled = true },
    gitsigns = true,
    which_key = true,
    render_markdown = true,
    mini = { enabled = true },
  },
})
vim.cmd.colorscheme("catppuccin-mocha")

require("mini.icons").setup()

-- noice: the ":" command line as a centred popup with its completion menu
-- under it (preset command_palette), "/" search stays at the bottom.
-- Notifications go to snacks.notifier (noice picks snacks when present).
require("noice").setup({
  cmdline = { view = "cmdline_popup" },
  popupmenu = { enabled = true, backend = "nui" }, -- needed for the menu under the ":" popup
  lsp = {
    override = {
      ["vim.lsp.util.convert_input_to_markdown_lines"] = true,
      ["vim.lsp.util.stylize_markdown"] = true,
    },
    hover = { enabled = true },
    signature = { enabled = true }, -- opens signature help as you type args
  },
  presets = {
    bottom_search = true,
    command_palette = true,
    long_message_to_split = true,
    lsp_doc_border = true,
  },
})
