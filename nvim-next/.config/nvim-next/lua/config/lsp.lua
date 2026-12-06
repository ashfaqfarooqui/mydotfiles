-- Native LSP: configs come from nvim-lspconfig's lsp/*.lua, overrides here.
-- Default 0.12 keymaps: grn rename, gra code action, grr references,
-- gri implementation, grt type definition, gO symbols, K hover, <C-s> signature.

vim.lsp.config("rust_analyzer", {
  settings = {
    ["rust-analyzer"] = {
      cargo = { allFeatures = true },
      check = { command = "clippy" },
    },
  },
})

vim.lsp.config("nixd", {
  settings = { nixd = { formatting = { command = { "nixfmt" } } } },
})

vim.lsp.config("lua_ls", {
  settings = {
    Lua = {
      runtime = { version = "LuaJIT" },
      workspace = { checkThirdParty = false, library = { vim.env.VIMRUNTIME } },
    },
  },
})

-- Enable only servers whose binary is installed, so a missing one is silent.
local servers = {
  "rust_analyzer", "nixd", "pyright", "ruff", "marksman", "lua_ls",
  "texlab", "taplo", "yamlls", "jsonls", "metals",
}
-- Configs whose cmd is a function (jsonls) name their binary here.
local bin = { jsonls = "vscode-json-language-server" }
for _, name in ipairs(servers) do
  local cfg = vim.lsp.config[name]
  local cmd = bin[name] or (cfg and type(cfg.cmd) == "table" and cfg.cmd[1])
  if cmd and vim.fn.executable(cmd) == 1 then
    vim.lsp.enable(name)
  end
end

vim.diagnostic.config({
  severity_sort = true,
  virtual_text = { spacing = 2, source = "if_many" },
  float = { source = true },
})

vim.api.nvim_create_autocmd("LspAttach", {
  callback = function(ev)
    local client = assert(vim.lsp.get_client_by_id(ev.data.client_id))
    if client:supports_method("textDocument/inlayHint") then
      vim.lsp.inlay_hint.enable(true, { bufnr = ev.buf }) -- inlay_hints
    end
    if client:supports_method("textDocument/documentColor") then
      vim.lsp.document_color.enable(true, { bufnr = ev.buf }) -- lsp_document_colors
    end
  end,
})
