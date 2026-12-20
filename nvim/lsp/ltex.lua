---@type vim.lsp.Config
return {
  cmd = { "ltex-ls-plus" },
  filetypes = { "tex", "bib" },
  root_markers = { ".git" },
  settings = {
    ltex = {
      language = "en",
    },
  },
}
