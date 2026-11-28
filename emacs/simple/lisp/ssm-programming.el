;;; ssm-programming.el --- language tooling -*- lexical-binding: t; -*-

(use-package eglot
  :ensure nil
  :hook
  ((c-mode . eglot-ensure)
   (c++-mode . eglot-ensure))
  :custom
  (eglot-events-buffer-config '(:size 0 :format full)) ; no LSP server log (avoids RAM bloat)
  (eglot-autoshutdown t)       ; kill clangd when the last file is closed
  (eglot-sync-connect 1)       ; don't freeze the UI if the server takes 1s to start
  (eglot-ignored-server-capabilities '(:inlayHintProvider)) ; no inlay hints
  :config
  (add-to-list 'eglot-server-programs
               '((c-mode c++-mode)
                 . ("clangd"
                    "--background-index"        ; index files in the background
                    "--clang-tidy"              ; enable the modern C++ linter
                    "--header-insertion=iwyu"   ; smart header auto-insertion
                    "--completion-style=detailed"
                    "--function-arg-placeholders" ; add argument placeholders on completion
                    "-j=4"))))                  ; use 4 threads (raise it if you have more cores)

(setq-default c-default-style "linux"
              c-basic-offset 4)

(use-package nix-mode
  :mode "\\.nix\\'")

;; Prefer the tree-sitter mode when its grammar is installed; otherwise the
;; nix-mode association above stays in effect. nix-mode has no built-in
;; tree-sitter derivation, so this is a separate package rather than a flag.
(use-package nix-ts-mode
  :when (treesit-language-available-p 'nix)
  :mode "\\.nix\\'")

(use-package rust-mode
  :mode "\\.rs\\'"
  :custom
  (rust-mode-treesitter-derive t)) ; use the tree-sitter grammar when available

(provide 'ssm-programming)
;;; ssm-programming.el ends here
