;;; lsp-config.el --- LSP and related UI configuration  -*- lexical-binding: t; -*-
;;; Code:

(use-package lsp-mode
  :ensure t
  :defer nil
  :after poetry
  :init
  (setq lsp-auto-guess-root nil
        lsp-keep-workspace-alive nil
        lsp-session-file (expand-file-name ".lsp-session" user-emacs-directory)
        lsp-restart 'ignore)

  :config
  (setq lsp-headerline-breadcrumb-enable nil
        lsp-enable-file-watchers nil
        lsp-file-watch-threshold 20000)

  (setq lsp-rust-analyzer-server-display-inlay-hints nil
        lsp-rust-analyzer-cargo-watch-command "clippy"
        lsp-rust-features "all"
        lsp-rust-analyzer-completion-add-call-parenthesis t
        lsp-rust-analyzer-completion-add-call-argument-snippets t)

  ;; lsp-ts-query's default value for lsp-ts-query-parser-install-directories
  ;; errors with (void-function nil) while lsp--require-packages loads every
  ;; client alphabetically, aborting before it ever reaches lsp-rust and
  ;; leaving every language without a backend
  (setq lsp-client-packages (delete 'lsp-ts-query lsp-client-packages))

  )

(use-package lsp-ui
  :after lsp-mode
  :config
  (setq lsp-ui-doc-enable nil
        lsp-ui-doc-include-signature t
        lsp-ui-doc-position 'top
        lsp-ui-doc-side 'right
        lsp-ui-doc-show-with-cursor t
        lsp-ui-doc-use-childframe t
        lsp-ui-peek-enable t
        lsp-ui-sideline-enable t
        lsp-ui-sideline-ignore-duplicate t
        lsp-ui-flycheck-enable t
        lsp-ui-flycheck-check-mode 'project
        lsp-ui-sideline-show-symbol nil
        lsp-ui-sideline-show-hover nil
        lsp-ui-doc-delay 0.5
        lsp-ui-doc-max-height 70
        lsp-ui-doc-border "#8B8FE2"
        lsp-headerline-breadcrumb-enable-diagnostics nil)

  (define-key lsp-ui-mode-map
              [remap xref-find-definitions]
              #'lsp-ui-peek-find-definitions)

  (define-key lsp-ui-mode-map
              [remap xref-find-references]
              #'lsp-ui-peek-find-references)

  (global-set-key (kbd "C-c C-d") 'lsp-ui-doc-show))

(with-eval-after-load 'lsp-mode
  (setq lsp-signature-auto-activate nil)
  (define-key lsp-mode-map (kbd "C-c r") #'lsp-rename))

(advice-add 'lsp--info :around (lambda (&rest _) nil))


(provide 'lsp-config)
;;; lsp-config.el ends here
