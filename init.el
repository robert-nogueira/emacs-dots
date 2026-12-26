;;; init.el --- Emacs Initialization File -*- lexical-binding: t -*-

;;; Commentary:
;; This file loads all necessary configurations for Emacs.

;;; Code:

(let ((nvm-dir (expand-file-name "~/.config/nvm")))
  (setenv "NVM_DIR" nvm-dir)
  (when (file-exists-p (concat nvm-dir "/nvm.sh"))
    (let ((path-from-nvm (shell-command-to-string
                          (concat
                           "bash -c 'source " nvm-dir "/nvm.sh && echo $PATH'"))))
      (setenv "PATH" (string-trim path-from-nvm))
      (setq exec-path (split-string (string-trim path-from-nvm) path-separator)))))

(defvar config-dir (expand-file-name "config" user-emacs-directory))
(setq shell-file-name "/bin/zsh")
(setq explicit-shell-file-name "/bin/zsh")

(add-to-list 'load-path config-dir)

(load (expand-file-name "core/packages" config-dir))
(load (expand-file-name "optimization" config-dir))
(load (expand-file-name "core/keybindings" config-dir))
(load (expand-file-name "core/settings" config-dir))
(load (expand-file-name "core/clipboard" config-dir))
(load (expand-file-name "tools/functions" config-dir))

(load (expand-file-name "completion/company" config-dir))
(load (expand-file-name "completion/vertico" config-dir))
(load (expand-file-name "completion/marginalia" config-dir))
(load (expand-file-name "completion/orderless" config-dir))
(load (expand-file-name "completion/consult" config-dir))

(load (expand-file-name "ui/interface" config-dir))
(load (expand-file-name "ui/theme" config-dir))
(load (expand-file-name "ui/faces" config-dir))
(load (expand-file-name "ui/syntax" config-dir))
(load (expand-file-name "ui/dashboard" config-dir))
(load (expand-file-name "ui/modeline" config-dir))

(load (expand-file-name "programming/lsp" config-dir))
(load (expand-file-name "programming/formatting" config-dir))
(load (expand-file-name "programming/python" config-dir))
(load (expand-file-name "programming/rust" config-dir))
(load (expand-file-name "programming/lua" config-dir))
(load (expand-file-name "programming/web-dev" config-dir))

(load (expand-file-name "tools/treemacs" config-dir))
(load (expand-file-name "tools/centaur-tabs" config-dir))
(load (expand-file-name "tools/flycheck" config-dir))
(load (expand-file-name "tools/projectile" config-dir))
(load (expand-file-name "tools/vterm" config-dir))
(load (expand-file-name "tools/discord" config-dir))
(load (expand-file-name "tools/vc" config-dir))
(load (expand-file-name "tools/docker" config-dir))
(load (expand-file-name "tools/ligature" config-dir))
(load (expand-file-name "tools/terraform" config-dir))
(load (expand-file-name "tools/now-playing" config-dir))
(load (expand-file-name "tools/pdf" config-dir))

;; load hooks and subdirs

(add-to-list 'load-path (expand-file-name "hooks" config-dir))

;; load all hooks files in hooks root
(dolist (hook-file
         (directory-files (expand-file-name "hooks" config-dir) t "^[^.#].*\\.el$"))
  (load hook-file))

;; load lsp hooks
(let ((lsp-hooks-dir (expand-file-name "hooks/lsp" config-dir)))
  (when (file-directory-p lsp-hooks-dir)
    (add-to-list 'load-path lsp-hooks-dir)
    (dolist (file (directory-files lsp-hooks-dir t "^[^.#].*\\.el$"))
      (load file))))

;; load python hooks
(let ((python-hooks-dir (expand-file-name "hooks/python" config-dir)))
  (when (file-directory-p python-hooks-dir)
    (add-to-list 'load-path python-hooks-dir)
    (dolist (file (directory-files python-hooks-dir t "^[^.#].*\\.el$"))
      (load file))))

(load (expand-file-name "misc" config-dir))
(load (expand-file-name "aliases" config-dir))

(custom-set-variables
 '(custom-safe-themes
   '("8d3ef5ff6273f2a552152c7febc40eabca26bae05bd12bc85062e2dc224cde9a"
     default)))

(custom-set-faces
 '(default ((t (:background nil :height 120))))
 '(doom-modeline-buffer-file ((t (:foreground "#8B8FE2"))))
 '(doom-modeline-buffer-major-mode ((t (:foreground "#8B8FE2"))))
 '(doom-modeline-buffer-minor-mode ((t (:foreground "#8B8FE2"))))
 '(doom-modeline-buffer-modified ((t (:foreground "#8B8FE2"))))
 '(doom-modeline-error ((t (:foreground "#8B8FE2"))))
 '(doom-modeline-info ((t (:foreground "#8B8FE2"))))
 '(doom-modeline-lsp-success ((t (:foreground "#8B8FE2"))))
 '(doom-modeline-urgent ((t (:foreground "#8B8FE2"))))
 '(doom-modeline-warning ((t (:foreground "#8B8FE2"))))
 '(fill-column-indicator ((t (:foreground "#8B8FE2" :style dotted))))
 '(flycheck-error ((t (:underline (:color "#8B8FE2" :style line) :weight normal))))
 '(flycheck-info ((t (:underline (:color "#BAADFF" :style line) :weight normal))))
 '(flycheck-warning ((t (:underline (:color "#BAADFF" :style line) :weight normal))))
 '(font-lock-unused-variable-face ((t (:foreground "#9A9EE6" :weight bold))))
 '(line-number ((t (:foreground "#8B8FE2"))))
 '(line-number-current-line ((t (:foreground "#BAADFF" :weight bold))))
 '(treemacs-directory-face ((t (:foreground "#8B8FE2"))))
 '(treemacs-git-added-face ((t (:foreground "#8B8FE2" :weight bold))))
 '(treemacs-git-modified-face ((t (:foreground "#9A9EE6" :weight bold))))
 '(treemacs-gnit-untracked-face ((t (:foreground "#D4CCFF" :weight bold))))
 '(treemacs-nerd-icons-file-face ((t (:foreground "#8B8FE2")))))

(custom-set-faces
 '(default ((t (:background nil)))))

;;; init.el ends here
