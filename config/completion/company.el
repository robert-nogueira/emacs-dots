;;; company.el --- Configuration for Auto Complete -*- lexical-binding: t -*-
;;; Commentary:
;; This file configures the Auto Complete package, which provides
;; intelligent completion suggestions and customizes the appearance of completion candidates.

;;; Code:

(use-package company
  :ensure t
  :defer nil
  :config
  (setq company-require-match nil)
  (setq ispell-program-name "hunspell")
  (setq company-ispell-dictionary "/usr/share/hunspell/en_US.dic")
  (setq ispell-alternate-dictionary "/usr/share/hunspell/en_US.dic")
  (setq company-backends '((company-capf company-dabbrev company-files company-keywords company-ispell)))

  (global-company-mode 1)
  (setq company-idle-delay 0)
  (setq company-tooltip-animate t)
  (setq company-preview-if-just-one-frontend t)
  (setq company-minimum-prefix-length 1)
  (setq company-selection-wrap-around t)
  (setq company-tooltip-align-annotations t))


(add-hook 'python-mode-hook 'company-mode)

(global-set-key (kbd "s-SPC") 'company-complete)

(setq pos-tip-foreground-color "#8B8FE2"
      pos-tip-background-color "#121324")

(define-key company-active-map [escape] 'company-abort)

(provide 'company)
;;; company.el ends here
