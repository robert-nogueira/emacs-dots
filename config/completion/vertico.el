;;; vertico.el --- Configuration for Vertico -*- lexical-binding: t -*-
;;; Commentary:
;; This file configures the Vertico package, which enhances the completion experience
;; by providing a better interface for selection.

;;; Code:

(use-package vertico
  :ensure t
  :init
  (vertico-mode))

(provide 'vertico)
;;; vertico.el ends here
