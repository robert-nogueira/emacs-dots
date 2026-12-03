;;; pdf.el --- PDF viewing with pdf-tools  -*- lexical-binding: t; -*-

;;; Code:

(use-package pdf-tools
  :ensure t
  :mode ("\\.pdf\\'" . pdf-view-mode)
  :hook (pdf-view-mode . (lambda () (display-line-numbers-mode -1)))
  :config
  (pdf-tools-install :no-query))

(provide 'pdf)
;;; pdf.el ends here
