;;; docker.el --- Simple Docker integration -*- lexical-binding: t -*-

;;; Code:

(use-package docker
  :ensure t
  :bind ("C-c d" . docker))

(use-package dockerfile-mode
  :ensure t)

(provide 'docker)
;;; docker.el ends here
