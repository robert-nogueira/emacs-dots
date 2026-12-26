;;; discord.el --- Elcord Configuration for Discord Rich Presence -*- lexical-binding: t -*-

;;; Code:

(use-package elcord
  :straight (elcord :type git :host github :repo "robert-nogueira/elcord-enhanced")
  :defer nil
  :config
  (setq elcord-switch-icons t)
  (setq elcord-refresh-rate 5)
  (setq elcord-buttons '(("github" . "https://github.com/robert-nogueira")))
  (setq elcord-idle-timer nil)
  (elcord-mode))


	(provide 'discord)
;;; discord.el ends here
