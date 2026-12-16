;;; custom-post.el -*- lexical-binding: t; -*-
(keyboard-translate ?\C-h ?\C-?)

(global-set-key (kbd "C->") (lambda () (interactive) (other-window 1)))
(global-set-key (kbd "C-<") (lambda () (interactive) (other-window -1)))

(defun my/open-cheatsheet ()
  (interactive)
  (find-file-read-only "~/cen-cs.md"))
(global-set-key (kbd "<f7>") #'my/open-cheatsheet)

;;; Code:
(load (locate-user-emacs-file "custom-local.el") t)
