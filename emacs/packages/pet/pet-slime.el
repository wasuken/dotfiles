;;; pet-slime.el --- SLIMEのデバッガに反応する -*- lexical-binding: t; -*-

(require 'pet-core "pet/pet-core")

(defun my/pet-slime--debug ()
  (my/pet-react 'slime 'error "デバッガが開いた…" :cooldown 10))

(defun my/pet-slime--on ()
  (add-hook 'sldb-hook #'my/pet-slime--debug))

(defun my/pet-slime--off ()
  (remove-hook 'sldb-hook #'my/pet-slime--debug))

(my/pet-define-plugin 'slime :on #'my/pet-slime--on :off #'my/pet-slime--off)

(provide 'pet-slime)
