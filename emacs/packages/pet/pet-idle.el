;;; pet-idle.el --- 久しぶりの入力に反応する -*- lexical-binding: t; -*-

(require 'pet-core "pet/pet-core")

(defvar my/pet-idle--timer nil)
(defvar my/pet-idle--away nil)

(defun my/pet-idle--mark-away ()
  (setq my/pet-idle--away t))

(defun my/pet-idle--return ()
  (when my/pet-idle--away
    (setq my/pet-idle--away nil)
    (my/pet-react 'idle 'happy "おかえり")))

(defun my/pet-idle--on ()
  (setq my/pet-idle--timer (run-with-idle-timer 600 t #'my/pet-idle--mark-away))
  (add-hook 'pre-command-hook #'my/pet-idle--return))

(defun my/pet-idle--off ()
  (remove-hook 'pre-command-hook #'my/pet-idle--return)
  (when my/pet-idle--timer
    (cancel-timer my/pet-idle--timer))
  (setq my/pet-idle--timer nil
        my/pet-idle--away nil))

(my/pet-define-plugin 'idle :on #'my/pet-idle--on :off #'my/pet-idle--off)

(provide 'pet-idle)
