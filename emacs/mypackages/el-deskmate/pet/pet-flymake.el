;;; pet-flymake.el --- Flymakeのエラーが直ったら反応する -*- lexical-binding: t; -*-

(require 'pet-core "pet/pet-core")

(declare-function flymake-diagnostics "flymake")
(declare-function flymake-diagnostic-type "flymake")
(declare-function flymake-running-backends "flymake")
(declare-function flymake-reporting-backends "flymake")
(defvar flymake-mode)

(defvar my/pet-flymake--timer nil)
(defvar my/pet-flymake--buffer nil)
(defvar my/pet-flymake--baseline nil)
(defvar my/pet-flymake--errors (make-hash-table :test #'eq :weakness 'key))

(defun my/pet-flymake--tick ()
  (let ((buffer (window-buffer (selected-window))))
    (unless (eq my/pet-flymake--buffer buffer)
      (setq my/pet-flymake--buffer buffer
            my/pet-flymake--baseline t))
    (with-current-buffer buffer
      (if (not (bound-and-true-p flymake-mode))
          (remhash buffer my/pet-flymake--errors)
        (when (cl-subsetp (flymake-running-backends) (flymake-reporting-backends))
          (let ((since (gethash buffer my/pet-flymake--errors))
                (now (float-time)))
            (if (cl-some (lambda (diagnostic)
                           (let ((type (flymake-diagnostic-type diagnostic)))
                             (or (eq type :error)
                                 (eq (get type 'flymake-category) 'flymake-error))))
                         (flymake-diagnostics))
                (unless since (puthash buffer now my/pet-flymake--errors))
              (when (and since (not my/pet-flymake--baseline) (>= (- now since) 10))
                (my/pet-react 'flymake 'happy "直った！"))
              (remhash buffer my/pet-flymake--errors)))
          (setq my/pet-flymake--baseline nil))))))

(defun my/pet-flymake--on ()
  (setq my/pet-flymake--timer (run-at-time 0.5 0.5 #'my/pet-flymake--tick)))

(defun my/pet-flymake--off ()
  (when my/pet-flymake--timer
    (cancel-timer my/pet-flymake--timer))
  (setq my/pet-flymake--timer nil
        my/pet-flymake--buffer nil
        my/pet-flymake--baseline nil)
  (clrhash my/pet-flymake--errors))

(my/pet-define-plugin 'flymake :on #'my/pet-flymake--on :off #'my/pet-flymake--off)

(provide 'pet-flymake)
