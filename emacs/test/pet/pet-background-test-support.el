;;; pet-background-test-support.el --- バックグラウンド処理の仮想時計 -*- lexical-binding: t; -*-

(require 'pet-test-support)

(defvar my/pet-bg-test--now nil)
(defvar my/pet-bg-test--timers nil)

(defun my/pet-bg-test--advance (seconds)
  (let ((target (+ my/pet-bg-test--now seconds))
        next)
    (while (progn
             (setq my/pet-bg-test--timers (cl-stable-sort my/pet-bg-test--timers #'< :key #'car)
                   next (car my/pet-bg-test--timers))
             (and next (<= (car next) target)))
      (pcase-let ((`(,time ,repeat ,function . ,args) next))
        (setq my/pet-bg-test--now time)
        (if repeat
            (setcar next (+ time repeat))
          (setq my/pet-bg-test--timers (delq next my/pet-bg-test--timers)))
        (apply function args)))
    (setq my/pet-bg-test--now target)))

(defmacro my/pet-bg-test--with-clock (&rest body)
  `(let ((my/pet-bg-test--now 1000)
         (my/pet-bg-test--timers nil)
         (real-time (symbol-function 'float-time)))
     (cl-letf (((symbol-function 'float-time)
                (lambda (&optional time)
                  (if time (funcall real-time time) my/pet-bg-test--now)))
               ((symbol-function 'run-at-time)
                (lambda (delay repeat function &rest args)
                  (let ((timer (cl-list* (+ my/pet-bg-test--now delay) repeat function args)))
                    (setq my/pet-bg-test--timers (append my/pet-bg-test--timers (list timer)))
                    timer)))
               ((symbol-function 'cancel-timer)
                (lambda (timer)
                  (setq my/pet-bg-test--timers (delq timer my/pet-bg-test--timers)))))
       ,@body)))

(defmacro my/pet-bg-test--with-definitions (&rest body)
  `(let ((my/pet--job-definitions (make-hash-table :test #'eq))
         (my/pet--job-result-functions nil))
     ,@body))

(defmacro my/pet-bg-test--with-input (&rest body)
  `(let ((idle 2) pending-input)
     (cl-letf (((symbol-function 'current-idle-time) (lambda () idle))
               ((symbol-function 'input-pending-p) (lambda (&rest _) pending-input)))
       ,@body)))

(provide 'pet-background-test-support)
