;;; pet-watchdog.el --- ペットのジョブとプラグインの異常を見張る -*- lexical-binding: t; -*-

(require 'cl-lib)

(declare-function my/pet--speech-enqueue "pet/pet-speech")
(declare-function my/pet--jobs-halt "pet/pet-jobs")
(declare-function my/pet--quarantine-job "pet/pet-jobs")

(defvar my/pet--jobs-mode)
(defvar my/pet--watchdog-starting nil)
(defvar my/pet--watchdog-startup-errors nil)
(defvar my/pet--watchdog-failure-times nil)
(defvar my/pet--watchdog-job-failures (make-hash-table :test #'eq))

(defun my/pet--watchdog-problem (subject reason)
  (let ((text (format "%s: %s" subject reason)))
    (message "ペットの%s" text)
    (if my/pet--watchdog-starting
        (push text my/pet--watchdog-startup-errors)
      (my/pet--speech-enqueue 10 'error text))))

(defun my/pet--watchdog-startup-complete ()
  (when my/pet--watchdog-startup-errors
    (let ((errors (nreverse my/pet--watchdog-startup-errors)))
      (setq my/pet--watchdog-startup-errors nil)
      (my/pet--speech-enqueue 10 'error
                              (concat "起動時の問題\n" (mapconcat #'identity errors "\n"))))))

(defun my/pet--watchdog-reset ()
  (setq my/pet--watchdog-failure-times nil
        my/pet--watchdog-job-failures (make-hash-table :test #'eq)))

(defun my/pet--watchdog-halt (reason)
  (my/pet--jobs-halt 'alert reason)
  (let ((failures my/pet--watchdog-job-failures))
    (my/pet--speech-enqueue
     10 'error (format "全ジョブ停止: %s" reason)
     (lambda ()
       (and (eq my/pet--jobs-mode 'alert) (eq failures my/pet--watchdog-job-failures))))))

(defun my/pet--watchdog-backlog (count)
  (when (> count 20)
    (my/pet--watchdog-halt "待ちが20件を超えました")))

(defun my/pet--watchdog-result (name reason)
  (if (not reason)
      (when-let* ((counts (gethash name my/pet--watchdog-job-failures)))
        (setcdr counts 0))
    (let* ((now (float-time))
           (counts (or (gethash name my/pet--watchdog-job-failures)
                       (puthash name (cons 0 0) my/pet--watchdog-job-failures))))
      (cl-incf (car counts))
      (cl-incf (cdr counts))
      (setq my/pet--watchdog-failure-times
            (cons now (cl-delete-if (lambda (time) (> (- now time) 600))
                                    my/pet--watchdog-failure-times)))
      (cond
       ((>= (length my/pet--watchdog-failure-times) 10)
        (my/pet--watchdog-halt "10分間で10回失敗しました"))
       ((>= (cdr counts) 3)
        (let ((failure-table my/pet--watchdog-job-failures)
              (detail (format "3回連続で失敗: %s" reason)))
          (my/pet--quarantine-job name detail)
          (my/pet--speech-enqueue
           9 'error (format "%s を停止: %s" name detail)
           (lambda () (eq failure-table my/pet--watchdog-job-failures)))))))))

(provide 'pet-watchdog)
