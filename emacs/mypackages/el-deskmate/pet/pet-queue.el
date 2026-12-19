;;; pet-queue.el --- ペットの仕事を一つずつ実行する -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'warnings)

(defvar my/pet--priority-warnings (make-hash-table :test #'equal))

(defun my/pet--priority (kind name priority)
  (unless (integerp priority)
    (error "ペットの優先度は整数で指定してください: %S" priority))
  (let ((adjusted (max 0 (min 9 priority)))
        (key (cons kind name)))
    (unless (or (= priority adjusted) (gethash key my/pet--priority-warnings))
      (puthash key t my/pet--priority-warnings)
      (display-warning 'my/pet
                       (format "%s %s の優先度を %d から %d に変更しました"
                               kind name priority adjusted)))
    adjusted))

(cl-defstruct (my/pet--entry (:constructor my/pet--make-entry))
  name priority queued run)

(cl-defstruct (my/pet--queue (:constructor my/pet--make-queue))
  waiting current dispatch idle-timer
  (skipped (make-hash-table :test #'eq)))

(defun my/pet--queue-run-next (queue)
  (setf (my/pet--queue-dispatch queue) nil)
  (unless (my/pet--queue-current queue)
    (when-let* ((entry (pop (my/pet--queue-waiting queue))))
      (setf (my/pet--queue-current queue) entry)
      (funcall (my/pet--entry-run entry) entry))))

(defun my/pet--queue-wake (queue)
  (when (and (my/pet--queue-waiting queue)
             (not (or (my/pet--queue-current queue)
                      (my/pet--queue-dispatch queue))))
    (setf (my/pet--queue-dispatch queue)
          (run-at-time 0 nil #'my/pet--queue-run-next queue))))

(defun my/pet--queue-add (queue name priority run)
  (if (or (eq name (and (my/pet--queue-current queue)
                       (my/pet--entry-name (my/pet--queue-current queue))))
          (cl-find name (my/pet--queue-waiting queue) :key #'my/pet--entry-name))
      (cl-incf (gethash name (my/pet--queue-skipped queue) 0))
    (let ((entry (my/pet--make-entry :name name :priority priority
                                     :queued (float-time) :run run)))
      (setf (my/pet--queue-waiting queue)
            (cl-stable-sort (append (my/pet--queue-waiting queue) (list entry))
                            #'> :key #'my/pet--entry-priority))
      (my/pet--queue-wake queue)
      entry)))

(defun my/pet--queue-finish (queue entry)
  (when (eq entry (my/pet--queue-current queue))
    (setf (my/pet--queue-current queue) nil)
    (my/pet--queue-wake queue)))

(defun my/pet--queue-start-idle (queue run)
  (unless (my/pet--queue-idle-timer queue)
    (setf (my/pet--queue-idle-timer queue)
          (run-at-time 60 60 #'my/pet--queue-add queue 'idle 0 run))))

(defun my/pet--queue-clear (queue)
  (dolist (timer (list (my/pet--queue-dispatch queue) (my/pet--queue-idle-timer queue)))
    (when timer (cancel-timer timer)))
  (setf (my/pet--queue-waiting queue) nil
        (my/pet--queue-current queue) nil
        (my/pet--queue-dispatch queue) nil
        (my/pet--queue-idle-timer queue) nil))

(provide 'pet-queue)
