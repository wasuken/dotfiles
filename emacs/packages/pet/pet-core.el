;;; pet-core.el --- ペットのプラグインと共通処理 -*- lexical-binding: t; -*-

(require 'cl-lib)

(declare-function elpet-snapshot "elpet-state")
(declare-function elpet-register-source "elpet-events")
(declare-function elpet-unregister-source "elpet-events")
(declare-function elpet-emit "elpet-events")
(declare-function elpet-set-state "elpet")
(declare-function elpet-say "elpet-state")
(defvar elpet-mode)

(defgroup my/pet nil
  "ペットのプラグイン。"
  :group 'applications)

(defcustom my/pet-plugins '(process ghostel slime flymake git idle)
  "ペットをオンにしたときに使うプラグインの一覧。"
  :type '(repeat symbol))

(defvar my/pet--plugins (make-hash-table :test #'eq))
(defvar my/pet--active nil)
(defvar my/pet--running nil)
(defvar my/pet--reactions nil)
(defvar my/pet--reaction-timer nil)
(defvar my/pet--last-reaction (make-hash-table :test #'equal))

(cl-defun my/pet-define-plugin (name &key on off)
  "NAMEの起動関数ONと停止関数OFFを登録する。どちらも引数は取らない。"
  (puthash name (cons on off) my/pet--plugins))

(defun my/pet--call (name function)
  (condition-case err
      (progn (funcall function) t)
    (error (message "ペットのプラグイン %s: %s" name (error-message-string err))
           nil)))

(defun my/pet--sync ()
  (cond
   ((and (bound-and-true-p elpet-mode) (not my/pet--running))
    (setq my/pet--running t)
    (dolist (name (delete-dups (copy-sequence my/pet-plugins)))
      (when-let* ((plugin (gethash name my/pet--plugins)))
        (if (my/pet--call name (car plugin))
            (push (cons name (cdr plugin)) my/pet--active)
          (my/pet--call name (cdr plugin))))))
   ((and my/pet--running (not (bound-and-true-p elpet-mode)))
    (setq my/pet--running nil)
    (dolist (plugin my/pet--active)
      (my/pet--call (car plugin) (cdr plugin)))
    (setq my/pet--active nil
          my/pet--reactions nil)
    (when my/pet--reaction-timer
      (cancel-timer my/pet--reaction-timer)
      (setq my/pet--reaction-timer nil)))))

(defun my/pet--on-cooldown-p (key cooldown now)
  (let ((last (gethash key my/pet--last-reaction)))
    (and last (> cooldown 0) (< (- now last) cooldown))))

(defun my/pet--flush-reactions ()
  (let* ((now (float-time))
         (idle (current-idle-time))
         (ready (and idle (>= (float-time idle) 1.5) (not (input-pending-p)))))
    (setq my/pet--reactions
          (cl-delete-if
           (lambda (reaction)
             (pcase-let ((`(,key ,state ,text ,cooldown ,queued) reaction))
               (cond
                ((>= (- now queued) 60) t)
                ((my/pet--on-cooldown-p key cooldown now) t)
                (ready
                 (elpet-set-state state)
                 (elpet-say text)
                 (puthash key now my/pet--last-reaction)
                 t))))
           my/pet--reactions))
    (unless my/pet--reactions
      (when my/pet--reaction-timer
        (cancel-timer my/pet--reaction-timer)
        (setq my/pet--reaction-timer nil)))))

(cl-defun my/pet-react (key state text &key (cooldown 300))
  "入力が落ち着いたらSTATEとTEXTを出す。KEYごとにCOOLDOWN秒あける。"
  (when (and my/pet--running (bound-and-true-p elpet-mode))
    (let ((now (float-time)))
      (unless (or (my/pet--on-cooldown-p key cooldown now)
                  (and (> cooldown 0)
                       (assoc key my/pet--reactions)))
        (setq my/pet--reactions
              (nconc my/pet--reactions (list (list key state text cooldown now))))
        (unless my/pet--reaction-timer
          (setq my/pet--reaction-timer
                (run-at-time 0 0.2 #'my/pet--flush-reactions)))))))

(cl-defstruct (my/pet--source (:constructor my/pet--make-source))
  id epoch (sequence 0))

(defun my/pet--open-source (id)
  (my/pet--make-source :id id :epoch (elpet-register-source id)))

(defun my/pet--close-source (source)
  (when source
    (elpet-unregister-source (my/pet--source-id source))))

(defun my/pet--emit (source kind activity)
  (let ((sequence (cl-incf (my/pet--source-sequence source))))
    (elpet-emit (list :schema-version 1
                     :pet-id (plist-get (elpet-snapshot) :id)
                     :source-id (my/pet--source-id source)
                     :source-epoch (my/pet--source-epoch source)
                     :sequence sequence
                     :event-id (number-to-string sequence)
                     :activity-id activity
                     :kind kind))))

(provide 'pet-core)
