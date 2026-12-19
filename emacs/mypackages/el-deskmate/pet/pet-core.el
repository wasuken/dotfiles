;;; pet-core.el --- ペットのプラグインと共通処理 -*- lexical-binding: t; -*-

(require 'cl-lib)

(declare-function my/pet--top-sync "pet/pet-top")
(declare-function elpet-snapshot "elpet-state")
(declare-function elpet-register-source "elpet-events")
(declare-function elpet-unregister-source "elpet-events")
(declare-function elpet-emit "elpet-events")
(defvar elpet-mode)

(defgroup my/pet nil
  "ペットのプラグイン。"
  :group 'applications)

(require 'pet-speech "pet/pet-speech")
(require 'pet-watchdog "pet/pet-watchdog")

(defcustom my/pet-plugins '(process ghostel slime flymake git idle jobs desk)
  "ペットをオンにしたときに使うプラグインの一覧。"
  :type '(repeat symbol))

(defvar my/pet--plugins (make-hash-table :test #'eq))
(defvar my/pet--active nil)
(defvar my/pet--running nil)

(cl-defun my/pet-define-plugin (name &key on off)
  "NAMEの起動関数ONと停止関数OFFを登録する。どちらも引数は取らない。"
  (puthash name (cons on off) my/pet--plugins))

(defun my/pet--call (name function)
  (condition-case err
      (progn (when function (funcall function)) t)
    (error
     (if my/pet--watchdog-starting
         (my/pet--watchdog-problem (format "プラグイン %s" name) (error-message-string err))
       (message "ペットのプラグイン %s: %s" name (error-message-string err)))
     nil)))

(defun my/pet--sync ()
  (cond
   ((and (bound-and-true-p elpet-mode) (not my/pet--running))
    (setq my/pet--running t my/pet--speech-history nil)
    (let ((my/pet--watchdog-starting t))
      (dolist (name (delete-dups (copy-sequence my/pet-plugins)))
        (when-let* ((plugin (gethash name my/pet--plugins)))
          (if (my/pet--call name (car plugin))
              (push (cons name (cdr plugin)) my/pet--active)
            (my/pet--call name (cdr plugin))))))
    (my/pet--watchdog-startup-complete)
    (when (fboundp 'my/pet--top-sync)
      (my/pet--top-sync t)))
   ((and my/pet--running (not (bound-and-true-p elpet-mode)))
    (setq my/pet--running nil)
    (dolist (plugin my/pet--active)
      (my/pet--call (car plugin) (cdr plugin)))
    (setq my/pet--active nil)
    (my/pet--speech-off)
    (when (fboundp 'my/pet--top-sync)
      (my/pet--top-sync nil)))))

(defun my/pet-sync-plugins ()
  (when (and (bound-and-true-p elpet-mode) (not my/pet--running))
    (let ((my/pet--watchdog-starting t))
      (dolist (name (delete-dups (copy-sequence my/pet-plugins)))
        (unless (gethash name my/pet--plugins)
          (condition-case err
              (let ((feature (format "pet-%s" name)))
                (require (intern feature) (concat "pet/" feature))
                (unless (gethash name my/pet--plugins)
                  (error "登録されていません")))
            (error
             (remhash name my/pet--plugins)
             (my/pet--watchdog-problem (format "プラグイン %s" name)
                                       (error-message-string err))))))))
  (my/pet--sync))

(cl-defstruct (my/pet--source (:constructor my/pet--make-source))
  id epoch (sequence 0))

(defun my/pet-open-source (id)
  (my/pet--make-source :id id :epoch (elpet-register-source id)))

(defun my/pet-close-source (source)
  (when source
    (elpet-unregister-source (my/pet--source-id source))))

(defun my/pet-emit-source (source kind activity)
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
