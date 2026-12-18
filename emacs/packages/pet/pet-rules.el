;;; pet-rules.el --- ジョブの値と通知ルールを照合する -*- lexical-binding: t; -*-

(require 'cl-lib)

(defvar my/pet-rules)

(cl-defstruct (my/pet--rule (:constructor my/pet--make-rule))
  name job key compare target duration action state say recover)

(defvar my/pet--rules-source nil)
(defvar my/pet--parsed-rules nil)
(defvar my/pet--rule-since (make-hash-table :test #'equal))
(defvar my/pet--rule-notifications (make-hash-table :test #'equal))
(defvar my/pet--rule-error-functions nil)
(defvar my/pet--rule-speech-functions nil)

(defun my/pet--rule-parse (row)
  (pcase row
    (`(,(and name (pred symbolp)) ,condition ,action . ,options)
     (pcase condition
       (`(,(and job (pred symbolp)) ,(and key (pred symbolp))
          ,compare ,(and target (pred numberp)) . ,duration-option)
        (unless (and name job key (memq compare '(>= > <= < = /=))
                     (memq action '(notify ignore)))
          (error "名前、比較、または動作が不正です"))
        (let ((duration
               (pcase duration-option
                 ('nil 0)
                 (`(:for ,(and seconds (pred numberp)))
                  (if (>= seconds 0) seconds (error ":for は0以上で指定してください")))
                 (_ (error ":for の書式が不正です"))))
              (state 'error) say recover seen)
          (unless (proper-list-p options)
            (error "オプションの書式が不正です"))
          (while options
            (let ((option (pop options))
                  (value (pop options)))
              (when (memq option seen)
                (error "オプション %s が重複しています" option))
              (push option seen)
              (pcase option
                (:state
                 (unless (memq value '(idle sleeping thinking working waiting success error happy))
                   (error ":state の指定が不正です"))
                 (setq state value))
                (:say
                 (unless (and (stringp value) (> (length value) 0)
                              (string-match-p "\\`\\(?:[^%]\\|%%\\|%s\\)*\\'" value))
                   (error ":say には %%s と %%%% が使えます"))
                 (setq say value))
                (:recover
                 (unless (and (stringp value) (> (length value) 0))
                   (error ":recover は空でない文字列で指定してください"))
                 (setq recover value))
                (_ (error "不明なオプション %S です" option)))))
          (my/pet--make-rule :name name :job job :key key :compare compare :target target
                             :duration duration :action action :state state
                             :say say :recover recover)))
       (_ (error "条件の書式が不正です"))))
    (_ (error "ルールの書式が不正です"))))

(defun my/pet--rules-reload ()
  (let ((source (bound-and-true-p my/pet-rules)))
    (unless (eq source my/pet--rules-source)
      (setq my/pet--rules-source source my/pet--parsed-rules nil)
      (if (proper-list-p source)
          (dolist (row source)
            (condition-case err
                (push (my/pet--rule-parse row) my/pet--parsed-rules)
              (error
               (run-hook-with-args 'my/pet--rule-error-functions row (error-message-string err)))))
        (run-hook-with-args 'my/pet--rule-error-functions source "ルール一覧の書式が不正です"))
      (setq my/pet--parsed-rules (nreverse my/pet--parsed-rules))
      (maphash (lambda (rule _)
                 (unless (member rule my/pet--parsed-rules) (remhash rule my/pet--rule-since)))
               my/pet--rule-since))))

(defun my/pet--rules-forget (&optional job)
  (if job
      (progn
        (maphash (lambda (rule _)
                   (when (eq job (my/pet--rule-job rule)) (remhash rule my/pet--rule-since)))
                 my/pet--rule-since)
        (maphash (lambda (key _)
                   (when (eq job (car key)) (remhash key my/pet--rule-notifications)))
                 my/pet--rule-notifications))
    (clrhash my/pet--rule-since)
    (clrhash my/pet--rule-notifications)))

(defun my/pet--rules-reset ()
  (setq my/pet--rules-source nil my/pet--parsed-rules nil)
  (my/pet--rules-forget))

(defun my/pet--rules-match-p (rule value now)
  (if (and (numberp value)
           (funcall (my/pet--rule-compare rule) value (my/pet--rule-target rule)))
      (let ((since (gethash rule my/pet--rule-since)))
        (unless since
          (setq since now)
          (puthash rule now my/pet--rule-since))
        (>= (- now since) (my/pet--rule-duration rule)))
    (remhash rule my/pet--rule-since)
    nil))

(defun my/pet--rule-format (template value)
  (replace-regexp-in-string "%[%s]"
                            (lambda (match) (if (equal match "%%") "%" (format "%s" value)))
                            template t t))

(defun my/pet--rules-transition (key rule value priority)
  (let ((previous (car (gethash key my/pet--rule-notifications))))
    (unless (equal previous rule)
      (let* ((transition (list rule))
             (source my/pet--rules-source)
             (text (if rule
                       (if-let* ((say (my/pet--rule-say rule)))
                           (my/pet--rule-format say value)
                         (format "%s: %s" (my/pet--rule-name rule) value))
                     (my/pet--rule-recover previous))))
        (puthash key transition my/pet--rule-notifications)
        (when text
          (run-hook-with-args
           'my/pet--rule-speech-functions priority (if rule (my/pet--rule-state rule) 'happy)
           text (lambda ()
                  (and (eq source (bound-and-true-p my/pet-rules))
                       (eq transition (gethash key my/pet--rule-notifications))))))))))

(defun my/pet--rules-evaluate (job values priority)
  (my/pet--rules-reload)
  (let ((now (float-time)) winners keys)
    (dolist (rule my/pet--parsed-rules)
      (when (eq job (my/pet--rule-job rule))
        (let ((key (my/pet--rule-key rule)))
          (cl-pushnew key keys)
          ;; 上の行が当たっていても、下の行の条件が続いた時間は記録する。
          (when (and (my/pet--rules-match-p rule (alist-get key values) now)
                     (not (assq key winners)))
            (push (cons key rule) winners)))))
    (maphash (lambda (key transition)
               (when (and (eq (car key) job) (car transition)) (cl-pushnew (cdr key) keys)))
             my/pet--rule-notifications)
    (dolist (key (nreverse keys))
      (let ((winner (alist-get key winners)))
        (my/pet--rules-transition (cons job key)
                                  (and winner (eq (my/pet--rule-action winner) 'notify) winner)
                                  (alist-get key values) priority)))))

(defun my/pet--rules-alerts ()
  (my/pet--rules-reload)
  (delete-dups
   (delq nil (mapcar (lambda (rule)
                       (when (equal rule (car (gethash (cons (my/pet--rule-job rule)
                                                            (my/pet--rule-key rule))
                                                      my/pet--rule-notifications)))
                         (my/pet--rule-name rule)))
                     my/pet--parsed-rules))))

(provide 'pet-rules)
