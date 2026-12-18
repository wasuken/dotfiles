;;; pet-reactions-test.el --- 短い反応のプラグインを検証する -*- lexical-binding: t; -*-

(require 'pet-test-support)
(require 'pet-slime "pet/pet-slime")
(require 'pet-flymake "pet/pet-flymake")
(require 'pet-git "pet/pet-git")
(require 'pet-idle "pet/pet-idle")
(require 'flymake)

(defvar sldb-hook nil)
(defvar git-commit-post-finish-hook nil)
(defvar magit-post-commit-hook nil)
(defvar my/pet-test--now nil)
(defvar-local my/pet-test--flymake-reports nil)

(defmacro my/pet-test--with-clock (&rest body)
  `(let ((my/pet-test--now 1000)
         (real-time (symbol-function 'float-time)))
     (cl-letf (((symbol-function 'float-time)
                (lambda (&optional time)
                  (if time (funcall real-time time) my/pet-test--now)))
               ((symbol-function 'current-idle-time) (lambda () (seconds-to-time 2))))
       ,@body)))

(defun my/pet-test--drain ()
  (accept-process-output nil 0.25))

(ert-deftest p-s1-slime-debugger-reacts-with-error ()
  (my/pet-test--with-clock
   (my/pet-test--with '(slime)
     (run-hooks 'sldb-hook)
     (my/pet-test--wait (lambda () my/pet-test--speech))
     (should (equal my/pet-test--states '(error))))))

(ert-deftest p-s2-nested-debugger-is-suppressed-for-ten-seconds ()
  (my/pet-test--with-clock
   (my/pet-test--with '(slime)
     (run-hooks 'sldb-hook)
     (my/pet-test--drain)
     (setq my/pet-test--now 1009)
     (run-hooks 'sldb-hook)
     (my/pet-test--drain)
     (should (equal my/pet-test--states '(error)))
     (setq my/pet-test--now 1010)
     (run-hooks 'sldb-hook)
     (my/pet-test--drain)
     (should (equal my/pet-test--states '(error error))))))

(defun my/pet-test--flymake-first (report &rest _)
  (setf (alist-get 'first my/pet-test--flymake-reports) report))

(defun my/pet-test--flymake-second (report &rest _)
  (setf (alist-get 'second my/pet-test--flymake-reports) report))

(defun my/pet-test--flymake-setup (buffer)
  (switch-to-buffer buffer)
  (insert "診断対象\n")
  (setq-local flymake-diagnostic-functions
              '(my/pet-test--flymake-first my/pet-test--flymake-second))
  (let ((flymake-start-on-flymake-mode nil))
    (flymake-mode 1))
  (flymake-start nil t))

(defun my/pet-test--flymake-report (backend type)
  (funcall (alist-get backend my/pet-test--flymake-reports)
           (when type
             (list (flymake-make-diagnostic (current-buffer) 1 2 type "テスト診断")))))

(defmacro my/pet-test--with-flymake (&rest body)
  `(let ((buffer (generate-new-buffer " *pet diagnostics*")))
     (unwind-protect
         (save-window-excursion
           (my/pet-test--with-clock
            (my/pet-test--with '(flymake)
              (my/pet-test--flymake-setup buffer)
              ,@body)))
       (kill-buffer buffer))))

(defun my/pet-test--flymake-round (first &optional second)
  (flymake-start nil t)
  (my/pet-test--flymake-report 'first first)
  (my/pet-test--flymake-report 'second second)
  (my/pet-flymake--tick)
  (my/pet-test--drain))

(ert-deftest p-f1-celebrates-when-selected-buffer-is-fixed ()
  (cl-letf (((symbol-function 'my/pet-test--drain) #'my/pet--flush-reactions))
    (my/pet-test--with-flymake
     (my/pet-test--flymake-round :error :error)
     (setq my/pet-test--now 1010)
     (my/pet-test--flymake-round nil :error)
     (should-not my/pet-test--speech)
     (my/pet-test--flymake-round nil :warning)
     (should (equal my/pet-test--speech '("直った！")))
     (should (equal my/pet-test--states '(happy))))))

(ert-deftest p-f2-ignores-errors-that-last-less-than-ten-seconds ()
  (my/pet-test--with-flymake
   (my/pet-test--flymake-round :error)
   (setq my/pet-test--now 1009.9)
   (my/pet-test--flymake-round nil)
   (should-not my/pet-test--speech)))

(ert-deftest p-f3-warning-changes-are-silent ()
  (my/pet-test--with-flymake
   (my/pet-test--flymake-round :warning)
   (setq my/pet-test--now 1020)
   (my/pet-test--flymake-round nil)
   (should-not my/pet-test--speech)))

(ert-deftest p-f4-changing-buffers-is-silent ()
  (let ((other (generate-new-buffer " *pet other diagnostics*")))
    (unwind-protect
        (my/pet-test--with-flymake
         (my/pet-test--flymake-round :error)
         (setq my/pet-test--now 1020)
         (my/pet-test--flymake-setup other)
         (my/pet-test--flymake-round nil)
         (with-current-buffer buffer
           (flymake-start nil t)
           (my/pet-test--flymake-report 'first nil)
           (my/pet-test--flymake-report 'second nil))
         (switch-to-buffer buffer)
         (my/pet-flymake--tick)
         (my/pet-test--drain)
         (should-not my/pet-test--speech))
      (kill-buffer other))))

(ert-deftest p-f5-waits-for-all-backend-reports ()
  (cl-letf (((symbol-function 'my/pet-test--drain) #'my/pet--flush-reactions))
    (my/pet-test--with-flymake
     (my/pet-test--flymake-round :error)
     (setq my/pet-test--now 1020)
     (flymake-start nil t)
     (my/pet-test--flymake-report 'first nil)
     (my/pet-flymake--tick)
     (my/pet-test--drain)
     (should-not my/pet-test--speech)
     (my/pet-test--flymake-report 'second nil)
     (my/pet-flymake--tick)
     (my/pet-test--drain)
     (should (equal my/pet-test--speech '("直った！"))))))

(ert-deftest p-f6-new-errors-are-silent ()
  (my/pet-test--with-flymake
   (my/pet-test--flymake-round nil)
   (setq my/pet-test--now 1020)
   (my/pet-test--flymake-round :error)
   (should-not my/pet-test--speech)))

(defmacro my/pet-test--with-git (&rest body)
  `(let ((head "111"))
     (cl-letf (((symbol-function 'magit-gitdir) (lambda () "/test/.git/"))
               ((symbol-function 'magit-rev-parse)
                (lambda (ref) (should (equal ref "HEAD")) head)))
       (my/pet-test--with-clock (my/pet-test--with '(git) ,@body)))))

(ert-deftest p-t1-celebrates-both-magit-commit-paths ()
  (my/pet-test--with-git
   (run-hooks 'git-commit-post-finish-hook)
   (setq head "222")
   (run-hooks 'magit-post-commit-hook)
   (my/pet-test--drain)
   (should (equal my/pet-test--speech '("えらい" "えらい")))
   (should (equal my/pet-test--states '(happy happy)))))

(ert-deftest p-t2-repeated-commit-notifications-react-once ()
  (my/pet-test--with-git
   (run-hooks 'git-commit-post-finish-hook)
   (run-hooks 'magit-post-commit-hook)
   (my/pet-test--drain)
   (run-hooks 'magit-post-commit-hook)
   (my/pet-test--drain)
   (should (equal my/pet-test--speech '("えらい")))))

(defmacro my/pet-test--with-idle (&rest body)
  `(let (idle-delay idle-callback)
     ;; バッチには入力待ちがないので、待機時間に達したタイマー通知を再現する。
     (cl-letf (((symbol-function 'run-with-idle-timer)
                (lambda (seconds _repeat callback &rest _)
                  (setq idle-delay seconds idle-callback callback)
                  (timer-create))))
       (my/pet-test--with-clock (my/pet-test--with '(idle) ,@body)))))

(defun my/pet-test--resume (seconds delay callback)
  (when (>= seconds delay)
    (funcall callback))
  (run-hooks 'pre-command-hook)
  (my/pet-test--drain))

(ert-deftest p-i1-greets-after-ten-idle-minutes ()
  (my/pet-test--with-idle
   (my/pet-test--resume 600 idle-delay idle-callback)
   (run-hooks 'pre-command-hook)
   (my/pet-test--drain)
   (should (equal my/pet-test--speech '("おかえり")))))

(ert-deftest p-i2-does-not-greet-before-ten-minutes ()
  (my/pet-test--with-idle
   (my/pet-test--resume 599.9 idle-delay idle-callback)
   (should-not my/pet-test--speech)))
