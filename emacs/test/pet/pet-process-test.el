;;; pet-process-test.el --- 子プロセス監視を検証する -*- lexical-binding: t; -*-

(require 'pet-test-support)
(require 'pet-process "pet/pet-process")
(require 'compile)
(require 'comint)

(defvar my/pet-test--children nil)
(define-derived-mode my/pet-test--compilation-mode compilation-mode "ペットテスト")

(defmacro my/pet-test--with-processes (&rest body)
  `(let ((my/pet-test--children nil))
     (unwind-protect (progn ,@body)
       (dolist (process my/pet-test--children)
         (when (process-live-p process) (delete-process process))))))

(defun my/pet-test--child (name seconds &optional status buffer)
  (let ((process (start-process name buffer shell-file-name shell-command-switch
                                (format "sleep %s; exit %d" seconds (or status 0)))))
    (push process my/pet-test--children)
    process))

(ert-deftest p-p1-long-process-reports-success-and-failure ()
  (my/pet-test--with-processes
   (my/pet-test--with '(process)
     (my/pet-test--child "job" 4)
     (my/pet-test--wait (lambda () (memq 'started (my/pet-test--kinds))))
     (should (equal (my/pet-test--kinds) '(started)))
     (my/pet-test--wait (lambda () (memq 'finished (my/pet-test--kinds))))
     (setq my/pet-test--events nil)
     (my/pet-test--child "job" 4 7)
     (my/pet-test--wait (lambda () (memq 'failed (my/pet-test--kinds))))
     (should (equal (my/pet-test--kinds) '(started failed))))))

(ert-deftest p-p2-short-process-is-silent ()
  (let ((my/pet-process-interval 4))
    (my/pet-test--with-processes
     (my/pet-test--with '(process)
       (my/pet-test--child "short" 2.7)
       (accept-process-output nil 4.2)
       (should-not my/pet-test--events)))))

(ert-deftest p-p3-catches-all-twenty-between-polls ()
  (let ((my/pet-process-interval 5.5))
    (my/pet-test--with-processes
     (my/pet-test--with '(process)
       (dotimes (_ 20)
         (my/pet-test--child "staggered" 4)
         (accept-process-output nil 0.04))
       (my/pet-test--wait (lambda () (= 40 (length my/pet-test--events))))
       (let ((ids (make-hash-table :test #'equal)))
         (dolist (event my/pet-test--events)
           (push (plist-get event :kind) (gethash (plist-get event :activity-id) ids)))
         (should (= 20 (hash-table-count ids)))
         (maphash (lambda (_ kinds) (should (equal kinds '(started finished)))) ids))))))

(ert-deftest p-p4-signal-only-cancels ()
  (let ((my/pet-process-min-seconds 0.1))
    (my/pet-test--with-processes
     (my/pet-test--with '(process)
       (let ((child (my/pet-test--child "signal" 2)))
         (my/pet-test--wait (lambda () my/pet-test--events))
         (signal-process child 'SIGKILL)
         (my/pet-test--wait (lambda () (memq 'cancelled (my/pet-test--kinds))))
         (should (equal (my/pet-test--kinds) '(started cancelled))))))))

(ert-deftest p-p5-query-flag-excludes-except-git ()
  (let ((my/pet-process-min-seconds 0.1))
    (my/pet-test--with-processes
     (my/pet-test--with '(process)
       (dolist (name '("background" "git"))
         (set-process-query-on-exit-flag (my/pet-test--child name 0.8) nil))
       (my/pet-test--wait (lambda () (cl-every (lambda (p) (not (process-live-p p)))
                                            my/pet-test--children)))
       (accept-process-output nil 0.6)
       (should (equal (my/pet-test--kinds) '(started finished)))))))

(ert-deftest p-p6-ignores-language-server-and-repl ()
  (let ((my/pet-process-min-seconds 0.1))
    (with-temp-buffer
      (comint-mode)
      (my/pet-test--with-processes
       (my/pet-test--with '(process)
         (my/pet-test--child "lsp-worker" 0.6)
         (my/pet-test--child "interactive" 0.6 0 (current-buffer))
         (accept-process-output nil 1.1)
         (should-not my/pet-test--events))))))

(ert-deftest p-p7-watches-async-shell-command ()
  (let ((my/pet-process-min-seconds 0.1)
        (buffer (generate-new-buffer " *pet async*")))
    (unwind-protect
        (my/pet-test--with '(process)
          (save-window-excursion
            (async-shell-command "sleep 0.7" buffer)
            (my/pet-test--wait (lambda () (memq 'finished (my/pet-test--kinds))))
            (should (equal (my/pet-test--kinds) '(started finished)))))
      (kill-buffer buffer))))

(ert-deftest p-p8-ignores-compilation-derived-modes ()
  (let ((my/pet-process-min-seconds 0.1))
    (with-temp-buffer
      (my/pet-test--compilation-mode)
      (my/pet-test--with-processes
       (my/pet-test--with '(process)
         (my/pet-test--child "compile-job" 0.6 0 (current-buffer))
         (accept-process-output nil 1.1)
         (should-not my/pet-test--events))))))

(ert-deftest p-p9-ignores-already-running-processes ()
  (let ((my/pet-process-min-seconds 0.1))
    (my/pet-test--with-processes
     (my/pet-test--child "already-running" 0.6)
     (my/pet-test--with '(process)
       (accept-process-output nil 1.1)
       (should-not my/pet-test--events)))))

(ert-deftest p-p10-keeps-working-until-last-process-finishes ()
  (let ((my/pet-process-min-seconds 0.1)
        (my/pet-process-interval 0.05))
    (my/pet-test--with-processes
     (my/pet-test--with '(process)
       (let ((first (my/pet-test--child "first" 0.45 1))
             (last (my/pet-test--child "last" 0.9)))
         (my/pet-test--wait (lambda () (not (process-live-p first))))
         (accept-process-output nil 0.1)
         (should (process-live-p last))
         (should (equal (my/pet-test--kinds) '(started started)))
         (my/pet-test--wait (lambda () (memq 'failed (my/pet-test--kinds))))
         (should-not (process-live-p last))
         (should (equal (my/pet-test--kinds) '(started started finished failed))))))))
