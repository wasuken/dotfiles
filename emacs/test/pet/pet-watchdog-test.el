;;; pet-watchdog-test.el --- 異常検知と停止・再開を検証する -*- lexical-binding: t; -*-

(require 'pet-background-test-support)
(require 'pet-jobs "pet/pet-jobs")
(require 'pet-process "pet/pet-process")
(require 'pet-ghostel "pet/pet-ghostel")
(require 'pet-slime "pet/pet-slime")
(require 'pet-flymake "pet/pet-flymake")
(require 'pet-git "pet/pet-git")
(require 'pet-idle "pet/pet-idle")

(defvar my/pet-jobs nil)
(defvar my/pet-rules nil)

(ert-deftest p-w1-startup-failures-are-batched-and-other-jobs-run ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-input
    (my/pet-bg-test--with-definitions
     (let* ((dir (make-temp-file "pet-watchdog-test-" t))
            (user-emacs-directory dir)
            (my/pet--bundled-jobs-directory (expand-file-name "bundled/" dir))
            (load-path (cons dir load-path))
            (my/pet-jobs '(broken-job good))
            (my/pet-rules '((bad-rule (good n >= 1) notify :priority 2))))
       (unwind-protect
           (progn
             (make-directory (expand-file-name "pet" dir))
             (with-temp-file (expand-file-name "pet/pet-broken-plugin.el" dir)
               (insert ";;; -*- lexical-binding: t; -*-\n(error \"プラグイン故障\")\n"))
             (make-directory (locate-user-emacs-file "pet/jobs/") t)
             (with-temp-file (locate-user-emacs-file "pet/jobs/pet-job-broken-job.el")
               (insert ";;; -*- lexical-binding: t; -*-\n(error \"ジョブ故障\")\n"))
             (my/pet-define-job 'good :every 1 :delay 0
                                :run (lambda (done) (funcall done '((n . 1)))))
             (my/pet-test--with nil
               (my/pet-test--mode nil)
               (setq elpet-mode-hook '(my/pet--sync-plugins)
                     my/pet-plugins '(broken-plugin jobs))
               (my/pet-test--mode t)
               (my/pet-bg-test--advance 10)
               (should (equal (plist-get (my/pet-status) :values) '((good (n . 1)))))
               (should (= 1 (length my/pet-test--speech)))
               (dolist (item '("broken-plugin" "broken-job" "bad-rule"))
                 (should (string-search item (car my/pet-test--speech))))
               (should (= 10 (nth 1 (car my/pet--speech-history))))
               (my/pet-test--mode t)
               (my/pet-bg-test--advance 1)
               (should (= 1 (length my/pet-test--speech)))))
         (delete-directory dir t)))))))

(ert-deftest p-w2-ten-failures-across-jobs-halt-everything ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-input
    (my/pet-bg-test--with-definitions
     (let ((my/pet-jobs '(a b c d e))
           (failures 0))
       (dolist (name my/pet-jobs)
         (my/pet-define-job name :every 10 :delay 0
                            :run (lambda (done) (cl-incf failures) (funcall done nil "故障"))))
       (my/pet-test--with '(jobs)
         (my/pet-bg-test--advance 9)
         (should (eq (plist-get (my/pet-status) :mode) 'ok))
         (my/pet-bg-test--advance 1)
         (should (eq (plist-get (my/pet-status) :mode) 'alert))
         (my/pet-bg-test--advance 800)
         (should (= failures 10))
         (should (= 1 (length my/pet-test--speech)))
         (should (= 10 (nth 1 (car my/pet--speech-history))))))))))

(ert-deftest p-w2-failures-older-than-ten-minutes-do-not-count ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-definitions
    (let ((my/pet-jobs '(a b c d e f g h i))
          (failures 0))
      (dolist (name my/pet-jobs)
        (my/pet-define-job name :every 601 :delay 0
                           :run (lambda (done) (cl-incf failures) (funcall done nil "故障"))))
      (my/pet-test--with '(jobs)
        (my/pet-bg-test--advance 601)
        (should (= failures 18))
        (should (eq (plist-get (my/pet-status) :mode) 'ok)))))))

(ert-deftest p-w3-twenty-one-waiting-jobs-cancel-in-flight-process ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-input
    (my/pet-bg-test--with-definitions
     (let ((my/pet-jobs '(running)) child buffer late)
       (my/pet-define-job 'running :every 100 :delay 0
                          :run (lambda (done)
                                 (setq late done
                                       child (my/pet-job-process '("sleep" "60") #'ignore)
                                       buffer (process-buffer child))))
       (dotimes (i 21)
         (let ((name (intern (format "fake-%d" i))))
           (push name my/pet-jobs)
           (my/pet-define-job name :every 100 :delay (if (= i 20) 2 1)
                              :run (lambda (_) (ert-fail "実行中のジョブに割り込んだ")))))
       (my/pet-test--with '(jobs)
         (my/pet-bg-test--advance 1)
         (should (= 20 (plist-get (my/pet-status) :waiting)))
         (should (process-live-p child))
         (my/pet-bg-test--advance 1)
         (my/pet--flush-reactions)
         (should-not (process-live-p child))
         (should-not (buffer-live-p buffer))
         (funcall late '((n . 1)))
         (should (equal (my/pet-status) '(:mode alert :waiting 0 :alerts nil :values nil)))
         (should-not my/pet-bg-test--timers)
         (should (= 10 (nth 1 (car my/pet--speech-history))))))))))

(ert-deftest p-w4-only-consecutively-failing-job-is-quarantined ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-input
    (my/pet-bg-test--with-definitions
     (let ((my/pet-jobs '(broken good))
           (bad-runs 0) (good-runs 0))
       (my/pet-define-job 'broken :every 1 :delay 0
                          :run (lambda (done)
                                 (if (= 2 (cl-incf bad-runs))
                                     (funcall done '((n . 1)))
                                   (funcall done nil "故障"))))
       (my/pet-define-job 'good :every 1 :delay 0
                          :run (lambda (done) (cl-incf good-runs) (funcall done nil)))
       (my/pet-test--with '(jobs)
         (my/pet-bg-test--advance 3)
         (should (= bad-runs 4))
         (should-not my/pet-test--speech)
         (my/pet-bg-test--advance 7)
         (should (= bad-runs 5))
         (should (= good-runs 11))
         (should (eq (plist-get (my/pet-status) :mode) 'ok))
         (should (= 1 (length my/pet-test--speech)))
         (should (= 9 (nth 1 (car my/pet--speech-history))))))))))

(ert-deftest p-w5-manual-stop-and-restart-reset-failure-counts ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-definitions
    (let ((my/pet-jobs '(broken))
          (runs 0))
      (my/pet-define-job 'broken :every 1 :delay 0
                         :run (lambda (done) (cl-incf runs) (funcall done nil "故障")))
      (my/pet-test--with '(jobs)
        (my/pet-bg-test--advance 1)
        (call-interactively #'my/pet-stop-jobs)
        (my/pet-bg-test--advance 20)
        (should (= runs 2))
        (call-interactively #'my/pet-start-jobs)
        (should-not (gethash 'broken my/pet--watchdog-job-failures))
        (should-not my/pet--watchdog-failure-times)
        (my/pet-bg-test--advance 1)
        (should (= runs 4))
        (should (eq (plist-get (my/pet-status) :mode) 'ok)))))))

(ert-deftest p-w6-stopping-jobs-leaves-all-six-plugins-running ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-input
    (my/pet-test--with '(process ghostel slime flymake git idle jobs)
      (my/pet-stop-jobs)
      (should elpet-mode)
      (should (equal my/pet-test--sources '("ghostel" "process")))
      (should (memq my/pet-process--timer my/pet-bg-test--timers))
      (should (memq my/pet-flymake--timer my/pet-bg-test--timers))
      (should (memq #'my/pet-git--committed git-commit-post-finish-hook))
      (should (memq #'my/pet-idle--return pre-command-hook))
      (run-hooks 'sldb-hook)
      (my/pet-bg-test--advance 0)
      (should (equal my/pet-test--speech '("デバッガが開いた…")))))))

(ert-deftest p-w7-status-reflects-manual-stop-and-resume ()
  (my/pet-bg-test--with-clock
   (let ((my/pet-jobs nil))
     (my/pet-test--with '(jobs)
       (should (eq (plist-get (my/pet-status) :mode) 'ok))
       (my/pet-stop-jobs)
       (should (eq (plist-get (my/pet-status) :mode) 'stopped))
       (my/pet-start-jobs)
       (should (eq (plist-get (my/pet-status) :mode) 'ok))))))
