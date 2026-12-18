;;; pet-jobs-test.el --- ジョブのタイマーとプロセスを検証する -*- lexical-binding: t; -*-

(require 'pet-background-test-support)
(require 'pet-jobs "pet/pet-jobs")
(require 'pet-process "pet/pet-process")

(defvar my/pet-jobs nil)

(ert-deftest p-j1-only-selected-jobs-run-on-their-schedule ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-definitions
    (let ((my/pet-jobs '(selected default selected))
          calls)
      (my/pet-define-job 'selected :every 5 :delay 2
                         :run (lambda (done)
                                (push my/pet-bg-test--now calls)
                                (funcall done '((n . 1)))))
      (my/pet-define-job 'default :every 100
                         :run (lambda (done) (funcall done '((n . 2)))))
      (my/pet-define-job 'unlisted :every 1 :delay 0
                         :run (lambda (_) (ert-fail "一覧にないジョブが実行された")))
      (my/pet-test--with '(jobs)
        (my/pet-bg-test--advance 1)
        (should-not (plist-get (my/pet-status) :values))
        (my/pet-bg-test--advance 8)
        (should (equal calls '(1007 1002)))
        (should (equal (plist-get (my/pet-status) :values) '((selected (n . 1)))))
        (my/pet-bg-test--advance 1)
        (should (equal (alist-get 'default (plist-get (my/pet-status) :values))
                       '((n . 2)))))))))

(ert-deftest p-j2-timeout-kills-process-and-ignores-extra-results ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-definitions
    (let ((my/pet-jobs '(slow next))
          child buffer late finished)
      (add-hook 'my/pet--job-result-functions
                (lambda (job _values reason) (push (cons (my/pet--job-name job) reason) finished)))
      (my/pet-define-job 'slow :priority 8 :every 100 :delay 0
                         :run (lambda (done)
                                (setq late done
                                      child (my/pet-job-process '("sleep" "60") #'ignore)
                                      buffer (process-buffer child))))
      (my/pet-define-job 'next :every 100 :delay 0
                         :run (lambda (done)
                                (funcall done '((n . 2)))
                                (funcall done '((n . 3)))))
      (my/pet-test--with '(jobs)
        (my/pet-bg-test--advance 29.9)
        (should (process-live-p child))
        (should-not finished)
        (my/pet-bg-test--advance 0.1)
        (should-not (process-live-p child))
        (should-not (buffer-live-p buffer))
        (funcall late '((n . 9)))
        (should (equal finished '((next) (slow . "時間切れ"))))
        (should (equal (plist-get (my/pet-status) :values) '((next (n . 2))))))))))

(ert-deftest p-j3-signalling-run-does-not-block-next-job ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-definitions
    (let ((my/pet-jobs '(broken next))
          reason)
      (add-hook 'my/pet--job-result-functions
                (lambda (_ _values error-text) (when error-text (setq reason error-text))))
      (my/pet-define-job 'broken :priority 8 :every 100 :delay 0
                         :run (lambda (_) (error "故障")))
      (my/pet-define-job 'next :every 100 :delay 0
                         :run (lambda (done) (funcall done '((n . 1)))))
      (my/pet-test--with '(jobs)
        (my/pet-bg-test--advance 0)
        (should (equal reason "故障"))
        (should (equal (plist-get (my/pet-status) :values) '((next (n . 1))))))))))

(ert-deftest p-j4-unavailable-job-is-skipped-without-failure ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-definitions
    (let ((my/pet-jobs '(unavailable)) checked)
      (add-hook 'my/pet--job-result-functions (lambda (&rest _) (ert-fail "結果を受信した")))
      (my/pet-define-job 'unavailable :every 1 :delay 0 :available (lambda () (setq checked t) nil)
                         :run (lambda (_) (ert-fail "利用できないジョブが実行された")))
      (my/pet-test--with '(jobs)
        (my/pet-bg-test--advance 10)
        (should checked)
        (should-not (plist-get (my/pet-status) :values)))))))

(defun my/pet-bg-test--write-job (directory name number)
  (make-directory directory t)
  (with-temp-file (expand-file-name (format "pet-job-%s.el" name) directory)
    (insert ";;; -*- lexical-binding: t; -*-\n")
    (prin1 `(my/pet-define-job ',name :every 20 :delay 0
              :run (lambda (done) (funcall done '((n . ,number)))))
           (current-buffer))))

(ert-deftest p-j5-user-job-file-wins-over-bundled-file ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-definitions
    (let* ((dir (make-temp-file "pet-jobs-test-" t))
           (my/pet--bundled-jobs-directory (expand-file-name "bundled/" dir))
           (user-emacs-directory (expand-file-name "user/" dir))
           (my/pet-jobs '(both bundled)))
      (unwind-protect
          (progn
            (my/pet-bg-test--write-job my/pet--bundled-jobs-directory 'both 1)
            (my/pet-bg-test--write-job my/pet--bundled-jobs-directory 'bundled 3)
            (my/pet-bg-test--write-job (locate-user-emacs-file "pet/jobs/") 'both 2)
            (my/pet-test--with '(jobs)
              (my/pet-bg-test--advance 0)
              (let ((values (plist-get (my/pet-status) :values)))
                (should (equal (alist-get 'both values) '((n . 2))))
                (should (equal (alist-get 'bundled values) '((n . 3)))))))
        (delete-directory dir t))))))

(ert-deftest p-j6-disabling-cleans-up-and-reenable-runs-once ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-definitions
    (let ((my/pet-jobs '(slow)) children buffers)
      (my/pet-define-job 'slow :every 10 :delay 1
                         :run (lambda (_)
                                (let ((child (my/pet-job-process '("sleep" "60") #'ignore)))
                                  (push child children)
                                  (push (process-buffer child) buffers))))
      (my/pet-test--with '(jobs)
        (my/pet-bg-test--advance 1)
        (my/pet-test--mode nil)
        (should-not my/pet-bg-test--timers)
        (should-not (cl-some #'process-live-p children))
        (should-not (cl-some #'buffer-live-p buffers))
        (my/pet-test--mode t)
        (my/pet-test--mode t)
        (my/pet-bg-test--advance 1)
        (should (= 2 (length children)))
        (should (process-live-p (car children))))
      (should-not my/pet-bg-test--timers)
      (should-not (cl-some #'process-live-p children))
      (should-not (cl-some #'buffer-live-p buffers))))))

(ert-deftest p-j7-process-returns-before-callback-and-delivers-exit-and-output ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-definitions
    (let ((my/pet-jobs '(external)) child)
      (my/pet-define-job 'external :every 100 :delay 0
                         :run (lambda (done)
                                (setq child
                                      (my/pet-job-process '("sh" "-c" "printf hello; exit 7")
                                                          (lambda (status output)
                                                            (funcall done
                                                                     `((code . ,status)
                                                                       (text . ,output))))))))
      (my/pet-test--with '(jobs)
        (my/pet-bg-test--advance 0)
        (should (processp child))
        (should-not (plist-get (my/pet-status) :values))
        (let ((deadline (time-add (current-time) 2)))
          (while (and (not (plist-get (my/pet-status) :values))
                      (time-less-p (current-time) deadline))
            (accept-process-output child 0.02)))
        (should (equal (plist-get (my/pet-status) :values)
                       '((external (code . 7) (text . "hello"))))))))))

(ert-deftest p-j8-job-process-does-not-trigger-process-plugin ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-definitions
    (let ((my/pet-jobs '(git-fake)) child)
      (my/pet-define-job 'git-fake :every 100 :delay 0
                         :run (lambda (_)
                                (setq child (my/pet-job-process '("sleep" "60") #'ignore))))
      (my/pet-test--with '(process jobs)
        (my/pet-bg-test--advance 5)
        (should (process-live-p child))
        (should-not (process-query-on-exit-flag child))
        (should-not (string-prefix-p "git" (process-name child)))
        (should-not my/pet-test--events))))))

(ert-deftest p-q7-job-priority-is-clamped-and-warned-once ()
  (my/pet-bg-test--with-definitions
   (let ((my/pet--priority-warnings (make-hash-table :test #'equal))
         (warnings 0))
     (cl-letf (((symbol-function 'display-warning) (lambda (&rest _) (cl-incf warnings))))
       (my/pet-test--with '(jobs)
         (should (= 9 (my/pet--job-priority
                        (my/pet-define-job 'test :priority 12 :every 1 :run #'ignore))))
         (should (= 0 (my/pet--job-priority
                        (my/pet-define-job 'test :priority -1 :every 1 :run #'ignore))))
         (should (= 1 warnings)))))))

(ert-deftest p-q9-idle-job-runs-without-speaking ()
  (my/pet-bg-test--with-clock
   (let ((my/pet-jobs nil))
     (my/pet-test--with '(jobs)
       (my/pet-bg-test--advance 120)
       (should-not my/pet-test--speech)
       (should-not my/pet-test--states)
       (should-not (plist-get (my/pet-status) :values))))))
