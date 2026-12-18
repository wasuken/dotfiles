;;; pet-top-test.el --- ジョブ一覧の表示と操作を検証する -*- lexical-binding: t; -*-

(require 'pet-background-test-support)
(require 'pet-top "pet/pet-top")

(defvar my/pet-jobs nil)

(defmacro my/pet-bg-test--with-top (&rest body)
  `(save-window-excursion
     (unwind-protect
         (progn (call-interactively #'my/pet-top) ,@body)
       (when-let* ((buffer (get-buffer my/pet--top-buffer)))
         (kill-buffer buffer)))))

(defun my/pet-bg-test--top-row (name)
  (let ((pos (text-property-any (point-min) (point-max) 'tabulated-list-id name)))
    (should pos)
    (goto-char pos)
    (tabulated-list-get-entry)))

(ert-deftest p-v1-shows-priority-order-and-per-job-metrics ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-definitions
    (let ((my/pet-jobs '(low high broken)) finish)
      (my/pet-define-job 'low :priority 1 :every 100 :delay 1 :run #'ignore)
      (my/pet-define-job 'high :priority 8 :every 2 :delay 0
                         :run (lambda (done) (setq finish done)))
      (my/pet-define-job 'broken :priority 7 :every 10 :delay 2
                         :run (lambda (done) (funcall done nil "故障")))
      (my/pet-test--with '(jobs)
        (my/pet-bg-test--advance 3)
        (my/pet-bg-test--with-top
         (goto-char (point-min))
         (should (eq 'high (tabulated-list-get-id)))
         (forward-line 1)
         (should (eq 'broken (tabulated-list-get-id)))
         (should (equal [ "1" "待ち" "2.0秒"]
                        (cl-subseq (my/pet-bg-test--top-row 'low) 1 4)))
         (funcall finish '((n . 88)))
         (my/pet-bg-test--advance 0)
         (call-interactively (key-binding (kbd "g")))
         (should (equal '("8" "定期待機" "—" "1" "1" "0" "3.0秒" "((n . 88))" "")
                        (cdr (append (my/pet-bg-test--top-row 'high) nil))))
         (should (equal "1" (aref (my/pet-bg-test--top-row 'broken) 6)))))))))

(ert-deftest p-v2-shows-backlog-current-job-and-rolling-utilization ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-definitions
    (let ((my/pet-jobs '(long next)) finished)
      (my/pet-define-job 'long :delay 0 :every 9999 :timeout 4000
                         :run (lambda (done) (setq finished done)))
      (my/pet-define-job 'next :delay 1 :every 9999 :run (lambda (done) (funcall done nil)))
      (my/pet-test--with '(jobs)
        (my/pet-bg-test--advance 1800)
        (my/pet-bg-test--with-top
         (should (string-search "待ち 1   実行中 long   直近1時間の稼働率 50.0%" mode-line-process))
         (funcall finished nil)
         (my/pet-bg-test--advance 0)
         (my/pet-bg-test--advance 2700)
         (should (string-search "待ち 0   実行中 —   直近1時間の稼働率 25.0%" mode-line-process))))))))

(ert-deftest p-v3-only-overdue-positive-priority-jobs-get-warning ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-definitions
    (let ((my/pet-jobs '(running positive zero)))
      (my/pet-define-job 'running :priority 9 :every 100 :delay 0 :run #'ignore)
      (my/pet-define-job 'positive :priority 5 :every 2 :delay 1 :run #'ignore)
      (my/pet-define-job 'zero :priority 0 :every 2 :delay 1 :run #'ignore)
      (my/pet-test--with '(jobs)
        (my/pet-bg-test--advance 3)
        (my/pet-bg-test--with-top
         (should (equal "positive" (aref (my/pet-bg-test--top-row 'positive) 0)))
         (my/pet-bg-test--advance 2)
         (should (equal "⚠ positive" (aref (my/pet-bg-test--top-row 'positive) 0)))
         (should (equal "zero" (aref (my/pet-bg-test--top-row 'zero) 0)))))))))

(ert-deftest p-v4-shows-stopped-jobs-and-their-reasons ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-definitions
    (let ((my/pet-jobs '(broken good absent)))
      (my/pet-define-job 'broken :every 1 :delay 0
                         :run (lambda (done) (funcall done nil "テスト故障")))
      (my/pet-define-job 'good :every 100 :run #'ignore)
      (my/pet-define-job 'absent :every 100 :run #'ignore :available #'ignore)
      (my/pet-test--with '(jobs)
        (my/pet-bg-test--advance 2)
        (my/pet-bg-test--with-top
         (should (equal "停止" (aref (my/pet-bg-test--top-row 'broken) 2)))
         (should (equal "3回連続で失敗: テスト故障" (aref (my/pet-bg-test--top-row 'broken) 9)))
         (should (string-search "利用できません" (aref (my/pet-bg-test--top-row 'absent) 9)))
         (my/pet-stop-jobs)
         (call-interactively (key-binding (kbd "g")))
         (should (equal "手動で停止" (aref (my/pet-bg-test--top-row 'good) 9)))))))))

(ert-deftest p-v5-shows-only-twenty-recent-utterances-newest-first ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-input
    (my/pet-test--with nil
      (dotimes (i 22)
        (my/pet-react i 'happy (format "発話%02d" i)))
      (my/pet-bg-test--advance 0)
      (my/pet-bg-test--with-top
       (goto-char (point-min))
       (let (numbers)
         (while (re-search-forward "発話\\([0-9][0-9]\\)$" nil t)
           (push (string-to-number (match-string 1)) numbers))
         (should (equal numbers (number-sequence 2 21)))))))))

(ert-deftest p-v6-g-refreshes-and-q-closes-the-two-second-updater ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-definitions
    (let ((my/pet-jobs '(sample)) (runs 0))
      (my/pet-define-job 'sample :every 0.75 :delay 0
                         :run (lambda (done) (funcall done `((n . ,(cl-incf runs))))))
      (my/pet-test--with '(jobs)
        (my/pet-bg-test--with-top
         (let ((buffer (current-buffer)) (timer my/pet--top-timer))
           (my/pet-bg-test--advance 1)
           (should (equal "—" (aref (my/pet-bg-test--top-row 'sample) 8)))
           (call-interactively (key-binding (kbd "g")))
           (should (equal "((n . 2))" (aref (my/pet-bg-test--top-row 'sample) 8)))
           (my/pet-bg-test--advance 0.9)
           (should (equal "((n . 2))" (aref (my/pet-bg-test--top-row 'sample) 8)))
           (my/pet-bg-test--advance 0.1)
           (should (equal "((n . 3))" (aref (my/pet-bg-test--top-row 'sample) 8)))
           (call-interactively (key-binding (kbd "q")))
           (should-not (buffer-live-p buffer))
           (should-not (memq timer my/pet-bg-test--timers)))))))))

(ert-deftest p-v7-r-enqueues-the-job-on-the-selected-row ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-definitions
    (let ((my/pet-jobs '(sample))
          (runs 0))
      (my/pet-define-job 'sample :every 100 :delay 20
                         :run (lambda (done) (cl-incf runs) (funcall done '((n . 10)))))
      (my/pet-test--with '(jobs)
        (my/pet-bg-test--with-top
         (my/pet-bg-test--top-row 'sample)
         (call-interactively (key-binding (kbd "r")))
         (should (= 1 (plist-get (my/pet-status) :waiting)))
         (my/pet-bg-test--advance 0)
         (should (= runs 1))
         (should (equal (plist-get (my/pet-status) :values) '((sample (n . 10)))))))))))

(ert-deftest p-j6-disabling-also-cleans-up-the-open-top-timer ()
  (my/pet-bg-test--with-clock
   (let ((my/pet-jobs nil))
     (my/pet-test--with '(jobs)
       (my/pet-bg-test--with-top
        (let ((top-timer my/pet--top-timer)
              (idle-timer (my/pet--queue-idle-timer my/pet--job-queue)))
          (should top-timer)
          (my/pet-test--mode nil)
          (should-not my/pet--top-timer)
          (should-not (memq top-timer my/pet-bg-test--timers))
          (should-not (memq idle-timer my/pet-bg-test--timers))
          (my/pet-test--mode t)
          (should (memq my/pet--top-timer my/pet-bg-test--timers))))))))
