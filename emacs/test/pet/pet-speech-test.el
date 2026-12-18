;;; pet-speech-test.el --- 発話の待機、期限と優先度を検証する -*- lexical-binding: t; -*-

(require 'pet-background-test-support)
(require 'pet-jobs "pet/pet-jobs")

(defvar my/pet-jobs nil)
(defvar my/pet-rules nil)

(ert-deftest p-k1-default-and-ten-second-gap ()
  (should (= 10 (default-value 'my/pet-speech-gap)))
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-input
    (my/pet-test--with nil
      (let ((my/pet-speech-gap 10))
        (my/pet-react 'first 'happy "最初")
        (my/pet-react 'second 'happy "次")
        (my/pet--flush-reactions)
        (my/pet--flush-reactions)
        (should (equal my/pet-test--speech '("最初")))
        (setq my/pet-bg-test--now 1009.9)
        (my/pet--flush-reactions)
        (should (equal my/pet-test--speech '("最初")))
        (setq my/pet-bg-test--now 1010)
        (my/pet--flush-reactions)
        (should (equal my/pet-test--speech '("次" "最初"))))))))

(ert-deftest p-k2-even-system-alerts-wait-for-idle-and-no-input ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-input
    (my/pet-test--with nil
      (setq idle 1.49)
      (my/pet--speech-enqueue 10 'error "警告")
      (my/pet-react 'plugin 'happy "通知")
      (my/pet--flush-reactions)
      (should-not my/pet-test--speech)
      (setq idle 1.5 pending-input t)
      (my/pet--flush-reactions)
      (should-not my/pet-test--speech)
      (setq pending-input nil)
      (my/pet--flush-reactions)
      (should (equal my/pet-test--speech '("通知" "警告")))))))

(ert-deftest p-k3-zero-gap-drains-all-in-priority-and-arrival-order ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-input
    (my/pet-test--with nil
      (my/pet-react 'default 'happy "5")
      (my/pet-react 'high 'error "8 前" :priority 8)
      (my/pet-react 'low 'happy "1" :priority 1)
      (my/pet-react 'same 'error "8 後" :priority 8)
      (my/pet-bg-test--advance 0)
      (should (equal (reverse my/pet-test--speech) '("8 前" "8 後" "5" "1")))
      (should-not my/pet-bg-test--timers)))))

(ert-deftest p-k4-jobs-continue-while-speech-waits-for-input ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-input
    (my/pet-bg-test--with-definitions
     (let ((my/pet-jobs '(sample))
           (my/pet-rules '((alert (sample n >= 1) notify :say "通知")))
           (count 0))
       (my/pet-define-job 'sample :every 1 :delay 0
                          :run (lambda (done) (funcall done `((n . ,(cl-incf count))))))
       (my/pet-test--with '(jobs)
         (setq idle 0)
         (my/pet-bg-test--advance 3)
         (should-not my/pet-test--speech)
         (should (equal (plist-get (my/pet-status) :values) '((sample (n . 4)))))
         (setq idle 2)
         (my/pet--flush-reactions)
         (should (equal my/pet-test--speech '("通知")))))))))

(ert-deftest p-k5-stale-notification-does-not-return-with-same-condition ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-input
    (my/pet-bg-test--with-definitions
     (let ((my/pet-jobs '(sample))
           (my/pet-rules '((alert (sample n >= 1) notify :say "%s")))
           (value 1))
       (my/pet-define-job 'sample :every 1 :delay 0
                          :run (lambda (done) (funcall done `((n . ,value)))))
       (my/pet-test--with '(jobs)
         (setq idle 0)
         (my/pet-bg-test--advance 0)
         (setq value 0)
         (my/pet-bg-test--advance 1)
         (setq value 2 idle 2)
         (my/pet-bg-test--advance 1)
         (my/pet--flush-reactions)
         (should (equal my/pet-test--speech '("2")))))))))

(ert-deftest p-k6-reactions-share-queue-and-expire-during-gap ()
  (my/pet-bg-test--with-clock
   (my/pet-bg-test--with-input
    (my/pet-test--with nil
      (let ((my/pet-speech-gap 10))
        (dotimes (i 7)
          (my/pet-react i 'happy (number-to-string i)))
        (my/pet--flush-reactions)
        (dotimes (i 6)
          (setq my/pet-bg-test--now (+ 1010 (* i 10)))
          (my/pet--flush-reactions))
        (should (equal (reverse my/pet-test--speech) '("0" "1" "2" "3" "4" "5")))
        (should-not my/pet-bg-test--timers))))))
