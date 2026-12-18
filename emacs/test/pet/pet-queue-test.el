;;; pet-queue-test.el --- 行列の実行順を検証する -*- lexical-binding: t; -*-

(require 'pet-background-test-support)
(require 'pet-core "pet/pet-core")

(defmacro my/pet-bg-test--with-queue (&rest body)
  `(my/pet-bg-test--with-clock
    (let* ((queue (my/pet--make-queue))
           (seen nil)
           (run (lambda (entry) (push (my/pet--entry-name entry) seen)))
           (add (lambda (name priority) (my/pet--queue-add queue name priority run)))
           (finish (lambda ()
                     (my/pet--queue-finish queue (my/pet--queue-current queue))
                     (my/pet-bg-test--advance 0))))
      ,@body)))

(ert-deftest p-q1-higher-number-runs-first ()
  (my/pet-bg-test--with-queue
   (funcall add 'one 1)
   (funcall add 'eight 8)
   (funcall add 'seven 7)
   (my/pet-bg-test--advance 0)
   (funcall finish)
   (funcall finish)
   (should (equal (reverse seen) '(eight seven one)))))

(ert-deftest p-q2-equal-priorities-run-in-arrival-order ()
  (my/pet-bg-test--with-queue
   (funcall add 'first 5)
   (funcall add 'second 5)
   (my/pet-bg-test--advance 0)
   (funcall finish)
   (should (equal (reverse seen) '(first second)))))

(ert-deftest p-q3-only-one-job-runs-at-a-time ()
  (my/pet-bg-test--with-queue
   (funcall add 'first 5)
   (funcall add 'second 4)
   (my/pet-bg-test--advance 120)
   (should (equal seen '(first)))
   (funcall finish)
   (should (equal seen '(second first)))))

(ert-deftest p-q4-higher-priority-does-not-interrupt ()
  (my/pet-bg-test--with-queue
   (funcall add 'first 1)
   (my/pet-bg-test--advance 0)
   (funcall add 'high 9)
   (my/pet-bg-test--advance 10)
   (should (equal seen '(first)))
   (funcall finish)
   (should (equal seen '(high first)))))

(ert-deftest p-q5-long-waits-do-not-change-priority ()
  (my/pet-bg-test--with-queue
   (funcall add 'running 5)
   (my/pet-bg-test--advance 0)
   (funcall add 'old 1)
   (my/pet-bg-test--advance 86400)
   (funcall add 'new 8)
   (funcall finish)
   (funcall finish)
   (should (equal (reverse seen) '(running new old)))))

(ert-deftest p-q6-counts-duplicates-in-queue-and-in-flight ()
  (my/pet-bg-test--with-queue
   (funcall add 'same 5)
   (funcall add 'same 5)
   (my/pet-bg-test--advance 0)
   (funcall add 'same 5)
   (funcall finish)
   (should (equal seen '(same)))
   (should (= 2 (gethash 'same (my/pet--queue-skipped queue))))))

(ert-deftest p-q7-plugin-priority-is-clamped-and-warned-once ()
  (let ((my/pet--priority-warnings (make-hash-table :test #'equal))
        (warnings 0))
    (my/pet-bg-test--with-clock
     (cl-letf (((symbol-function 'display-warning) (lambda (&rest _) (cl-incf warnings)))
               ((symbol-function 'current-idle-time) (lambda () 2))
               ((symbol-function 'input-pending-p) (lambda (&rest _) nil)))
       (my/pet-test--with nil
         (my/pet-react 'first 'happy "9" :priority 9)
         (my/pet-react 'test 'happy "12" :priority 12 :cooldown 0)
         (my/pet-react 'zero 'happy "0" :priority 0)
         (my/pet-react 'test 'happy "-2" :priority -2 :cooldown 0)
         (my/pet-bg-test--advance 0)
         (should (equal (reverse my/pet-test--speech) '("9" "12" "0" "-2")))
         (should (= 1 warnings)))))))

(ert-deftest p-q8-zero-runs-only-when-other-work-is-done ()
  (my/pet-bg-test--with-queue
   (funcall add 'zero 0)
   (funcall add 'first 3)
   (my/pet-bg-test--advance 0)
   (funcall add 'second 1)
   (my/pet-bg-test--advance 0)
   (should (equal seen '(first)))
   (funcall finish)
   (funcall finish)
   (should (equal (reverse seen) '(first second zero)))))

(ert-deftest p-q9-idle-enters-the-queue-every-sixty-seconds ()
  (my/pet-bg-test--with-queue
   (my/pet--queue-start-idle queue run)
   (my/pet-bg-test--advance 59)
   (should-not seen)
   (my/pet-bg-test--advance 1)
   (should (equal seen '(idle)))
   (should (zerop (my/pet--entry-priority (my/pet--queue-current queue))))
   (funcall finish)
   (my/pet-bg-test--advance 60)
   (should (equal seen '(idle idle)))
   (my/pet--queue-clear queue)
   (should-not my/pet-bg-test--timers)))
