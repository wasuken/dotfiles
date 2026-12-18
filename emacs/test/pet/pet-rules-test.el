;;; pet-rules-test.el --- サンプルから通知への遷移を検証する -*- lexical-binding: t; -*-

(require 'pet-background-test-support)
(require 'pet-jobs "pet/pet-jobs")
(defvar my/pet-jobs nil)
(defvar my/pet-rules nil)

(defmacro my/pet-bg-test--with-rules (rules &rest body)
  (declare (indent 1))
  `(my/pet-bg-test--with-clock
    (my/pet-bg-test--with-definitions
     (let ((my/pet-jobs '(sample))
           (my/pet-rules ,rules)
           samples pending issues)
       (let ((my/pet--rule-error-functions
              (list (lambda (row _reason) (push (car-safe row) issues))))
             (my/pet--rule-speech-functions
              (list (lambda (priority state text _valid)
                      (push (list priority state text) pending)))))
         (my/pet-define-job 'sample :priority 7 :delay 0 :every 1
                            :run (lambda (done) (funcall done samples)))
         (my/pet-test--with '(jobs) ,@body))))))

(ert-deftest p-r1-first-matching-rule-wins-per-value ()
  (my/pet-bg-test--with-rules
      '((first (sample a >= 1) notify :say "先")
        (second (sample a >= 1) notify :say "後")
        (other (sample b = 2) notify :state happy :say "別"))
    (setq samples '((a . 2) (b . 2)))
    (my/pet-bg-test--advance 0)
    (should (equal (reverse pending) '((7 error "先") (7 happy "別"))))
    (should (equal (plist-get (my/pet-status) :alerts) '(first other)))))

(ert-deftest p-r2-unmatched-values-are-kept-without-speaking ()
  (my/pet-bg-test--with-rules '((high (sample a > 10) notify))
    (setq samples '((a . 10) (b . "未測定")))
    (my/pet-bg-test--advance 0)
    (should-not pending)
    (should-not (plist-get (my/pet-status) :alerts))
    (should (equal (alist-get 'sample (plist-get (my/pet-status) :values)) samples))))

(ert-deftest p-r3-leading-ignore-suppresses-notify ()
  (my/pet-bg-test--with-rules
      '((quiet (sample a <= 5) ignore)
        (notice (sample a /= 10) notify :say "通知"))
    (setq samples '((a . 5)))
    (my/pet-bg-test--advance 0)
    (should-not pending)
    (setq samples '((a . 6)))
    (my/pet-bg-test--advance 1)
    (should (equal pending '((7 error "通知"))))))

(ert-deftest p-r4-duration-restarts-and-falls-through-until-met ()
  (my/pet-bg-test--with-rules
      '((sustained (sample a >= 10 :for 3) notify :say "継続")
        (immediate (sample a > 1) notify :say "即時"))
    (setq samples '((a . 10)))
    (my/pet-bg-test--advance 1)
    (should (equal pending '((7 error "即時"))))
    (setq samples '((a . 9)))
    (my/pet-bg-test--advance 1)
    (setq samples '((a . 12)))
    (my/pet-bg-test--advance 3)
    (should (equal (plist-get (my/pet-status) :alerts) '(immediate)))
    (my/pet-bg-test--advance 1)
    (should (equal pending '((7 error "継続") (7 error "即時"))))))

(ert-deftest p-r4-duration-counts-while-a-higher-rule-wins ()
  (my/pet-bg-test--with-rules
      '((first (sample a >= 20) ignore)
        (held (sample a >= 10 :for 3) notify :say "継続"))
    (setq samples '((a . 20)))
    (my/pet-bg-test--advance 3)
    (should-not pending)
    (setq samples '((a . 10)))
    (my/pet-bg-test--advance 1)
    (should (equal pending '((7 error "継続"))))))

(ert-deftest p-r5-continuing-notify-is-said-once ()
  (my/pet-bg-test--with-rules '((high (sample a >= 5) notify :say "%s"))
    (setq samples '((a . 5)))
    (my/pet-bg-test--advance 0)
    (setq samples '((a . 8)))
    (my/pet-bg-test--advance 4)
    (should (equal pending '((7 error "5"))))
    (should (equal (plist-get (my/pet-status) :alerts) '(high)))))

(ert-deftest p-r6-switching-notify-says-new-rule-only ()
  (my/pet-bg-test--with-rules
      '((high (sample a >= 10) notify :say "高")
        (low (sample a >= 5) notify :say "低" :recover "復帰"))
    (setq samples '((a . 5)))
    (my/pet-bg-test--advance 0)
    (setq samples '((a . 10)))
    (my/pet-bg-test--advance 1)
    (should (equal pending '((7 error "高") (7 error "低"))))
    (should (equal (plist-get (my/pet-status) :alerts) '(high)))))

(ert-deftest p-r7-recovery-is-said-once-when-notify-ends ()
  (my/pet-bg-test--with-rules
      '((quiet (sample a < 5) ignore)
        (high (sample a >= 5) notify :say "通知" :recover "復帰"))
    (setq samples '((a . 5)))
    (my/pet-bg-test--advance 0)
    (setq samples '((a . 4)))
    (my/pet-bg-test--advance 5)
    (should (equal pending '((7 happy "復帰") (7 error "通知"))))
    (should-not (plist-get (my/pet-status) :alerts))))

(ert-deftest p-r8-bad-rows-are-reported-and-good-rows-still-work ()
  (my/pet-bg-test--with-rules
      '((operator (sample a equal 1) notify)
        (expression (sample a > (+ 1 2)) notify)
        (priority (sample a >= 0) notify :priority 9)
        (format (sample a >= 0) notify :say "%d")
        (duration (sample a >= 0 :for -1) notify)
        (good (sample a >= 0) notify :say "有効"))
    (setq samples '((a . 3)))
    (my/pet-bg-test--advance 2)
    (should (equal (reverse issues) '(operator expression priority format duration)))
    (should (equal pending '((7 error "有効"))))))

(ert-deftest p-r9-say-interpolates-value-and-literal-percent ()
  (my/pet-bg-test--with-rules '((notice (sample a >= 0) notify :say "使用率 %s%%（%s）"))
    (setq samples '((a . 25)))
    (my/pet-bg-test--advance 0)
    (should (equal pending '((7 error "使用率 25%（25）"))))))
