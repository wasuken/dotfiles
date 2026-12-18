;;; pet-bundled-jobs-test.el --- 同梱ジョブを仮のファイルで検証する -*- lexical-binding: t; -*-

(require 'pet-background-test-support)
(require 'pet-jobs "pet/pet-jobs")

(defvar my/pet-jobs nil)
(defvar my/pet-system-hwmon-directory)
(defvar my/pet-system-thermal-directory)
(defvar my/pet-system-meminfo-file)
(defvar my/pet-system-stat-file)

(defun my/pet-bundled-test--write (file text)
  (make-directory (file-name-directory file) t)
  (with-temp-file file (insert text)))

(defmacro my/pet-bundled-test--with-files (&rest body)
  `(my/pet-bg-test--with-clock
    (my/pet-bg-test--with-definitions
     (let* ((fixture (make-temp-file "pet-bundled-test-" t))
            (user-emacs-directory (expand-file-name "emacs/" fixture)))
       (unwind-protect
           (progn ,@body)
         (delete-directory fixture t))))))

(defmacro my/pet-bundled-test--with-system (&rest body)
  `(my/pet-bundled-test--with-files
    (let ((my/pet-jobs '(system))
          (my/pet-system-hwmon-directory (expand-file-name "hwmon/" fixture))
          (my/pet-system-thermal-directory (expand-file-name "thermal/" fixture))
          (my/pet-system-meminfo-file (expand-file-name "meminfo" fixture))
          (my/pet-system-stat-file (expand-file-name "stat" fixture)))
      ,@body)))

(defun my/pet-bundled-test--values (job)
  (alist-get job (plist-get (my/pet-status) :values)))

(ert-deftest p-y1-reports-three-rounded-system-values ()
  (my/pet-bundled-test--with-system
   (my/pet-bundled-test--write my/pet-system-meminfo-file
                              "MemTotal: 1000 kB\nMemAvailable: 236 kB\n")
   (my/pet-bundled-test--write my/pet-system-stat-file "cpu 100 0 0 200 0\n")
   (my/pet-bundled-test--write (expand-file-name "hwmon0/name" my/pet-system-hwmon-directory)
                              "coretemp\n")
   (my/pet-bundled-test--write (expand-file-name "hwmon0/temp1_input" my/pet-system-hwmon-directory)
                              "42700\n")
   (my/pet-test--with '(jobs)
     (my/pet-bg-test--advance 10)
     (should-not (assq 'cpu-percent (my/pet-bundled-test--values 'system)))
     (my/pet-bundled-test--write my/pet-system-stat-file "cpu 104 0 0 203 0\n")
     (my/pet-bg-test--advance 59)
     (should-not (assq 'cpu-percent (my/pet-bundled-test--values 'system)))
     (my/pet-bg-test--advance 1)
     (should (equal (my/pet-bundled-test--values 'system)
                    '((temp . 43) (mem-free-percent . 24) (cpu-percent . 57)))))))

(ert-deftest p-y2-uses-only-cpu-sensors-and-falls-back-to-package-temperature ()
  (my/pet-bundled-test--with-system
   (my/pet-bundled-test--write my/pet-system-meminfo-file
                              "MemTotal: 1000 kB\nMemAvailable: 220 kB\n")
   (cl-loop for (name reading) in '(("coretemp" "61000") ("k10temp" "75000")
                                     ("zenpower" "82000") ("nvme" "99000"))
            for i from 0
            do (let ((dir (expand-file-name (format "hwmon%d/" i) my/pet-system-hwmon-directory)))
                 (my/pet-bundled-test--write (expand-file-name "name" dir) name)
                 (my/pet-bundled-test--write (expand-file-name "temp1_input" dir) reading)))
   (my/pet-bundled-test--write (expand-file-name "hwmon2/temp3_input" my/pet-system-hwmon-directory)
                              "83000")
   (my/pet-bundled-test--write (expand-file-name "thermal_zone0/type" my/pet-system-thermal-directory)
                              "x86_pkg_temp")
   (my/pet-bundled-test--write (expand-file-name "thermal_zone0/temp" my/pet-system-thermal-directory)
                              "91000")
   (my/pet-bundled-test--write (expand-file-name "thermal_zone1/type" my/pet-system-thermal-directory)
                              "acpitz")
   (my/pet-bundled-test--write (expand-file-name "thermal_zone1/temp" my/pet-system-thermal-directory)
                              "99000")
   (my/pet-test--with '(jobs)
     (my/pet-bg-test--advance 10)
     (should (= 83 (alist-get 'temp (my/pet-bundled-test--values 'system))))
     (delete-directory my/pet-system-hwmon-directory t)
     (my/pet-bg-test--advance 60)
     (should (= 91 (alist-get 'temp (my/pet-bundled-test--values 'system))))
     (delete-file (expand-file-name "thermal_zone0/temp" my/pet-system-thermal-directory))
     (my/pet-bg-test--advance 60)
     (should (equal '((mem-free-percent . 22)) (my/pet-bundled-test--values 'system))))))

(ert-deftest p-y3-mem-available-is-used-instead-of-mem-free ()
  (my/pet-bundled-test--with-system
   (my/pet-bundled-test--write my/pet-system-meminfo-file
                              "MemTotal: 1000 kB\nMemFree: 10 kB\nMemAvailable: 361 kB\n")
   (my/pet-test--with '(jobs)
     (my/pet-bg-test--advance 10)
     (should (equal '((mem-free-percent . 36)) (my/pet-bundled-test--values 'system))))))

(ert-deftest p-y4-cpu-uses-deltas-and-counts-iowait-as-idle ()
  (my/pet-bundled-test--with-system
   (my/pet-bundled-test--write my/pet-system-stat-file
                              "cpu 100 0 0 100 20 0 0 0 0 0\ncpu0 999 0 0 1\n")
   (my/pet-test--with '(jobs)
     (my/pet-bg-test--advance 10)
     (should-not (my/pet-bundled-test--values 'system))
     (should-not (gethash 'system my/pet--watchdog-job-failures))
     (my/pet-bundled-test--write my/pet-system-stat-file
                                "cpu 130 0 0 110 80 0 0 0 20 0\ncpu0 999 0 0 2\n")
     (my/pet-bg-test--advance 60)
     (should (equal '((cpu-percent . 30)) (my/pet-bundled-test--values 'system))))))

(ert-deftest p-y5-partial-read-still-reports-and-total-failure-counts ()
  (my/pet-bundled-test--with-system
   (make-directory my/pet-system-stat-file)
   (my/pet-bundled-test--write my/pet-system-meminfo-file
                              "MemTotal: 1000 kB\nMemAvailable: 190 kB\n")
   (my/pet-test--with '(jobs)
     (my/pet-bg-test--advance 10)
     (should (equal '((mem-free-percent . 19)) (my/pet-bundled-test--values 'system)))
     (should-not (gethash 'system my/pet--watchdog-job-failures))
     (delete-file my/pet-system-meminfo-file)
     (my/pet-bg-test--advance 60)
     (should (= 1 (car (gethash 'system my/pet--watchdog-job-failures))))
     (should (equal '((mem-free-percent . 19)) (my/pet-bundled-test--values 'system))))))

(ert-deftest p-y6-system-without-proc-files-is-not-scheduled ()
  (my/pet-bundled-test--with-system
   (my/pet-test--with '(jobs)
     (my/pet-bg-test--advance 150)
     (should-not (assq 'system (plist-get (my/pet-status) :values)))
     (should-not (gethash 'system my/pet--watchdog-job-failures))
     (should (= 0 (my/pet--job-runs (gethash 'system my/pet--jobs)))))))

(defvar my/pet-disk-path)

(ert-deftest p-d1-uses-space-available-to-a-non-superuser ()
  (my/pet-bundled-test--with-files
   (let ((my/pet-jobs '(disk))
         (my/pet-disk-path fixture)
         (stats '(1000 300 98))
         (reads 0))
     (cl-letf (((symbol-function 'file-system-info)
                (lambda (file)
                  (should (equal file fixture))
                  (cl-incf reads)
                  stats)))
       (my/pet-test--with '(jobs)
         (my/pet-bg-test--advance 10)
         (should (equal '((free-percent . 9)) (my/pet-bundled-test--values 'disk)))
         (setq stats nil)
         (my/pet-bg-test--advance 599)
         (should (= 1 reads))
         (my/pet-bg-test--advance 1)
         (should (= 2 reads))
         (should (= 1 (car (gethash 'disk my/pet--watchdog-job-failures))))
         (should (equal '((free-percent . 9)) (my/pet-bundled-test--values 'disk))))))))

(defvar my/pet-reboot-osrelease-file)
(defvar my/pet-reboot-modules-directory)
(defvar my/pet-reboot-arch-release-file)

(defmacro my/pet-bundled-test--with-reboot (&rest body)
  `(my/pet-bundled-test--with-files
    (let ((my/pet-jobs '(reboot))
          (my/pet-reboot-osrelease-file (expand-file-name "osrelease" fixture))
          (my/pet-reboot-modules-directory (expand-file-name "modules/" fixture))
          (my/pet-reboot-arch-release-file (expand-file-name "arch-release" fixture)))
      ,@body)))

(ert-deftest p-b1-needs-reboot-when-running-kernel-directory-is-missing ()
  (my/pet-bundled-test--with-reboot
   (my/pet-bundled-test--write my/pet-reboot-arch-release-file "")
   (my/pet-bundled-test--write my/pet-reboot-osrelease-file "7.3.8-arch1-1\n")
   (make-directory (expand-file-name "7.3.9-arch1-1" my/pet-reboot-modules-directory) t)
   (my/pet-test--with '(jobs)
     (my/pet-bg-test--advance 10)
     (should (equal '((needed . 1)) (my/pet-bundled-test--values 'reboot)))
     (make-directory (expand-file-name "7.3.8-arch1-1" my/pet-reboot-modules-directory))
     (my/pet-bg-test--advance 3599)
     (should (equal '((needed . 1)) (my/pet-bundled-test--values 'reboot)))
     (my/pet-bg-test--advance 1)
     (should (equal '((needed . 0)) (my/pet-bundled-test--values 'reboot))))))

(ert-deftest p-b2-skips-wsl-and-non-arch-hosts ()
  (my/pet-bundled-test--with-reboot
   (my/pet-bundled-test--write my/pet-reboot-osrelease-file "6.6.0-Microsoft-standard-WSL2\n")
   (my/pet-bundled-test--write my/pet-reboot-arch-release-file "")
   (my/pet-test--with '(jobs)
     (my/pet-bg-test--advance 10)
     (should-not (my/pet-bundled-test--values 'reboot))
     (should (= 0 (my/pet--job-runs (gethash 'reboot my/pet--jobs)))))
   (my/pet-bundled-test--write my/pet-reboot-osrelease-file "7.3.8-arch1-1\n")
   (delete-file my/pet-reboot-arch-release-file)
   (my/pet-test--with '(jobs)
     (my/pet-bg-test--advance 10)
     (should-not (my/pet-bundled-test--values 'reboot))
     (should (= 0 (my/pet--job-runs (gethash 'reboot my/pet--jobs)))))))

(defvar my/pet-pacman-command)
(defvar my/pet-pacman-route-file)

(defconst my/pet-bundled-test--route-header
  "Iface\tDestination\tGateway\tFlags\tRefCnt\tUse\tMetric\tMask\n")
(defconst my/pet-bundled-test--default-route
  "eth0\t00000000\t0100000A\t0003\t0\t0\t100\t00000000\n")

(defmacro my/pet-bundled-test--with-pacman (&rest body)
  `(my/pet-bundled-test--with-files
    (let ((my/pet-jobs '(pacman))
          (my/pet-pacman-command (expand-file-name "fake-checkupdates" fixture))
          (my/pet-pacman-route-file (expand-file-name "route" fixture)))
      ,@body)))

(defun my/pet-bundled-test--add-checkupdates ()
  (my/pet-bundled-test--write my/pet-pacman-command "")
  (set-file-modes my/pet-pacman-command #o700))

(defun my/pet-bundled-test--default-route ()
  (my/pet-bundled-test--write my/pet-pacman-route-file
                             (concat my/pet-bundled-test--route-header
                                     my/pet-bundled-test--default-route)))

(ert-deftest p-m1-counts-nonblank-update-lines-on-schedule ()
  (my/pet-bundled-test--with-pacman
   (my/pet-bundled-test--add-checkupdates)
   (my/pet-bundled-test--default-route)
   (let ((calls 0))
     (cl-letf (((symbol-function 'my/pet-job-process)
                (lambda (_ callback)
                  (cl-incf calls)
                  (funcall callback 0 "\n    \t\nfoo 1 -> 2\nbar 1 -> 2\r\n\n"))))
       (my/pet-test--with '(jobs)
         (my/pet-bg-test--advance 299)
         (should (= 0 calls))
         (my/pet-bg-test--advance 1)
         (should (equal '((count . 2)) (my/pet-bundled-test--values 'pacman)))
         (my/pet-bg-test--advance 21599)
         (should (= 1 calls))
         (my/pet-bg-test--advance 1)
         (should (= 2 calls)))))))

(ert-deftest p-m2-distinguishes-no-updates-errors-and-timeout ()
  (my/pet-bundled-test--with-pacman
   (my/pet-bundled-test--add-checkupdates)
   (my/pet-bundled-test--default-route)
   (let ((exit 2) late)
     (cl-letf (((symbol-function 'my/pet-job-process)
                (lambda (_ callback)
                  (if exit (funcall callback exit "数えない\n") (setq late callback)))))
       (my/pet-test--with '(jobs)
         (my/pet-bg-test--advance 300)
         (should (equal '((count . 0)) (my/pet-bundled-test--values 'pacman)))
         (should-not (gethash 'pacman my/pet--watchdog-job-failures))
         (setq exit 1)
         (my/pet-bg-test--advance 21600)
         (should (= 1 (car (gethash 'pacman my/pet--watchdog-job-failures))))
         (setq exit nil)
         (my/pet-bg-test--advance (+ 21600 59))
         (should (= 1 (car (gethash 'pacman my/pet--watchdog-job-failures))))
         (my/pet-bg-test--advance 1)
         (should (= 2 (car (gethash 'pacman my/pet--watchdog-job-failures))))
         (funcall late 0 "遅れた更新\n")
         (should (equal '((count . 0)) (my/pet-bundled-test--values 'pacman))))))))

(ert-deftest p-m3-missing-checkupdates-is-not-scheduled ()
  (my/pet-bundled-test--with-pacman
   (my/pet-bundled-test--default-route)
   (cl-letf (((symbol-function 'my/pet-job-process)
              (lambda (&rest _) (ert-fail "checkupdatesが無いのに外部コマンドを起動した"))))
     (my/pet-test--with '(jobs)
       (my/pet-bg-test--advance 300)
       (should-not (my/pet-bundled-test--values 'pacman))
       (should (= 0 (my/pet--job-runs (gethash 'pacman my/pet--jobs))))))))

(ert-deftest p-m4-offline-skips-command-and-retains-last-value ()
  (my/pet-bundled-test--with-pacman
   (my/pet-bundled-test--add-checkupdates)
   (my/pet-bundled-test--default-route)
   (let ((calls 0))
     (cl-letf (((symbol-function 'my/pet-job-process)
                (lambda (_ callback)
                  (cl-incf calls)
                  (funcall callback 0 "foo 1 -> 2\n"))))
       (my/pet-test--with '(jobs)
         (my/pet-bg-test--advance 300)
         (should (equal '((count . 1)) (my/pet-bundled-test--values 'pacman)))
         (my/pet-bundled-test--write
          my/pet-pacman-route-file
          (concat my/pet-bundled-test--route-header
                  "eth0\t00000000\t00000000\t0001\t0\t0\t0\t000000FF\n"
                  "eth0\t00000000\t0100000A\t0002\t0\t0\t0\t00000000\n"))
         (my/pet-bg-test--advance 21600)
         (should (= 1 calls))
         (should-not (gethash 'pacman my/pet--watchdog-job-failures))
         (should (equal '((count . 1)) (my/pet-bundled-test--values 'pacman))))))))

(ert-deftest p-m5-checkupdates-handles-sync-without-downloading-packages ()
  (my/pet-bundled-test--with-pacman
   (my/pet-bundled-test--add-checkupdates)
   (my/pet-bundled-test--default-route)
   (let (commands)
     (cl-letf (((symbol-function 'my/pet-job-process)
                (lambda (argv callback)
                  (push argv commands)
                  (funcall callback 2 ""))))
       (my/pet-test--with '(jobs)
         (my/pet-bg-test--advance 300)
         (should (equal (list (list my/pet-pacman-command "--nocolor"))
                        commands)))))))

(defvar my/pet-rules nil)

(defmacro my/pet-bundled-test--with-config (&rest body)
  `(let ((my/pet-jobs nil)
         (my/pet-rules nil)
         (features features))
     (cl-letf (((symbol-function 'use-package) (cons 'macro (lambda (&rest _) nil))))
       (load (expand-file-name "packages/init-pet.el" my/pet-test--root) nil t))
     ,@body))

(ert-deftest p-e1-configured-job-list-and-all-rules-load ()
  (my/pet-bundled-test--with-config
   (should (equal my/pet-jobs '(system disk reboot pacman)))
   (let ((my/pet--rules-source nil)
         (my/pet--parsed-rules nil)
         (my/pet--rule-since (make-hash-table :test #'equal))
         (my/pet--rule-error-functions
          (list (lambda (row reason) (ert-fail (list row reason))))))
     (my/pet--rules-reload)
     (should (equal (mapcar #'my/pet--rule-name my/pet--parsed-rules)
                    '(temp-danger temp-high mem-low cpu-busy disk-low reboot pacman-many))))))

(defmacro my/pet-bundled-test--with-temp-rules (&rest body)
  `(my/pet-bundled-test--with-config
    (my/pet-bundled-test--with-system
     (my/pet-bg-test--with-input
      (let ((sensor (expand-file-name "hwmon0/temp1_input" my/pet-system-hwmon-directory)))
        (my/pet-bundled-test--write (expand-file-name "hwmon0/name" my/pet-system-hwmon-directory)
                                   "coretemp")
        (my/pet-bundled-test--write my/pet-system-meminfo-file
                                   "MemTotal: 1000 kB\nMemAvailable: 500 kB\n")
        (my/pet-test--with '(jobs)
          (let ((my/pet-speech-gap 10))
            ,@body)))))))

(ert-deftest p-e2-sustained-ninety-speaks-high-then-ninety-seven-speaks-danger ()
  (my/pet-bundled-test--with-temp-rules
   (my/pet-bundled-test--write sensor "90000")
   (my/pet-bg-test--advance 69)
   (should-not my/pet-test--speech)
   (my/pet-bg-test--advance 1)
   (should (equal '(temp-high) (plist-get (my/pet-status) :alerts)))
   (should (equal '("あつい…(90℃)") my/pet-test--speech))
   (my/pet-bundled-test--write sensor "97000")
   (my/pet-bg-test--advance 60)
   (should (equal '(temp-danger) (plist-get (my/pet-status) :alerts)))
   (should (equal '("あつすぎる…！(97℃)" "あつい…(90℃)") my/pet-test--speech))))

(ert-deftest p-e3-cooling-switches-to-high-and-recovers-once ()
  (my/pet-bundled-test--with-temp-rules
   (my/pet-bundled-test--write sensor "97000")
   (my/pet-bg-test--advance 70)
   (should (equal '("あつすぎる…！(97℃)") my/pet-test--speech))
   (my/pet-bundled-test--write sensor "90000")
   (my/pet-bg-test--advance 60)
   (should (equal '(temp-high) (plist-get (my/pet-status) :alerts)))
   (should (equal '("あつい…(90℃)" "あつすぎる…！(97℃)") my/pet-test--speech))
   (my/pet-bundled-test--write sensor "60000")
   (my/pet-bg-test--advance 180)
   (should-not (plist-get (my/pet-status) :alerts))
   (should (equal '("ふぅ" "あつい…(90℃)" "あつすぎる…！(97℃)") my/pet-test--speech))))
