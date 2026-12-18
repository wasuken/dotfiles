;;; pet-job-system.el --- CPU温度、メモリの空きとCPU使用率 -*- lexical-binding: t; -*-

(require 'subr-x)
(require 'seq)
(require 'pet-jobs "pet/pet-jobs")

(defvar my/pet-system-hwmon-directory "/sys/class/hwmon")
(defvar my/pet-system-thermal-directory "/sys/class/thermal")
(defvar my/pet-system-meminfo-file "/proc/meminfo")
(defvar my/pet-system-stat-file "/proc/stat")

(defun my/pet-system--read (file)
  (condition-case nil
      (with-temp-buffer
        (insert-file-contents file)
        (buffer-string))
    (file-error nil)))

(defun my/pet-system--files (directory pattern)
  (condition-case nil
      (directory-files directory t pattern t)
    (file-error nil)))

(defun my/pet-system--sensor-max (drivers name-file names pattern)
  (let (highest)
    (dolist (driver drivers highest)
      (when-let* ((name (my/pet-system--read (expand-file-name name-file driver)))
                  ((member (string-trim name) names)))
        (dolist (file (my/pet-system--files driver pattern))
          (when-let* ((text (my/pet-system--read file))
                      (value (string-trim text))
                      ((string-match-p "\\`-?[0-9]+\\'" value)))
            (let ((millidegrees (string-to-number value)))
              (setq highest (if highest (max highest millidegrees) millidegrees)))))))))

(defun my/pet-system--temp ()
  (when-let* ((millidegrees
               (or (my/pet-system--sensor-max
                    (my/pet-system--files my/pet-system-hwmon-directory "\\`hwmon[0-9]+\\'")
                    "name" '("coretemp" "k10temp" "zenpower") "\\`temp[0-9]+_input\\'")
                   (my/pet-system--sensor-max
                    (my/pet-system--files my/pet-system-thermal-directory "\\`thermal_zone[0-9]+\\'")
                    "type" '("x86_pkg_temp") "\\`temp\\'"))))
    (round millidegrees 1000)))

(defun my/pet-system--mem-free ()
  (when-let* ((text (my/pet-system--read my/pet-system-meminfo-file))
              ((string-match "^MemTotal:[ \t]+\\([0-9]+\\)" text))
              (total (string-to-number (match-string 1 text)))
              ((> total 0))
              ((string-match "^MemAvailable:[ \t]+\\([0-9]+\\)" text)))
    (round (* 100 (string-to-number (match-string 1 text))) total)))

(defun my/pet-system--cpu-sample ()
  (when-let* ((text (my/pet-system--read my/pet-system-stat-file))
              (line (car (split-string text "\n")))
              (fields (split-string line "[ \t]+" t))
              ((equal (car fields) "cpu"))
              (counters (seq-take (cdr fields) 8))
              ((>= (length counters) 4))
              ((cl-every (lambda (field) (string-match-p "\\`[0-9]+\\'" field)) counters)))
    ;; guestとguest_niceはuserとniceにも含まれる。
    (let ((ticks (mapcar #'string-to-number counters)))
      (cons (apply #'+ ticks) (+ (nth 3 ticks) (or (nth 4 ticks) 0))))))

(defun my/pet-system--cpu-percent (previous current)
  (when (and previous current)
    (let ((total (- (car current) (car previous)))
          (idle (- (cdr current) (cdr previous))))
      (when (and (> total 0) (<= 0 idle total))
        (round (* 100 (- total idle)) total)))))

(defun my/pet-system--available ()
  (or (file-exists-p my/pet-system-stat-file)
      (file-exists-p my/pet-system-meminfo-file)))

(let (previous)
  (my/pet-define-job
   'system :priority 8 :every 60 :available #'my/pet-system--available
   :run (lambda (done)
          (let* ((temp (my/pet-system--temp))
                 (mem (my/pet-system--mem-free))
                 (sample (my/pet-system--cpu-sample))
                 (cpu (my/pet-system--cpu-percent previous sample))
                 values)
            (when sample (setq previous sample))
            (when cpu (push (cons 'cpu-percent cpu) values))
            (when mem (push (cons 'mem-free-percent mem) values))
            (when temp (push (cons 'temp temp) values))
            (if (or values sample)
                (funcall done values)
              (funcall done nil "システムの値を読み取れません"))))))

(provide 'pet-job-system)
