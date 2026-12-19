;;; pet-jobs.el --- バックグラウンドジョブの登録と実行 -*- lexical-binding: t; -*-

(require 'pet-core "pet/pet-core")
(require 'pet-rules "pet/pet-rules")

(defvar my/pet-jobs)

(defconst my/pet--bundled-jobs-directory
  (expand-file-name "jobs/" (file-name-directory load-file-name)))

(cl-defstruct (my/pet--job (:constructor my/pet--make-job))
  name (priority 5) every delay timeout available run timer reason quarantine
  (runs 0) (completed 0) (elapsed 0.0))

(cl-defstruct (my/pet--job-run (:constructor my/pet--make-job-run))
  job entry started timeout processes)

(defvar my/pet--job-definitions (make-hash-table :test #'eq))
(defvar my/pet--jobs nil)
(defvar my/pet--job-queue nil)
(defvar my/pet--jobs-mode 'stopped)
(defvar my/pet--jobs-stop-reason nil)
(defvar my/pet--current-run nil)
(defvar my/pet--process-context nil)
(defvar my/pet--job-values nil)
(defvar my/pet--job-busy-spans nil)
(defvar my/pet--job-result-functions nil)

(cl-defun my/pet-define-job (name &key (priority 5) every (delay 10) (timeout 30)
                                 available run)
  "NAMEのジョブを登録する。
初回のDELAY秒後からEVERY秒ごとに、優先度PRIORITYで並ぶ。
AVAILABLEがあれば、起動時に引数なしで呼び、非nilなら有効にする。
RUNはDONEを受け取り、値のalistかnilと失敗理由を渡す。
外部コマンドには `my/pet-job-process' を使う。TIMEOUTは実行の制限秒数。"
  (unless (and name (symbolp name) (not (eq name 'idle))
               (equal (symbol-name name) (file-name-nondirectory (symbol-name name)))
               (numberp every) (> every 0) (numberp delay) (>= delay 0)
               (numberp timeout) (> timeout 0)
               (or (null available) (functionp available)) (functionp run))
    (error "ペットのジョブ %S の定義が不正です" name))
  (puthash name (my/pet--make-job :name name :priority (my/pet--priority 'job name priority)
                                  :every every :delay delay :timeout timeout
                                  :available available :run run)
           my/pet--job-definitions))

(defun my/pet--job-load (name)
  (unless (and name (symbolp name)
               (equal (symbol-name name) (file-name-nondirectory (symbol-name name))))
    (error "ペットのジョブ名が不正です: %S" name))
  (let* ((filename (format "pet-job-%s.el" name))
         (local (locate-user-emacs-file (concat "pet/jobs/" filename)))
         (bundled (expand-file-name filename my/pet--bundled-jobs-directory))
         (file (cond ((file-exists-p local) local)
                     ((file-exists-p bundled) bundled))))
    (let ((my/pet--job-definitions (if file (make-hash-table :test #'eq)
                                    my/pet--job-definitions)))
      (when file (load file nil t t))
      (if-let* ((job (gethash name my/pet--job-definitions)))
          (copy-my/pet--job job)
        (error "ペットのジョブ %s の定義が見つかりません" name)))))

(defun my/pet--job-release-process (process buffer)
  (when (process-live-p process)
    (set-process-sentinel process #'ignore)
    (delete-process process))
  (when (buffer-live-p buffer)
    (kill-buffer buffer)))

(defun my/pet--job-cleanup-run (run)
  (when-let* ((timer (my/pet--job-run-timeout run)))
    (cancel-timer timer))
  (dolist (resource (my/pet--job-run-processes run))
    (my/pet--job-release-process (car resource) (cdr resource)))
  (setf (my/pet--job-run-processes run) nil))

(defun my/pet--job-record-time (run)
  (let* ((job (my/pet--job-run-job run))
         (start (my/pet--job-run-started run))
         (end (float-time)))
    (cl-incf (my/pet--job-completed job))
    (cl-incf (my/pet--job-elapsed job) (max 0 (- end start)))
    (unless (eq (my/pet--job-name job) 'idle)
      (when (> end start)
        (push (cons start end) my/pet--job-busy-spans))
      (setq my/pet--job-busy-spans
            (cl-delete-if (lambda (span) (<= (cdr span) (- end 3600)))
                          my/pet--job-busy-spans)))))

(defun my/pet--jobs-busy-percent (now)
  (let* ((since (- now 3600))
         (run my/pet--current-run)
         (busy (if (and run (not (eq (my/pet--job-name (my/pet--job-run-job run)) 'idle)))
                   (max 0 (- now (max since (my/pet--job-run-started run))))
                 0)))
    (dolist (span my/pet--job-busy-spans)
      (cl-incf busy (max 0 (- (min now (cdr span)) (max since (car span))))))
    (* 100.0 (/ (min 3600 busy) 3600.0))))

(defun my/pet--job-done (run values &optional reason)
  (when (eq run my/pet--current-run)
    ;; 片付け中にセンチネルが呼ばれても、この実行の結果は受け取らない。
    (setq my/pet--current-run nil)
    (let ((queue my/pet--job-queue))
      (unwind-protect
          (progn
            (my/pet--job-record-time run)
            (my/pet--job-cleanup-run run)
            (let* ((job (my/pet--job-run-job run))
                   (name (my/pet--job-name job)))
              (unless (eq name 'idle)
                (unless (or reason (and (proper-list-p values)
                                        (cl-every (lambda (value)
                                                    (and (consp value) (symbolp (car value))))
                                                  values)))
                  (setq reason "結果がalistではありません"))
                (unless reason
                  (setf (alist-get name my/pet--job-values) values)
                  (my/pet--rules-evaluate name values (my/pet--job-priority job)))
                (my/pet--watchdog-result name reason)
              (run-hook-with-args 'my/pet--job-result-functions job values reason))))
        (my/pet--queue-finish queue (my/pet--job-run-entry run))))))

(defun my/pet--job-execute (job entry)
  (let* ((run (my/pet--make-job-run :job job :entry entry :started (float-time)))
         (my/pet--process-context run))
    (setq my/pet--current-run run)
    (cl-incf (my/pet--job-runs job))
    (setf (my/pet--job-run-timeout run)
          (run-at-time (my/pet--job-timeout job) nil #'my/pet--job-done
                       run nil "時間切れ"))
    (condition-case err
        (funcall (my/pet--job-run job) (apply-partially #'my/pet--job-done run))
      (error (my/pet--job-done run nil (error-message-string err))))))

(defun my/pet--job-process-sentinel (run callback process _event)
  (when (and (eq run my/pet--current-run) (not (process-live-p process)))
    (when-let* ((resource (assq process (my/pet--job-run-processes run))))
      (let* ((buffer (cdr resource))
             (output (if (buffer-live-p buffer)
                         (with-current-buffer buffer (buffer-string))
                       ""))
             (my/pet--process-context run))
        (setf (my/pet--job-run-processes run) (delq resource (my/pet--job-run-processes run)))
        (my/pet--job-release-process process buffer)
        (condition-case err
            (funcall callback (process-exit-status process) output)
          (error (my/pet--job-done run nil (error-message-string err))))))))

(defun my/pet-job-process (argv callback)
  "ジョブの実行関数かコールバックからARGVを非同期で起動する。
CALLBACKに終了コードと出力文字列を渡す。"
  (let ((run my/pet--process-context))
    (unless (and run (eq run my/pet--current-run))
      (user-error "ペットのジョブの実行中に使ってください"))
    (let ((buffer (generate-new-buffer " *pet job output*"))
          process)
      (unwind-protect
          (progn
            (setq process
                  (make-process :name "pet-job" :buffer buffer :command argv
                                :connection-type 'pipe :noquery t
                                :sentinel (apply-partially #'my/pet--job-process-sentinel
                                                          run callback)))
            (push (cons process buffer) (my/pet--job-run-processes run))
            process)
        (unless process
          (kill-buffer buffer))))))

(defun my/pet--job-enqueue (job)
  (when (and (eq my/pet--jobs-mode 'ok)
             (not (or (my/pet--job-reason job) (my/pet--job-quarantine job))))
    (let ((entry (my/pet--queue-add my/pet--job-queue
                                    (my/pet--job-name job) (my/pet--job-priority job)
                                    (apply-partially #'my/pet--job-execute job))))
      (when (my/pet--entry-p entry)
        (my/pet--watchdog-backlog
         (cl-count-if-not (lambda (waiting) (eq (my/pet--entry-name waiting) 'idle))
                          (my/pet--queue-waiting my/pet--job-queue)))))))

(defun my/pet--job-schedule (job)
  (setf (my/pet--job-timer job)
        (run-at-time (my/pet--job-delay job) (my/pet--job-every job)
                     #'my/pet--job-enqueue job)))

(defun my/pet--job-unschedule (job)
  (when-let* ((timer (my/pet--job-timer job)))
    (cancel-timer timer)
    (setf (my/pet--job-timer job) nil)))

(defun my/pet--quarantine-job (name reason)
  (let ((job (gethash name my/pet--jobs)))
    (setf (my/pet--job-quarantine job) reason)
    (my/pet--job-unschedule job)
    (my/pet--rules-forget name)))

(defun my/pet--jobs-on ()
  (my/pet--rules-reset)
  (my/pet--rules-reload)
  (setq my/pet--job-queue (my/pet--make-queue)
        my/pet--jobs (make-hash-table :test #'eq)
        my/pet--job-values nil
        my/pet--job-busy-spans nil)
  (puthash 'idle (my/pet--make-job :name 'idle :priority 0 :delay 60 :every 60 :timeout 30
                                   :run (lambda (done) (funcall done nil)))
           my/pet--jobs)
  (dolist (name (delete-dups (copy-sequence (bound-and-true-p my/pet-jobs))))
    (unless (eq name 'idle)
      (let (job)
        (condition-case err
            (progn
              (setq job (my/pet--job-load name))
              (when (and (my/pet--job-available job)
                         (not (funcall (my/pet--job-available job))))
                (setf (my/pet--job-reason job) "この環境では利用できません")))
          (error
           (unless job (setq job (my/pet--make-job :name name)))
           (setf (my/pet--job-reason job) (error-message-string err))
           (my/pet--watchdog-problem (format "ジョブ %s" name) (my/pet--job-reason job))))
        (puthash name job my/pet--jobs))))
  (my/pet-start-jobs))

(defun my/pet--jobs-halt (mode reason)
  (setq my/pet--jobs-mode mode my/pet--jobs-stop-reason reason)
  (when my/pet--jobs
    (maphash (lambda (_ job) (my/pet--job-unschedule job)) my/pet--jobs))
  (when my/pet--job-queue
    (my/pet--queue-clear my/pet--job-queue))
  (when-let* ((run my/pet--current-run))
    (setq my/pet--current-run nil)
    (my/pet--job-record-time run)
    (my/pet--job-cleanup-run run))
  (my/pet--rules-forget))

(defun my/pet--jobs-off ()
  (my/pet--jobs-halt 'stopped "ペットが停止しています")
  (my/pet--rules-reset)
  (my/pet--watchdog-reset)
  (setq my/pet--jobs nil my/pet--job-queue nil my/pet--job-values nil
        my/pet--job-busy-spans nil))

(defun my/pet-stop-jobs ()
  "実行中および待機中のジョブをすべて止める。"
  (interactive)
  (my/pet--jobs-halt 'stopped "手動で停止"))

(defun my/pet-start-jobs ()
  "ジョブを再開し、失敗回数をリセットする。"
  (interactive)
  (unless my/pet--jobs
    (user-error "ペットの jobs プラグインが動いていません"))
  (my/pet--watchdog-reset)
  (setq my/pet--jobs-mode 'ok my/pet--jobs-stop-reason nil)
  (maphash
   (lambda (name job)
     (setf (my/pet--job-quarantine job) nil)
     (cond
      ((eq name 'idle)
       (my/pet--queue-start-idle my/pet--job-queue (apply-partially #'my/pet--job-execute job)))
      ((not (or (my/pet--job-reason job) (my/pet--job-timer job)))
       (my/pet--job-schedule job))))
   my/pet--jobs))

(defun my/pet--report-rule-error (row reason)
  (my/pet--watchdog-problem (format "ルール %s" (or (car-safe row) row)) reason))

(defun my/pet--jobs-waiting ()
  (if my/pet--job-queue
      (cl-count-if (lambda (entry) (> (my/pet--entry-priority entry) 0))
                   (my/pet--queue-waiting my/pet--job-queue))
    0))

(defun my/pet-status ()
  "ジョブの状態、待ち件数、通知中のルール名、最後の値を返す。"
  (list :mode my/pet--jobs-mode :waiting (my/pet--jobs-waiting)
        :alerts (and my/pet--jobs (my/pet--rules-alerts)) :values (copy-tree my/pet--job-values)))

(add-hook 'my/pet--rule-error-functions #'my/pet--report-rule-error)
(add-hook 'my/pet--rule-speech-functions #'my/pet--speech-enqueue)

(my/pet-define-plugin 'jobs :on #'my/pet--jobs-on :off #'my/pet--jobs-off)

(provide 'pet-jobs)
