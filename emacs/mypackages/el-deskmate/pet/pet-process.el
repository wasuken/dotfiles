;;; pet-process.el --- 子プロセスをペットに伝える -*- lexical-binding: t; -*-

(require 'seq)
(require 'pet-core "pet/pet-core")

(defcustom my/pet-process-interval 0.5
  "プロセスを見に行く間隔(秒)。"
  :group 'my/pet
  :type 'number)

(defcustom my/pet-process-min-seconds 3
  "この秒数以上続いたプロセスにだけ反応する。"
  :group 'my/pet
  :type 'number)

(defcustom my/pet-process-watch-names '("\\`git\\'" "\\`git<")
  "裏方扱いでも必ず反応するプロセス名の正規表現。"
  :group 'my/pet
  :type '(repeat regexp))

(defcustom my/pet-process-ignored-names
  '("lsp" "language-server" "eglot" "jsonrpc" "copilot" "mozc"
    "ispell" "aspell" "hunspell" "flymake" "flycheck")
  "無視するプロセス名の正規表現。"
  :group 'my/pet
  :type '(repeat regexp))

(defcustom my/pet-process-ignored-modes
  '(comint-mode term-mode eat-mode vterm-mode ghostel-mode)
  "このモードのバッファに付いたプロセス(シェルやREPL)は無視する。
`async-shell-command' の出力バッファは例外で、反応する。"
  :group 'my/pet
  :type '(repeat symbol))

(defun my/pet-process--match-p (name regexps)
  "NAMEがREGEXPSのどれかに当たれば非nil。"
  (seq-some (lambda (regexp) (string-match-p regexp name)) regexps))

(defun my/pet-process--watch-p (process)
  "PROCESSに反応すべきなら非nil。"
  (let* ((name (process-name process))
         (buffer (process-buffer process))
         (mode (and (buffer-live-p buffer)
                    (buffer-local-value 'major-mode buffer))))
    (and (eq (process-type process) 'real)
         ;; compile/grepはelpet本体の担当
         (not (and mode (provided-mode-derived-p mode 'compilation-mode)))
         (or (my/pet-process--match-p name my/pet-process-watch-names)
             (and
              ;; 終了時に確認しないプロセスは、ほぼパッケージの裏方
              (process-query-on-exit-flag process)
              (not (my/pet-process--match-p name my/pet-process-ignored-names))
              (or (null mode)
                  (provided-mode-derived-p mode 'shell-command-mode)
                  (not (apply #'provided-mode-derived-p mode
                              my/pet-process-ignored-modes))))))))

(cl-defstruct (my/pet-process--job (:constructor my/pet-process--make-job))
  start sentinel end result id)

(defvar my/pet-process--timer nil)
(defvar my/pet-process--source nil)
(defvar my/pet-process--jobs (make-hash-table :test #'eq))
(defvar my/pet-process--failures nil)

(defconst my/pet-process--constructors '(make-process start-process start-file-process))

(defun my/pet-process--result (process)
  (cond ((not (eq (process-status process) 'exit)) 'cancelled)
        ((zerop (process-exit-status process)) 'finished)
        (t 'failed)))

(defun my/pet-process--sentinel (process event)
  (let ((job (gethash process my/pet-process--jobs)))
    (when (and job (not (my/pet-process--job-end job)) (not (process-live-p process)))
      (setf (my/pet-process--job-end job) (float-time)
            (my/pet-process--job-result job) (my/pet-process--result process)))
    (when-let* ((sentinel (and job (my/pet-process--job-sentinel job))))
      (funcall sentinel process event))))

(defun my/pet-process--set-sentinel (original process sentinel)
  (let ((job (and (processp process) (gethash process my/pet-process--jobs)))
        (installed (funcall original process sentinel)))
    ;; nilで標準のセンチネルに戻す場合も、呼び出し側から見える値を保つ。
    (when job
      (setf (my/pet-process--job-sentinel job) installed)
      (funcall original process #'my/pet-process--sentinel))
    installed))

(defun my/pet-process--get-sentinel (original process)
  (let ((job (and (processp process) (gethash process my/pet-process--jobs))))
    (if job (my/pet-process--job-sentinel job) (funcall original process))))

(defun my/pet-process--track (process)
  (when (and (processp process)
             (eq (process-type process) 'real)
             (process-live-p process)
             (not (gethash process my/pet-process--jobs)))
    (let ((job (my/pet-process--make-job :start (float-time)
                                         :sentinel (process-sentinel process))))
      (set-process-sentinel process #'my/pet-process--sentinel)
      (puthash process job my/pet-process--jobs)))
  process)

(defun my/pet-process--forget (process job)
  (remhash process my/pet-process--jobs)
  (set-process-sentinel process (my/pet-process--job-sentinel job)))

(defun my/pet-process--tick ()
  (let ((now (float-time))
        working)
    (maphash
     (lambda (process job)
       (let* ((end (my/pet-process--job-end job))
              (id (my/pet-process--job-id job))
              (long-enough (>= (- (or end now) (my/pet-process--job-start job))
                               my/pet-process-min-seconds)))
         (when (and (not id) long-enough (my/pet-process--watch-p process))
           (setq id (symbol-name (gensym "process-")))
           (setf (my/pet-process--job-id job) id)
           (my/pet-emit-source my/pet-process--source 'started id))
         (cond
          (end
           (my/pet-process--forget process job)
           (when id
             (let ((result (my/pet-process--job-result job)))
               ;; elpetは作業中より失敗を優先するので、全件が終わってから失敗を伝える。
               (if (eq result 'failed)
                   (push id my/pet-process--failures)
                 (my/pet-emit-source my/pet-process--source result id)))))
          (id (setq working t))
          (long-enough (my/pet-process--forget process job)))))
     my/pet-process--jobs)
    (unless working
      (dolist (id (nreverse my/pet-process--failures))
        (my/pet-emit-source my/pet-process--source 'failed id))
      (setq my/pet-process--failures nil))))

(defun my/pet-process--on ()
  (setq my/pet-process--source (my/pet-open-source "process"))
  ;; 作成時刻と終了通知を記録して、ポーリングの間だけで終わった仕事も拾う。
  (advice-add 'set-process-sentinel :around #'my/pet-process--set-sentinel)
  (advice-add 'process-sentinel :around #'my/pet-process--get-sentinel)
  (dolist (command my/pet-process--constructors)
    (advice-add command :filter-return #'my/pet-process--track))
  (setq my/pet-process--timer
        (run-at-time my/pet-process-interval my/pet-process-interval
                     #'my/pet-process--tick)))

(defun my/pet-process--off ()
  (when my/pet-process--timer
    (cancel-timer my/pet-process--timer)
    (setq my/pet-process--timer nil))
  (dolist (command my/pet-process--constructors)
    (advice-remove command #'my/pet-process--track))
  (maphash #'my/pet-process--forget my/pet-process--jobs)
  (advice-remove 'set-process-sentinel #'my/pet-process--set-sentinel)
  (advice-remove 'process-sentinel #'my/pet-process--get-sentinel)
  (setq my/pet-process--failures nil)
  (my/pet-close-source my/pet-process--source)
  (setq my/pet-process--source nil))

(my/pet-define-plugin 'process :on #'my/pet-process--on :off #'my/pet-process--off)

(provide 'pet-process)
