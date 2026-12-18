;;; pet-top.el --- ペットのジョブと発話を一覧にする -*- lexical-binding: t; -*-

(require 'subr-x)
(require 'tabulated-list)
(require 'pet-jobs "pet/pet-jobs")

(defconst my/pet--top-buffer "*Pet Jobs*")
(defvar-local my/pet--top-timer nil)

(defun my/pet--top-line (text)
  (replace-regexp-in-string "[\r\n]+" " / " text))

(defun my/pet--top-stop-timer ()
  (when my/pet--top-timer
    (cancel-timer my/pet--top-timer)
    (setq my/pet--top-timer nil)))

(defun my/pet--top-auto-refresh (buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (if (get-buffer-window buffer t)
          (my/pet--top-refresh)
        (my/pet--top-stop-timer)))))

(defun my/pet--top-start-timer ()
  (unless my/pet--top-timer
    (setq my/pet--top-timer
          (run-at-time 2 2 #'my/pet--top-auto-refresh (current-buffer)))))

(defun my/pet--top-sync (active)
  (when-let* ((buffer (get-buffer my/pet--top-buffer)))
    (with-current-buffer buffer
      (when (derived-mode-p 'my/pet--top-mode)
        (my/pet--top-refresh)
        (if (and active (get-buffer-window buffer t))
            (my/pet--top-start-timer)
          (my/pet--top-stop-timer))))))

(defun my/pet--top-reason (job)
  (or (my/pet--job-reason job)
      (my/pet--job-quarantine job)
      my/pet--jobs-stop-reason))

(defun my/pet--top-row (job now running waiting)
  (let* ((name (my/pet--job-name job))
         (priority (my/pet--job-priority job))
         (reason (my/pet--top-reason job))
         (entry (cl-find name waiting :key #'my/pet--entry-name))
         (wait (and entry (max 0 (- now (my/pet--entry-queued entry)))))
         (late (and wait (> priority 0) (> wait (my/pet--job-every job))))
         (completed (my/pet--job-completed job))
         (failures (car (gethash name my/pet--watchdog-job-failures)))
         (value (assq name my/pet--job-values)))
    (list name
          (vector (if late (propertize (format "⚠ %s" name) 'face 'warning) (format "%s" name))
                  (number-to-string priority)
                  (cond (reason "停止") ((eq name running) "実行中") (entry "待ち") (t "定期待機"))
                  (if wait (format "%.1f秒" wait) "—")
                  (number-to-string (my/pet--job-runs job))
                  (number-to-string (gethash name (my/pet--queue-skipped my/pet--job-queue) 0))
                  (number-to-string (or failures 0))
                  (if (> completed 0) (format "%.1f秒" (/ (my/pet--job-elapsed job) completed)) "—")
                  (if value
                      (let ((print-escape-newlines t) (print-circle t))
                        (prin1-to-string (cdr value)))
                    "—")
                  (if reason (my/pet--top-line reason) "")))))

(defun my/pet--top-refresh ()
  "ジョブと発話の一覧を更新する。"
  (interactive)
  (let* ((history (text-property-any (point-min) (point-max) 'my/pet--top-history t))
         (history-line (and history (>= (point) history) (count-lines history (line-beginning-position))))
         (column (current-column))
         (now (float-time))
         (active (and my/pet--job-queue (my/pet--queue-current my/pet--job-queue)))
         (running (and active (my/pet--entry-name active)))
         (waiting (and my/pet--job-queue (my/pet--queue-waiting my/pet--job-queue)))
         (jobs (and my/pet--jobs (hash-table-values my/pet--jobs))))
    (setq jobs
          (sort jobs (lambda (a b)
                       (let ((pa (my/pet--job-priority a)) (pb (my/pet--job-priority b)))
                         (if (= pa pb)
                             (string-lessp (format "%s" (my/pet--job-name a))
                                           (format "%s" (my/pet--job-name b)))
                           (> pa pb))))))
    (setq tabulated-list-entries
          (mapcar (lambda (job) (my/pet--top-row job now running waiting)) jobs)
          mode-line-process
          (format "  待ち %d   実行中 %s   直近1時間の稼働率 %.1f%%%%"
                  (my/pet--jobs-waiting) (or running "—") (my/pet--jobs-busy-percent now)))
    (force-mode-line-update)
    (tabulated-list-print t)
    (let ((history-start (point-max)))
      (save-excursion
        (let ((inhibit-read-only t))
          (goto-char history-start)
          (insert "\n" (propertize "最近の発話" 'face 'bold) "\n")
          (dolist (spoken my/pet--speech-history)
            (pcase-let ((`(,time ,priority ,_state ,text) spoken))
              (insert (format "%s  %2d  %s\n" (format-time-string "%H:%M:%S" time)
                              priority (my/pet--top-line text)))))
          (put-text-property history-start (point) 'my/pet--top-history t)))
      (when history-line
        (goto-char history-start)
        (forward-line history-line)
        (move-to-column column)))
    (set-buffer-modified-p nil)))

(defun my/pet--top-run-at-point ()
  "行のジョブをすぐに行列へ入れる。"
  (interactive)
  (let* ((name (tabulated-list-get-id))
         (job (and name my/pet--jobs (gethash name my/pet--jobs))))
    (unless job (user-error "ジョブの行を選んでください"))
    (when-let* ((reason (my/pet--top-reason job)))
      (user-error "%s: %s" name reason))
    (my/pet--job-enqueue job)
    (my/pet--top-refresh)))

(defun my/pet--top-quit ()
  "一覧を閉じて更新タイマーを止める。"
  (interactive)
  (quit-window t))

(defvar-keymap my/pet--top-mode-map
  :parent tabulated-list-mode-map
  "g" #'my/pet--top-refresh
  "q" #'my/pet--top-quit
  "r" #'my/pet--top-run-at-point)

(define-derived-mode my/pet--top-mode tabulated-list-mode "ペットジョブ"
  "ペットのバックグラウンドジョブを表示する。"
  (setq tabulated-list-format
        [("ジョブ" 16 nil) ("優先度" 7 nil) ("状態" 9 nil) ("待ち時間" 9 nil)
         ("実行" 6 nil) ("飛ばし" 7 nil) ("失敗" 6 nil) ("平均時間" 9 nil)
         ("最後の値" 20 nil) ("停止理由" 20 nil)]
        truncate-lines t
        revert-buffer-function (lambda (&rest _) (my/pet--top-refresh)))
  (buffer-disable-undo)
  (tabulated-list-init-header)
  (add-hook 'kill-buffer-hook #'my/pet--top-stop-timer nil t)
  (add-hook 'change-major-mode-hook #'my/pet--top-stop-timer nil t))

(defun my/pet-top ()
  "ペットのジョブの一覧を開く。"
  (interactive)
  (pop-to-buffer (get-buffer-create my/pet--top-buffer))
  (unless (derived-mode-p 'my/pet--top-mode)
    (my/pet--top-mode))
  (my/pet--top-refresh)
  (my/pet--top-start-timer))

(provide 'pet-top)
