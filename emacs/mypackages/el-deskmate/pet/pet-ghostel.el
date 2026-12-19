;;; pet-ghostel.el --- Ghostelの仕事をペットに伝える -*- lexical-binding: t; -*-

(require 'pet-core "pet/pet-core")

(declare-function ghostel-foreground-pid "ghostel")

(defcustom my/pet-ghostel-ignored-commands
  '("vim" "nvim" "less" "man" "ssh" "tmux" "htop" "top" "codex" "claude")
  "作業として扱わないGhostelのコマンド名。"
  :group 'my/pet
  :type '(repeat string))

(defconst my/pet-ghostel--minimum 3)
(defvar my/pet-ghostel--source nil)
(defvar my/pet-ghostel--jobs (make-hash-table :test #'eq))
(defvar my/pet-ghostel--pending nil)

(cl-defstruct (my/pet-ghostel--job (:constructor my/pet-ghostel--make-job))
  start timer id ignored)

(defun my/pet-ghostel--announce (job)
  (let ((id (symbol-name (gensym "ghostel-"))))
    (setf (my/pet-ghostel--job-id job) id)
    (my/pet-emit-source my/pet-ghostel--source 'started id)))

(defun my/pet-ghostel--check (buffer job)
  (when (and (buffer-live-p buffer) (eq (gethash buffer my/pet-ghostel--jobs) job))
    (setf (my/pet-ghostel--job-timer job) nil)
    (let ((command (with-current-buffer buffer
                     (when-let* (((fboundp 'ghostel-foreground-pid))
                                 (pid (ghostel-foreground-pid)))
                       (alist-get 'comm (process-attributes pid))))))
      (if (member command my/pet-ghostel-ignored-commands)
          (setf (my/pet-ghostel--job-ignored job) t)
        (my/pet-ghostel--announce job)))))

(defun my/pet-ghostel--start (buffer)
  (when (and (buffer-live-p buffer) (not (gethash buffer my/pet-ghostel--jobs)))
    (let ((job (my/pet-ghostel--make-job :start (float-time))))
      (puthash buffer job my/pet-ghostel--jobs)
      (with-current-buffer buffer
        (add-hook 'kill-buffer-hook #'my/pet-ghostel--killed nil t))
      (setf (my/pet-ghostel--job-timer job)
            (run-at-time my/pet-ghostel--minimum nil #'my/pet-ghostel--check buffer job)))))

(defun my/pet-ghostel--forget (buffer job)
  (remhash buffer my/pet-ghostel--jobs)
  (when-let* ((timer (my/pet-ghostel--job-timer job)))
    (cancel-timer timer))
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (remove-hook 'kill-buffer-hook #'my/pet-ghostel--killed t))))

(defun my/pet-ghostel--finish (buffer status &optional killed)
  (when-let* ((job (gethash buffer my/pet-ghostel--jobs)))
    (my/pet-ghostel--forget buffer job)
    (when (and (not (my/pet-ghostel--job-ignored job))
               (or (my/pet-ghostel--job-id job)
                   (and (not killed)
                        (>= (- (float-time) (my/pet-ghostel--job-start job))
                            my/pet-ghostel--minimum))))
      (let (timer)
        (setq timer
              (run-at-time
               0 nil
               (lambda ()
                 (setq my/pet-ghostel--pending (delq timer my/pet-ghostel--pending))
                 (unless (my/pet-ghostel--job-id job)
                   (my/pet-ghostel--announce job))
                 (my/pet-emit-source my/pet-ghostel--source
                               (cond ((or (null status) (eql status 130)) 'cancelled)
                                     ((eql status 0) 'finished)
                                     (t 'failed))
                               (my/pet-ghostel--job-id job)))))
        (push timer my/pet-ghostel--pending)))))

(defun my/pet-ghostel--killed ()
  (my/pet-ghostel--finish (current-buffer) nil t))

(defun my/pet-ghostel--on ()
  (setq my/pet-ghostel--source (my/pet-open-source "ghostel"))
  (add-hook 'ghostel-command-start-functions #'my/pet-ghostel--start)
  (add-hook 'ghostel-command-finish-functions #'my/pet-ghostel--finish))

(defun my/pet-ghostel--off ()
  (remove-hook 'ghostel-command-start-functions #'my/pet-ghostel--start)
  (remove-hook 'ghostel-command-finish-functions #'my/pet-ghostel--finish)
  (maphash #'my/pet-ghostel--forget my/pet-ghostel--jobs)
  (mapc #'cancel-timer my/pet-ghostel--pending)
  (setq my/pet-ghostel--pending nil)
  (my/pet-close-source my/pet-ghostel--source)
  (setq my/pet-ghostel--source nil))

(my/pet-define-plugin 'ghostel :on #'my/pet-ghostel--on :off #'my/pet-ghostel--off)

(provide 'pet-ghostel)
