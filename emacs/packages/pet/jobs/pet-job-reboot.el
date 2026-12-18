;;; pet-job-reboot.el --- 実行中のカーネルのモジュールを確認する -*- lexical-binding: t; -*-

(require 'subr-x)
(require 'pet-jobs "pet/pet-jobs")

(defvar my/pet-reboot-osrelease-file "/proc/sys/kernel/osrelease")
(defvar my/pet-reboot-modules-directory "/usr/lib/modules")
(defvar my/pet-reboot-arch-release-file "/etc/arch-release")

(defun my/pet-reboot--release ()
  (condition-case nil
      (with-temp-buffer
        (insert-file-contents my/pet-reboot-osrelease-file)
        (let ((release (string-trim (buffer-string))))
          (when (string-match-p "\\`[[:alnum:]_+.-]+\\'" release)
            release)))
    (file-error nil)))

(defun my/pet-reboot--available ()
  (and (file-exists-p my/pet-reboot-arch-release-file)
       (when-let* ((release (my/pet-reboot--release)))
         (not (string-search "microsoft" (downcase release))))))

(defun my/pet-reboot--run (done)
  (if-let* ((release (my/pet-reboot--release)))
      (funcall done `((needed . ,(if (file-directory-p
                                      (expand-file-name release my/pet-reboot-modules-directory))
                                     0 1))))
    (funcall done nil "実行中のカーネルの版を読み取れません")))

(my/pet-define-job 'reboot :priority 3 :every 3600
                   :available #'my/pet-reboot--available :run #'my/pet-reboot--run)

(provide 'pet-job-reboot)
