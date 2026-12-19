;;; pet-job-disk.el --- ルートファイルシステムの空き容量 -*- lexical-binding: t; -*-

(require 'pet-jobs "pet/pet-jobs")

(defvar my/pet-disk-path "/")

(defun my/pet-disk--run (done)
  (pcase (file-system-info my/pet-disk-path)
    (`(,(and total (pred numberp)) ,_ ,(and available (pred numberp)))
     (if (> total 0)
         (funcall done `((free-percent . ,(floor (* 100 available) total))))
       (funcall done nil "ファイルシステムの容量が0です")))
    (_ (funcall done nil "ファイルシステムの空き容量を読み取れません"))))

(my/pet-define-job 'disk :priority 7 :every 600 :run #'my/pet-disk--run)

(provide 'pet-job-disk)
