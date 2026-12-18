;;; pet-job-pacman.el --- 利用できる更新の件数を調べる -*- lexical-binding: t; -*-

(require 'pet-jobs "pet/pet-jobs")

(defvar my/pet-pacman-command "checkupdates")
(defvar my/pet-pacman-route-file "/proc/net/route")

(defun my/pet-pacman--online-p ()
  (condition-case nil
      (with-temp-buffer
        (insert-file-contents my/pet-pacman-route-file)
        (cl-some (lambda (line)
                   (pcase (split-string line "[ \t]+" t)
                     (`(,_ "00000000" ,_ ,flags ,_ ,_ ,_ "00000000" . ,_)
                      (not (zerop (logand 1 (string-to-number flags 16)))))))
                 (split-string (buffer-string) "\n" t)))
    (file-error nil)))

(defun my/pet-pacman--run (done)
  (if (my/pet-pacman--online-p)
      (my/pet-job-process
       (list my/pet-pacman-command "--nocolor")
       (lambda (code output)
         (pcase code
           (0 (funcall done `((count . ,(length (split-string output "\n" t "[[:space:]]+"))))))
           (2 (funcall done '((count . 0))))
           (_ (funcall done nil (format "checkupdatesの終了コード: %s" code))))))
    (funcall done (alist-get 'pacman (plist-get (my/pet-status) :values)))))

(my/pet-define-job 'pacman :priority 2 :every (* 6 3600) :delay 300 :timeout 60
                   :available (lambda () (executable-find my/pet-pacman-command))
                   :run #'my/pet-pacman--run)

(provide 'pet-job-pacman)
