;;; pet-git.el --- Magitのコミットに反応する -*- lexical-binding: t; -*-

(require 'pet-core "pet/pet-core")

(declare-function magit-gitdir "magit-git")
(declare-function magit-rev-parse "magit-git")

(defvar my/pet-git--last-head (make-hash-table :test #'equal))

(defun my/pet-git--committed ()
  ;; メッセージ確定と再描画の通知が重なっても、同じ作業ツリーのHEADは一度だけ扱う。
  (when-let* (((fboundp 'magit-gitdir))
              ((fboundp 'magit-rev-parse))
              (repo (magit-gitdir))
              (head (magit-rev-parse "HEAD"))
              ((not (equal head (gethash repo my/pet-git--last-head)))))
    (puthash repo head my/pet-git--last-head)
    (my/pet-react 'git 'happy "えらい" :cooldown 0)))

(defun my/pet-git--on ()
  (add-hook 'git-commit-post-finish-hook #'my/pet-git--committed)
  (add-hook 'magit-post-commit-hook #'my/pet-git--committed))

(defun my/pet-git--off ()
  (remove-hook 'git-commit-post-finish-hook #'my/pet-git--committed)
  (remove-hook 'magit-post-commit-hook #'my/pet-git--committed)
  (clrhash my/pet-git--last-head))

(my/pet-define-plugin 'git :on #'my/pet-git--on :off #'my/pet-git--off)

(provide 'pet-git)
