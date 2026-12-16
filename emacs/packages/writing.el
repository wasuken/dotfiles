;;; writing.el --- Writing and note-taking -*- lexical-binding: t; -*-

;;; Commentary:
;; Denote, Org, Markdown等のメモ・執筆関連設定

;;; Code:

;; Denote - メモ管理
(use-package denote
  :config
  (setq denote-directory (expand-file-name "~/denote/"))
  (setq denote-file-type 'markdown-yaml)
  (setq denote-known-keywords '("note" "intel" "log" "project" "idea" "tech"))
  (setq denote-date-format "%Y%m%dT%H%M%S")

  ;; Denoteディレクトリ全体をripgrepで検索
  (defun my/denote-grep (regexp)
    "Denoteディレクトリ全体をripgrepで検索."
    (interactive "sSearch denote notes: ")
    (consult-ripgrep denote-directory regexp))

  :bind
  (("C-c n n" . denote)
   ("C-c n f" . denote-open-or-create)
   ("C-c n i" . denote-link)
   ("C-c n b" . denote-backlinks)
   ("C-c n g" . my/denote-grep)))

;; Denote拡張 - ライフサイクル管理(limit判定・期限一覧・空ファイルレビュー・振り分け)
(use-package denote-lifecycle
  :straight (:host github :repo "wasuken/denote-lifecycle")
  :after denote
  :commands (denote-lifecycle-list
             denote-lifecycle-review-empty
             denote-lifecycle-distribute)
  :custom
  (denote-lifecycle-default-limit 7)
  (denote-lifecycle-category-limits '(("idea" . 30) ("project" . 90) ("log" . 3)))
  (denote-lifecycle-distribution-rules
   '((denote-lifecycle-active-p . "active")
     (denote-lifecycle-old-p    . denote-fossil-intake)))
  :bind
  ("C-c n l" . denote-lifecycle-list)
  ("C-c n r" . denote-lifecycle-review-empty))

(use-package denote-fossil
  :straight (:host github :repo "wasuken/denote-fossil")
  :after denote
  :commands (denote-fossil-scan-stale
             denote-fossil-demote
             denote-fossil-demote-stale
             denote-fossil-search)
  :custom
  (denote-fossil-directory (expand-file-name "~/denote-fossil/"))
  (denote-fossil-threshold-days 30)
  :config
  (add-hook 'find-file-hook #'denote-fossil--log-access)
  :bind
  ("C-c n z" . denote-fossil-search))

(require 'init-markdown)

;; Markdownをブラウザでプレビュー(marked + mermaid、保存で自動更新)
;; 実体: ~/.emacs.d/md-preview/{server.py,viewer.html}
;; キー: C-c C-c b (標準の C-c C-c p = cmark プレビューも残す)
(defvar my/md-preview-dir (expand-file-name "md-preview/" user-emacs-directory))
(defvar my/md-preview-port 8765)
(defvar my/md-preview--proc nil)
(defvar my/md-preview--root nil)
(defvar my/md-preview--tmp-dir nil
  "TRAMPバッファのコピーを置くローカル一時ディレクトリ.")
(defvar-local my/md-preview--tmp-copy nil
  "このバッファのローカルコピーのパス(リモートファイル用).")

;; ewwはJSが動かないので、プレビューは外部ブラウザで開く
(defvar my/md-preview-browser-function
  (if (getenv "WSL_DISTRO_NAME")
      ;; WSL: Windows側のChromeを直接呼ぶ
      (lambda (url &rest _)
        (call-process "/mnt/c/Program Files/Google/Chrome/Application/chrome.exe"
                      nil 0 nil url))
    ;; それ以外: Linux側のChrome/Chromium
    #'browse-url-chrome)
  "Markdownプレビューを開くブラウザ関数(Chrome).")

(defun my/md-preview--port-open-p ()
  "プレビューサーバのポートに接続できるか."
  (condition-case nil
      (progn (delete-process
              (open-network-stream "md-preview-probe" nil
                                   "127.0.0.1" my/md-preview-port))
             t)
    (error nil)))

(defun my/md-preview--ensure-server (root)
  "ROOT を配信するプレビューサーバを用意する(ディレクトリが変わったら再起動)."
  (unless (and (process-live-p my/md-preview--proc)
               (equal root my/md-preview--root))
    (when (process-live-p my/md-preview--proc)
      (delete-process my/md-preview--proc))
    (setq my/md-preview--root root
          my/md-preview--proc
          (start-process "md-preview" "*md-preview*"
                         (or (executable-find "python3") "python3")
                         (expand-file-name "server.py" my/md-preview-dir)
                         (number-to-string my/md-preview-port)
                         root))
    (set-process-query-on-exit-flag my/md-preview--proc nil)
    ;; 起動完了まで最大2秒待つ
    (let ((tries 0))
      (while (and (< tries 20) (not (my/md-preview--port-open-p)))
        (sleep-for 0.1)
        (setq tries (1+ tries))))))

(defun my/md-preview--sync-copy ()
  "リモートバッファの内容をローカルコピーへ書き出す."
  (when my/md-preview--tmp-copy
    (save-restriction
      (widen)
      (write-region (point-min) (point-max) my/md-preview--tmp-copy nil 'silent))))

(defun my/md-preview--source ()
  "配信するローカルの (ROOT . ファイル名) を返す.
リモートファイル(TRAMP)は一時ディレクトリにコピーして、そちらを配信する."
  (let ((name (file-name-nondirectory buffer-file-name)))
    (if (not (file-remote-p buffer-file-name))
        (cons (file-name-directory buffer-file-name) name)
      (unless (and my/md-preview--tmp-dir (file-directory-p my/md-preview--tmp-dir))
        (setq my/md-preview--tmp-dir (make-temp-file "md-preview-" t)))
      (let ((dir (expand-file-name (md5 buffer-file-name) my/md-preview--tmp-dir)))
        (make-directory dir t)
        (setq my/md-preview--tmp-copy (expand-file-name name dir))
        (my/md-preview--sync-copy)
        (add-hook 'after-save-hook #'my/md-preview--sync-copy nil t)
        (cons (file-name-as-directory dir) name)))))

(defun my/md-preview-browser ()
  "現在のMarkdownを外部ブラウザでプレビューする(TRAMPのリモートファイルも可)."
  (interactive)
  (unless buffer-file-name (user-error "ファイルに保存してから実行して"))
  (when (buffer-modified-p) (save-buffer))
  (let ((src (my/md-preview--source)))
    (my/md-preview--ensure-server (car src))
    (let ((browse-url-browser-function my/md-preview-browser-function))
      (browse-url (format "http://127.0.0.1:%d/__viewer__/?f=%s"
                          my/md-preview-port
                          (url-hexify-string (cdr src)))))))

(with-eval-after-load 'markdown-mode
  (define-key markdown-mode-command-map (kbd "b") #'my/md-preview-browser))

;; Org
(use-package org
  :straight (:type built-in)
  :bind (("C-c a" . org-agenda)
         ("C-c c" . org-capture)
         :map org-mode-map
         ("C-c C-t" . org-todo)
         ("C-c C-x C-a" . org-archive-subtree))
  :config
  (setq org-agenda-files '("~/org/work.org"
                           "~/org/hobby.org"
                           "~/org/inbox.org"))

  (setq org-todo-keywords
        '((sequence "TODO" "DOING" "|" "DONE" "CANCELED")))

  (setq org-capture-templates
        '(("w" "仕事タスク" entry (file+headline "~/org/work.org" "Inbox")
           "* TODO %?\nDEADLINE: %^t\n:PROPERTIES:\n:EFFORT: %^{見積|0:30|1:00|2:00}\n:END:\n")

          ("h" "趣味タスク" entry (file+headline "~/org/hobby.org" "Inbox")
           "* TODO %?\nSCHEDULED: %^t\n")

          ("i" "とりあえずメモ" entry (file "~/org/inbox.org")
           "* %?\n  %U\n")))

  (setq org-archive-location "~/org/archive/%s_archive::")

  ;; ファイル作成
  (defvar my/org-file-templates
    '(("~/org/work.org" . "#+TITLE: 仕事タスク\n#+STARTUP: overview\n\n* Inbox\n")
      ("~/org/hobby.org" . "#+TITLE: 趣味・プロジェクト\n#+STARTUP: overview\n\n* Inbox\n")
      ("~/org/inbox.org" . "#+TITLE: とりあえずメモ\n#+STARTUP: overview\n\n* Inbox\n")))

  (dolist (file org-agenda-files)
    (let* ((file-path (expand-file-name file))
           (dir (file-name-directory file-path)))
      (unless (file-exists-p dir)
        (make-directory dir t))
      (unless (file-exists-p file-path)
        (with-temp-buffer
          (insert (or (cdr (assoc file my/org-file-templates)) ""))
          (write-file file-path))
        (message "Created org file: %s" file-path)))))

;; obsidian.el - Obsidian vault互換のMarkdownノート管理
(use-package obsidian
  :straight (:host github :repo "licht1stein/obsidian.el")
  :config
  (global-obsidian-mode t)
  (obsidian-backlinks-mode t)
  :custom
  (obsidian-directory "~/knowledge/dev-reading")
  (obsidian-inbox-directory "Inbox")
  (markdown-enable-wiki-links t)
  :bind (("C-c o n" . obsidian-capture)
         :map obsidian-mode-map
         ("C-c o l" . obsidian-insert-link)
         ("C-c o o" . obsidian-follow-link-at-point)
         ("C-c o j" . obsidian-jump)
         ("C-c o b" . obsidian-backlink-jump))
  )

(use-package md-header-fold
  :straight (:host github :repo "wasuken/md-header-fold.el"
				   :files ("md-header-fold.el"))
  :hook ((markdown-mode markdown-ts-mode) . md-header-fold-mode))

(use-package md-comment-fold
  :straight (:host github :repo "wasuken/md-comment-fold.el"
				   :files ("md-comment-fold.el"))
  :hook ((markdown-mode markdown-ts-mode) . md-comment-fold-mode))

(provide 'writing)
;;; writing.el ends here
