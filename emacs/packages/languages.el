;;; languages.el --- Language-specific configurations -*- lexical-binding: t; -*-

;;; Commentary:
;; TypeScript, Rust, Python等の言語別設定

;;; Code:

(use-package exec-path-from-shell
  :ensure t
  :config
  (exec-path-from-shell-initialize))

;; Tree-sitter設定
(setq treesit-language-source-alist
      '((json "https://github.com/tree-sitter/tree-sitter-json")
        (tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
        (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
        (go "https://github.com/tree-sitter/tree-sitter-go")
        (gomod "https://github.com/camdencheek/tree-sitter-go-mod")
        (python "https://github.com/tree-sitter/tree-sitter-python")
        (php . ("https://github.com/tree-sitter/tree-sitter-php" "master" "php/src"))
        (phpdoc . ("https://github.com/claytonrcarter/tree-sitter-phpdoc"))
        (html "https://github.com/tree-sitter/tree-sitter-html")
        (janet-simple . ("https://github.com/sogaiu/tree-sitter-janet-simple"))
        (css "https://github.com/tree-sitter/tree-sitter-css")
		(kotlin "https://github.com/fwcd/tree-sitter-kotlin")
		))

(add-to-list 'auto-mode-alist '("\\.php\\'" . php-ts-mode))

(use-package kotlin-ts-mode
  :mode "\\.kts?\\'")

(use-package treesit
  :straight (:type built-in)
  :init (load "~/.emacs.d/init/treesit-predicate-rewrite" t nil nil t)
  :config
  (setq treesit-font-lock-level 4)
  (setq go-ts-mode-indent-offset 4))

(use-package treesit-auto
  :config
  (treesit-auto-add-to-auto-mode-alist 'all)
  (setq treesit-auto-install t)
  (global-treesit-auto-mode +1))

;; TypeScript/JavaScript
(use-package typescript-mode)

(use-package jtsx
  :ensure t
  :mode (("\\.jsx?\\'" . jtsx-jsx-mode)
         ("\\.tsx\\'" . jtsx-tsx-mode)
         ("\\.ts\\'" . jtsx-typescript-mode))
  :commands jtsx-install-treesit-language
  :hook ((jtsx-jsx-mode . hs-minor-mode)
         (jtsx-tsx-mode . hs-minor-mode)
         (jtsx-typescript-mode . hs-minor-mode))
  :custom
  (jtsx-indent-statement-block-regarding-standalone-parent nil)
  (jtsx-jsx-element-move-allow-step-out t)
  (jtsx-enable-jsx-electric-closing-element t)
  (jtsx-enable-electric-open-newline-between-jsx-element-tags t)
  (jtsx-enable-jsx-element-tags-auto-sync t)
  (jtsx-enable-all-syntax-highlighting-features t)
  :config
  (defun jtsx-bind-keys-to-mode-map (mode-map)
    "Bind keys to MODE-MAP."
    (define-key mode-map (kbd "C-c C-j") 'jtsx-jump-jsx-element-tag-dwim)
    (define-key mode-map (kbd "C-c j o") 'jtsx-jump-jsx-opening-tag)
    (define-key mode-map (kbd "C-c j c") 'jtsx-jump-jsx-closing-tag)
    (define-key mode-map (kbd "C-c j r") 'jtsx-rename-jsx-element)
    (define-key mode-map (kbd "C-c <down>") 'jtsx-move-jsx-element-tag-forward)
    (define-key mode-map (kbd "C-c <up>") 'jtsx-move-jsx-element-tag-backward)
    (define-key mode-map (kbd "C-c C-<down>") 'jtsx-move-jsx-element-forward)
    (define-key mode-map (kbd "C-c C-<up>") 'jtsx-move-jsx-element-backward)
    (define-key mode-map (kbd "C-c C-S-<down>") 'jtsx-move-jsx-element-step-in-forward)
    (define-key mode-map (kbd "C-c C-S-<up>") 'jtsx-move-jsx-element-step-in-backward)
    (define-key mode-map (kbd "C-c j w") 'jtsx-wrap-in-jsx-element)
    (define-key mode-map (kbd "C-c j u") 'jtsx-unwrap-jsx)
    (define-key mode-map (kbd "C-c j d") 'jtsx-delete-jsx-node))

  (defun jtsx-bind-keys-to-jtsx-jsx-mode-map ()
    (jtsx-bind-keys-to-mode-map jtsx-jsx-mode-map))

  (defun jtsx-bind-keys-to-jtsx-tsx-mode-map ()
    (jtsx-bind-keys-to-mode-map jtsx-tsx-mode-map))

  (add-hook 'jtsx-jsx-mode-hook 'jtsx-bind-keys-to-jtsx-jsx-mode-map)
  (add-hook 'jtsx-tsx-mode-hook 'jtsx-bind-keys-to-jtsx-tsx-mode-map))

(use-package emmet-mode
  :hook ((html-mode
          css-mode
          js-mode
          typescript-mode) . emmet-mode))

(use-package web-beautify
  :defer t)

;; Rust
(use-package rust-mode
  :hook (rust-mode . (lambda ()
                       (setq-local tab-width 4))))

(use-package cargo
  :hook (rust-mode . cargo-minor-mode))

;; Python
(use-package pyvenv
  :defer t)

(defvar my/python-play-venv (expand-file-name "~/.venvs/play"))

(defun my/python-play-ensure (&rest _)
  "検証用venvが無ければ作り、インタプリタを設定する。"
  (let ((python (expand-file-name "bin/python" my/python-play-venv)))
    (unless (file-executable-p python)
      (message "Creating venv: %s" my/python-play-venv)
      (make-directory (file-name-directory my/python-play-venv) t)
      (unless (zerop (call-process "python3" nil nil nil
                                   "-m" "venv" my/python-play-venv))
        (user-error "venvの作成に失敗しました: %s" my/python-play-venv)))
    (setq python-shell-interpreter python)))

(defun my/pip-install (pkg)
  "検証用venvにパッケージを入れる。"
  (interactive "sPackage: ")
  (my/python-play-ensure)
  (compile (format "%s/bin/pip install %s"
                   my/python-play-venv
                   (shell-quote-argument pkg))))

(advice-add 'run-python :before #'my/python-play-ensure)

(defun my/pip-list ()
  "検証用venvのパッケージ一覧を表示する。"
  (interactive)
  (my/python-play-ensure)
  (compile (format "%s/bin/pip list" my/python-play-venv)))

(defun my/pip-uninstall (pkg)
  "検証用venvからパッケージを削除する。"
  (interactive
   (list (completing-read
          "Uninstall: "
          (mapcar (lambda (line) (car (split-string line "==")))
                  (split-string
                   (shell-command-to-string
                    (format "%s/bin/pip list --format=freeze"
                            my/python-play-venv))
                   "\n" t)))))
  (my/python-play-ensure)
  (compile (format "%s/bin/pip uninstall -y %s"
                   my/python-play-venv
                   (shell-quote-argument pkg))))

(with-eval-after-load 'python
  (define-key inferior-python-mode-map (kbd "C-c i") #'my/pip-install)
  (define-key inferior-python-mode-map (kbd "C-c u") #'my/pip-uninstall)
  (define-key inferior-python-mode-map (kbd "C-c l") #'my/pip-list)
  (define-key inferior-python-mode-map (kbd "C-c r") #'my/run-python-restart))

;; Lisp
(use-package slime-company
  :after (slime company)
  :config
  (setq slime-company-completion 'fuzzy
        slime-company-after-completion 'slime-company-just-one-space))

(use-package slime
  :if (file-exists-p "~/.roswell/helper.el")
  :ensure slime-company
  :init (load "~/.roswell/helper.el")
  :custom (inferior-lisp-program "ros -Q run")
  :config (slime-setup '(slime-fancy slime-company)))

(use-package highlight-defined
  :hook (emacs-lisp-mode . highlight-defined-mode))

(use-package highlight-quoted
  :hook (emacs-lisp-mode . highlight-quoted-mode))

(use-package aggressive-indent
  :hook (emacs-lisp-mode . aggressive-indent-mode))

;; SQL
(use-package sql-indent
  :hook (sql-mode . sqlind-minor-mode))

(use-package sqlformat
  :config
  (setq sqlformat-command "sqlfluff"))

;; その他
(use-package docker-compose-mode
  :mode (("docker-compose\\.yml\\'" . docker-compose-mode)
         ("[Cc]ompose\\.yml\\'" . docker-compose-mode)
         ("\\(?:docker\\|compose\\).+\\.yaml\\'" . docker-compose-mode)))

(use-package mermaid-mode)

(use-package inf-ruby
  :ensure t
  :hook (ruby-ts-mode . inf-ruby-minor-mode))

;; Go
(use-package go-mode
  :defer t)

;; gofmt-before-save は (eq major-mode 'go-mode) を直接チェックしており
;; go-ts-mode では発火しないため、derived-mode-p で判定する自前関数を使う。
(setq gofmt-command "goimports")  ; gofmtの代わりにgoimportsを使う

(defun my/gofmt-before-save ()
  "gofmt-before-save の go-ts-mode 非対応を回避するラッパー."
  (when (derived-mode-p 'go-mode 'go-ts-mode)
    (gofmt)))

(add-hook 'go-ts-mode-hook #'eglot-ensure)
(add-hook 'go-ts-mode-hook
          (lambda ()
            (add-hook 'before-save-hook #'my/gofmt-before-save nil t)))

(use-package terraform-mode
  :mode (("\\.tf\\'"     . terraform-mode)
         ("\\.tfvars\\'" . terraform-mode))
  :custom
  (terraform-indent-level 2)
  (terraform-format-on-save t))

;; Janet
(straight-use-package
 '(janet-ts-mode :host github :repo "sogaiu/janet-ts-mode" :files ("*.el")))

(use-package janet-ts-mode
  :straight t
  :mode "\\.janet\\'")

(straight-use-package
 '(ajrepl :host github :repo "sogaiu/ajrepl" :files ("*.el" "ajrepl")))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(janet-ts-mode . ("janet-lsp"))))

(add-hook 'janet-ts-mode-hook #'eglot-ensure)

(use-package ajrepl
  :straight t
  :after janet-ts-mode
  :config
  (add-hook 'janet-ts-mode-hook #'ajrepl-interaction-mode))

(provide 'languages)
;;; languages.el ends here
