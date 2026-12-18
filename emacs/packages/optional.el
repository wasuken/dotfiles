;;; optional.el --- Optional packages -*- lexical-binding: t; -*-

;;; Commentary:
;; たまに使うパッケージ群

;;; Code:

;; IME設定
(use-package tr-ime
  :if (memq system-type '(cygwin windows-nt ms-dos))
  :config
  (setq default-input-method "W32-IME")
  (tr-ime-standard-install)
  (w32-ime-initialize))

(when (eq system-type 'gnu/linux)
  (use-package mozc
    :config
    (setq default-input-method "japanese-mozc")
    (setq mozc-candidate-style 'overlay)))

;; その他ツール
(use-package restart-emacs
  :bind ( :map my-quit-map
          ("r" . restart-emacs)))

(use-package neotree
  :bind ("C-c t" . neotree))


(defvar my/elfeed-feeds-file "~/.emacs.d/elfeed-feeds.txt"
  "1行 = URL,tag1,tag2,... 形式のフィードリストファイル.")

(defvar my/elfeed-default-feeds
  '(("http://nullprogram.com/feed/" blog tech)
    ("https://planet.emacslife.com/atom.xml" emacs blog)
    ("https://zenn.dev/topics/react/feed" zenn react)
    ("https://zenn.dev/topics/llm/feed" zenn llm)
    ("https://b.hatena.ne.jp/hotentry/it.rss" hatena it))
  "読み込み失敗時のフォールバック.")

(defun my/elfeed-parse-line (line)
  "\"URL,tag1,tag2\" を (URL tag1 tag2) に変換."
  (let ((parts (split-string line "," t "[ \t]+")))
    (when parts
      (cons (car parts)
            (mapcar #'intern (cdr parts))))))

(defun my/elfeed-load-feeds ()
  (condition-case err
      (if (file-readable-p my/elfeed-feeds-file)
          (with-temp-buffer
            (insert-file-contents my/elfeed-feeds-file)
            (let* ((lines (split-string (buffer-string) "\n" t "[ \t\r]+"))
                   (parsed (delq nil (mapcar #'my/elfeed-parse-line lines))))
              (if parsed parsed my/elfeed-default-feeds)))
        my/elfeed-default-feeds)
    (error
     (message "elfeed-feeds読み込み失敗: %s, デフォルトを使用" err)
     my/elfeed-default-feeds)))

(use-package elfeed
  :bind (:map elfeed-search-mode-map
			  ("U" . elfeed-update))
  :config
  (global-set-key (kbd "C-x w") 'elfeed)
  (setq elfeed-feeds (my/elfeed-load-feeds)))

(use-package mastodon
  :straight (mastodon :type git
                      :host codeberg
                      :repo "martianh/mastodon.el")
  :if (and (bound-and-true-p mastodon-instance-url)
           (bound-and-true-p mastodon-active-user))
  :custom
  (mastodon-instance-url mastodon-instance-url)
  (mastodon-active-user mastodon-active-user)
  (mastodon-tl--show-avatars t))

(use-package habitica)

(use-package leetcode
  :config
  (setq leetcode-prefer-language "python3")
  (setq leetcode-prefer-sql "mysql"))

;; Google Translate
(use-package google-translate
  :config
  (setq google-translate-default-source-language "en")
  (setq google-translate-default-target-language "ja")
  (global-set-key (kbd "C-c T t") 'google-translate-at-point)
  (global-set-key (kbd "C-c T T") 'google-translate-query-translate))

;; 文字列変換
(use-package string-inflection
  :bind (("C-c C-u" . string-inflection-all-cycle))
  :config
  (defun my-string-inflection-cycle-auto ()
    "Switching by major-mode"
    (interactive)
    (cond
     ((or (eq major-mode 'typescript-mode)
          (eq major-mode 'js-mode)
          (eq major-mode 'jtsx-jsx-mode)
          (eq major-mode 'jtsx-tsx-mode))
      (string-inflection-java-style-cycle))
     ((eq major-mode 'python-mode)
      (string-inflection-python-style-cycle))
     ((eq major-mode 'rust-mode)
      (string-inflection-ruby-style-cycle))
     (t
      (string-inflection-all-cycle))))

  (global-set-key (kbd "C-c u") 'my-string-inflection-cycle-auto))

;; Puni - S式操作
(use-package puni
  :config
  (puni-global-mode)
  (add-hook 'minibuffer-setup-hook #'puni-disable-puni-mode 90))

;; Expreg - 賢い範囲選択
(use-package expreg
  :config
  (global-set-key (kbd "C-=") 'expreg-expand)
  (global-set-key (kbd "C--") 'expreg-contract))

;; init.el
(use-package graphviz-dot-mode
  :mode "\\.dot\\'")

;; svg生成→即座に外部ビューアで開くコマンド
(defun my/depcruise-view ()
  "Run dependency-cruiser and open result svg."
  (interactive)
  (shell-command "npx depcruise src --output-type dot | dot -T svg > /tmp/deps.svg")
  (shell-command "xdg-open /tmp/deps.svg"))

(with-eval-after-load 'tramp
  (add-to-list 'tramp-remote-path "~/go/bin"))
;; またはリモートのログインシェルのPATHをそのまま使う
(with-eval-after-load 'tramp
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path))

(provide 'optional)
;;; optional.el ends here
