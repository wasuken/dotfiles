;;; init-markdown.el --- Initialize markdown configurations.	-*- lexical-binding: t -*-

;; Copyright (C) 2009-2026 Vincent Zhang

;; Author: Vincent Zhang <seagle0128@gmail.com>
;; URL: https://github.com/seagle0128/.emacs.d

;; This file is not part of GNU Emacs.
;;
;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation; either version 3, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program; see the file COPYING.  If not, write to
;; the Free Software Foundation, Inc., 51 Franklin Street, Fifth
;; Floor, Boston, MA 02110-1301, USA.
;;

;;; Commentary:
;;
;; Adapted for straight.el, local preview and grammar selection from
;; https://github.com/seagle0128/.emacs.d/blob/df9dddcfa32e4fd6a7a2830a44c03cb0e843ffbb/lisp/init-markdown.el
;;

;;; Code:

(use-package markdown-mode
  :init
  (setq markdown-enable-wiki-links t
        markdown-italic-underscore t
        markdown-asymmetric-header t
        markdown-make-gfm-checkboxes-buttons t
        markdown-gfm-uppercase-checkbox t
        markdown-fontify-code-blocks-natively t

        markdown-content-type "application/xhtml+xml"
        markdown-css-paths '("https://cdn.jsdelivr.net/npm/github-markdown-css/github-markdown.min.css"
                             "https://cdn.jsdelivr.net/gh/highlightjs/cdn-release/build/styles/github.min.css")
        markdown-xhtml-header-content "
<meta name='viewport' content='width=device-width, initial-scale=1, shrink-to-fit=no'>
<style>
body {
  box-sizing: border-box;
  max-width: 740px;
  width: 100%;
  margin: 40px auto;
  padding: 0 10px;
}
</style>

<link rel='stylesheet' href='https://cdn.jsdelivr.net/gh/highlightjs/cdn-release/build/styles/default.min.css'>
<script src='https://cdn.jsdelivr.net/gh/highlightjs/cdn-release/build/highlight.min.js'></script>
<script>
document.addEventListener('DOMContentLoaded', () => {
  document.body.classList.add('markdown-body');
  document.querySelectorAll('pre code').forEach((code) => {
    if (code.className != 'mermaid') {
      hljs.highlightBlock(code);
    }
  });
});
</script>

<script src='https://unpkg.com/mermaid@8.4.8/dist/mermaid.min.js'></script>
<script>
mermaid.initialize({
  theme: 'default',  // default, forest, dark, neutral
  startOnLoad: true
});
</script>
")
  (setq markdown-command (if (executable-find "multimarkdown")
                             "multimarkdown" "cmark"))
  :config
  (add-to-list 'markdown-gfm-additional-languages "Mermaid")
  (add-to-list 'markdown-code-lang-modes '("mermaid" . mermaid-mode))
  ;; Let which-key display both prefixes.
  (advice-add 'markdown--command-map-prompt :override #'ignore)
  (advice-add 'markdown--style-map-prompt :override #'ignore)
  (advice-add 'markdown-export-and-preview :override
              #'my/markdown-export-and-preview))

(defun my/markdown-export-and-preview ()
  "Preview exported XHTML in WebKit when available."
  (interactive)
  (let ((file (markdown-export)))
    (if (and (display-graphic-p) (featurep 'xwidget-internal)
             (require 'xwidget nil t) (fboundp 'xwidget-webkit-browse-url))
        (xwidget-webkit-browse-url (browse-url-file-url file))
      (browse-url-of-file file))))

(use-package markdown-mermaid
  :commands markdown-mermaid-preview
  :init
  (with-eval-after-load 'markdown-ts-mode
    (keymap-set markdown-ts-mode-map "C-c d" #'markdown-mermaid-preview))
  (with-eval-after-load 'markdown-mode
    (keymap-set markdown-mode-map "C-c d" #'markdown-mermaid-preview)))

(defun my/markdown-toc-without-lsp (fn &rest args)
  "Suspend active language clients during FN and restore them on errors."
  (let ((modes (seq-filter (lambda (mode)
                             (and (boundp mode) (symbol-value mode) (fboundp mode)))
                           '(eglot--managed-mode eglot--manage-mode lsp-managed-mode))))
    (let ((source (current-buffer)))
      (unwind-protect
          (progn
            (dolist (mode modes) (funcall mode -1))
            (apply fn args))
        (when (buffer-live-p source)
          (with-current-buffer source
            (dolist (mode modes) (funcall mode 1))))))))

(use-package markdown-toc
  :bind (:map markdown-mode-command-map
              ("r" . markdown-toc-generate-or-refresh-toc))
  :hook (markdown-mode . markdown-toc-mode)
  :init
  (setq markdown-toc-indentation-space 2
        markdown-toc-header-toc-title "\n## Table of Contents"
        markdown-toc-user-toc-structure-manipulation-fn #'cdr)
  :config
  (advice-add 'markdown-toc-generate-toc :around #'my/markdown-toc-without-lsp))

;; treesit-auto's Markdown recipe checks only the block parser.  Manage
;; Markdown here so an incomplete pair never causes an automatic install.
(with-eval-after-load 'treesit-auto
  (setq treesit-auto-langs (remove 'markdown treesit-auto-langs)))

(defun my/markdown-ts-ready-p ()
  "Check both grammar names used by the built-in Emacs 31 mode."
  (and (>= emacs-major-version 31)
       (fboundp 'treesit-available-p) (treesit-available-p)
       (treesit-language-available-p 'markdown)
       (treesit-language-available-p 'markdown-inline)))

(when (my/markdown-ts-ready-p)
  (use-package markdown-ts-mode
    :straight (:type built-in)
    :ensure nil
    :custom (markdown-ts-ellipsis " ⌄")
    :config (require 'markdown-ts-mode-x))

  (use-package markdown-ts-appear
    :custom (markdown-ts-appear-table-reveal 'table)
    :hook (markdown-ts-mode . markdown-ts-appear-mode)))

;; Keep README ahead of the generic extension and package autoloads.
(push (cons "\\.\\(?:mdx?\\|markdown\\)\\'"
            (if (my/markdown-ts-ready-p) 'markdown-ts-mode 'markdown-mode))
      auto-mode-alist)
(push '("\\(?:\\`\\|/\\)README\\.md\\'" . gfm-mode) auto-mode-alist)

(use-package grip-mode
  :commands grip-mode
  :init
  (with-eval-after-load 'markdown-mode
    (bind-key "C-c C-g" #'grip-mode markdown-mode-map)
    (bind-key "C-g" #'grip-mode markdown-mode-command-map))
  (with-eval-after-load 'markdown-ts-mode
    (bind-key "C-c C-g" #'grip-mode markdown-ts-mode-map))
  (with-eval-after-load 'org
    (bind-key "C-c C-g" #'grip-mode org-mode-map))
  :config
  (when (and (memq grip-command '(auto grip)) (executable-find "grip")
             (require 'auth-source nil t))
    (when-let* ((credential (auth-source-user-and-password "api.github.com")))
      (setq grip-github-user (car credential)
            grip-github-password (cadr credential)))))

(provide 'init-markdown)
;;; init-markdown.el ends here
