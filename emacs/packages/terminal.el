;;; terminal.el --- Terminal and shell configuration	-*- lexical-binding: t -*-

;; Copyright (C) 2006-2026 Vincent Zhang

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
;; Adapted from Centaur Emacs for the local straight.el configuration.
;; https://github.com/seagle0128/.emacs.d/blob/df9dddcfa32e4fd6a7a2830a44c03cb0e843ffbb/lisp/init-shell.el
;;

;;; Code:

(defun my/shell-simple-send (proc command)
  "Handle clear and man locally, and send other COMMANDs to PROC."
  (cond
   ((string-match-p "^[ \t]*clear[ \t]*$" command)
    (let ((inhibit-read-only t))
      (erase-buffer))
    (comint-send-string proc "\n"))
   ((string-match "^[ \t]*man[ \t]+\\(.+\\)$" command)
    (let ((topic (string-trim (match-string 1 command))))
      (if (string-empty-p topic)
          (comint-simple-send proc command)
        (comint-send-string proc "\n")
        (man topic))))
   (t (comint-simple-send proc command))))

(defun my/shell-setup ()
  "Set up history, input dispatch and color in Shell mode."
  (local-set-key [up] #'comint-previous-input)
  (local-set-key [down] #'comint-next-input)
  (local-set-key [S-tab] #'comint-next-matching-input-from-input)
  (local-set-key [backtab] #'comint-next-matching-input-from-input)
  (ansi-color-for-comint-mode-on)
  (setq-local comint-input-sender #'my/shell-simple-send)
  (font-lock-mode -1)
  (setq-local font-lock-function #'ignore))

(use-package shell
  :straight (:type built-in)
  :ensure nil
  :hook (shell-mode . my/shell-setup)
  :init (setq system-uses-terminfo nil)
  :config (require 'ansi-color))

(defun my/terminal-color-process-output (filter proc string)
  "Apply xterm colors in PROC's buffer before passing STRING to FILTER."
  (let ((buffer (process-buffer proc)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (unless (eq major-mode 'rg-mode)
          (setq string (xterm-color-filter string))))))
  (funcall filter proc string))

(defun my/terminal-eshell-colors ()
  "Keep existing text properties when coloring Eshell output."
  (setq-local xterm-color-preserve-properties t))

(use-package xterm-color
  :commands xterm-color-filter
  :init
  (setenv "TERM" "xterm-256color")
  (with-eval-after-load 'comint
    (remove-hook 'comint-output-filter-functions #'ansi-color-process-output)
    (add-hook 'comint-output-filter-functions #'comint-strip-ctrl-m)
    (add-hook 'comint-preoutput-filter-functions #'xterm-color-filter))
  (with-eval-after-load 'esh-mode
    (remove-hook 'eshell-output-filter-functions #'eshell-handle-ansi-color)
    (add-hook 'eshell-preoutput-filter-functions #'xterm-color-filter)
    (add-hook 'eshell-mode-hook #'my/terminal-eshell-colors))
  (with-eval-after-load 'compile
    (add-to-list 'compilation-environment "TERM=xterm-256color")
    (advice-add 'compilation-filter :around #'my/terminal-color-process-output))
  (with-eval-after-load 'gud
    (advice-add 'gud-filter :around #'my/terminal-color-process-output)
    (add-hook 'gud-mode-hook
              (lambda ()
                ;; gud-filter passes its already colored output to comint.
                (setq-local comint-preoutput-filter-functions
                            (remove #'xterm-color-filter
                                    comint-preoutput-filter-functions))))))

(defun my/ghostel-send-C-k-and-kill ()
  "Save text to the end of the line and send Ctrl-K to the terminal."
  (interactive)
  (kill-ring-save (point) (line-end-position))
  (ghostel-send-key "k" "ctrl"))

(use-package ghostel
  :custom
  (ghostel-module-directory (locate-user-emacs-file ".cache"))
  (ghostel-shell (or (executable-find "pwsh") (getenv "SHELL") "/bin/sh"))
  (ghostel-term (if (eq system-type 'windows-nt) "xterm-256color" "xterm-ghostty"))
  :bind (("C-x m" . ghostel)
         :map ghostel-semi-char-mode-map
         ("C-s" . consult-line)
         ("C-k" . my/ghostel-send-C-k-and-kill)
         ("M-p" . (lambda () (interactive) (ghostel-send-key "p" "ctrl")))
         ("M-n" . (lambda () (interactive) (ghostel-send-key "n" "ctrl")))
         :map project-prefix-map
         ("m" . ghostel-project)
         ("M" . ghostel-project-list-buffers))
  :init
  (with-eval-after-load 'project
    (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)
    (add-to-list 'project-switch-commands
                 '(ghostel-project-list-buffers "Ghostel buffers") t))
  :config
  (add-to-list 'ghostel-eval-cmds
               '("magit-status-setup-buffer" magit-status-setup-buffer)))

(when (>= emacs-major-version 29)
  (use-package popterm
    :bind (("C-`"   . popterm-toggle)
           ("C-M-`" . popterm-toggle-cd)
           ([f9]    . popterm-window-toggle))
    :hook (after-init . popterm-global-mode)
    :init
    (setq popterm-backend 'ghostel
          popterm-scope 'project)
    ;; Child frames require a graphical display.
    (unless (or (display-graphic-p) (daemonp))
      (setq popterm-display-method 'window))))

(provide 'terminal)
;;; terminal.el ends here
