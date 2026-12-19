;;; init-deskmate.el --- Emacsに住むペット -*- lexical-binding: t; -*-

;;; Commentary:
;; deskmate の設定。
;; GUIのEmacs 30以上でだけ動く。-nw では何もしない。
;;
;; 有効にするには ~/.emacs.d/config.el に (setq my/pet-enabled t) を書く。
;; 自作キャラ: ~/.emacs.d/pet/pack.json を置いて M-x my/pet-restart。

;;; Code:

(require 'subr-x)

(defvar dotfiles-emacs-dir)

(when (and (bound-and-true-p my/pet-enabled)
           (>= emacs-major-version 30)
           (let ((directory (expand-file-name "mypackages/el-deskmate/" dotfiles-emacs-dir)))
             (when (file-readable-p (expand-file-name "deskmate.el" directory))
               (add-to-list 'load-path directory)
               (require 'deskmate))))
  (setq deskmate-jobs '(system disk reboot pacman))
  (setq deskmate-rules
        '((temp-danger (system temp >= 95) notify
                       :state error :say "あつすぎる…！(%s℃)" :recover "ふぅ")
          (temp-high (system temp >= 85 :for 60) notify
                     :state error :say "あつい…(%s℃)" :recover "ふぅ")
          (mem-low (system mem-free-percent < 10 :for 60) notify
                   :state error :say "もう持てない…(空き%s%%)" :recover "軽くなった")
          (cpu-busy (system cpu-percent >= 90 :for 180) notify
                    :state working :say "ずっと全力…(CPU %s%%)")
          (disk-low (disk free-percent < 10) notify
                    :state error :say "部屋がせまい…(空き%s%%)" :recover "広くなった")
          (reboot (reboot needed = 1) notify
                  :state waiting :say "再起動してほしいな")
          (pacman-many (pacman count >= 30) notify
                       :state waiting :say "更新が%s個たまってるよ")))

  (autoload 'deskmate-top "deskmate-top" nil t)
  (autoload 'deskmate-desk "deskmate-desk" nil t)
  (autoload 'deskmate-status "deskmate-jobs")
  (autoload 'deskmate-stop-jobs "deskmate-jobs" nil t)
  (autoload 'deskmate-start-jobs "deskmate-jobs" nil t)

  (defun my/pet-top ()
    "ペットのジョブ一覧を表示する。"
    (interactive)
    (deskmate-top))

  (defun my/pet-desk ()
    "机の表示を切り替える。"
    (interactive)
    (deskmate-desk))

  (defun my/pet-status ()
    "ペットのジョブ状態を返す。"
    (deskmate-status))

  (defun my/pet-stop-jobs ()
    "ペットのジョブを停止する。"
    (interactive)
    (deskmate-stop-jobs))

  (defun my/pet-start-jobs ()
    "ペットのジョブを再開する。"
    (interactive)
    (deskmate-start-jobs))

  (defvar my/pet-pack-file (locate-user-emacs-file "pet/pack.json")
    "自作キャラの定義ファイル。無ければelpet付属のキャラを使う。")

  (defvar my/pet-fallback-pack-file
    (locate-user-emacs-file "straight/repos/elpet/pack.json")
    "付属キャラの定義ファイル。")

  (defvar my/pet-labels
    '((idle . "ひま") (sleeping . "すやぁ…") (thinking . "うーん…")
      (working . "作業中！") (waiting . "待ってるよ") (success . "できた！")
      (error . "だめだった…") (happy . "えへへ"))
    "状態ごとのセリフ。")

  (defun my/pet-configure ()
    "キャラとセリフをdeskmateに反映する。"
    ;; 付属キャラはrepos側を直接指す。build側はシンボリックリンクなので、
    ;; elpetの「フォルダの外を参照しない」検査に引っかかる。
    (setq deskmate-pack-file
          (if (file-readable-p my/pet-pack-file)
              my/pet-pack-file
            my/pet-fallback-pack-file))
    (setq deskmate-labels my/pet-labels))

  (defun my/pet-clean-buffer ()
    "全バッファ共通の飾り(行番号、現在行の強調、タブ)をペットには出さない。"
    (display-line-numbers-mode -1)
    (setq-local global-hl-line-mode nil)
    (setq-local tab-line-format nil
                header-line-format nil))

  (defvar tab-line-exclude-modes)
  (with-eval-after-load 'tab-line
    (add-to-list 'tab-line-exclude-modes 'deskmate-view-mode))

  (defun my/pet-clean-frame (&rest _)
    "ペットの小窓の枠と余白を消す。
  フレーム名は `beframe' が付け替えるので、deskmateが持つ小窓を直接見る。"
    (when-let* (((bound-and-true-p deskmate-mode))
                (instance (deskmate-default-instance))
                (view (deskmate-instance-view instance))
                (frame (deskmate-view-frame view))
                ((frame-live-p frame)))
      (modify-frame-parameters frame '((internal-border-width . 0)
                                       (child-frame-border-width . 0)
                                       (right-divider-width . 0)
                                       (bottom-divider-width . 0)
                                       (scroll-bar-width . 0))))
    (when (fboundp 'deskmate-desk-clean-frame)
      (deskmate-desk-clean-frame)))

  (defconst my/pet-wheel-events
    '([wheel-up] [wheel-down] [wheel-left] [wheel-right]
      [mouse-4] [mouse-5] [mouse-6] [mouse-7])
    "ペットと机でスクロールさせないマウス操作。")

  (defun my/pet-start ()
    "GUIフレームがあればペットを出す。失敗しても起動は止めない。"
    (when (and (display-graphic-p)
               (not (bound-and-true-p deskmate-mode)))
      (with-demoted-errors "ペットを起動できない: %S"
        (deskmate-mode 1))))

  (defun my/pet-restart ()
    "キャラとセリフを読み直して、ペットを出し直す。"
    (interactive)
    (when (bound-and-true-p deskmate-mode)
      (deskmate-mode -1))
    (my/pet-configure)
    (deskmate-mode 1))

  (defun my/pet-pin-window (frame)
    "ペットの窓を先頭に固定する。ずれても次の描画で戻す。"
    (when (frame-live-p frame)
      (let ((window (frame-root-window frame)))
        (with-current-buffer (window-buffer window)
          (set-window-vscroll window 0 t)
          (set-window-start window (point-min) t)
          (set-window-point window (point-min))))))

  (my/pet-configure)
  (setq deskmate-sleep-delay 300
        deskmate-plugins '(process ghostel slime flymake git idle jobs desk)
        deskmate-assets-directory (locate-user-emacs-file "straight/repos/elpet/assets/")
        deskmate-crops-file (locate-user-emacs-file "straight/repos/elpet/crops.json")
        deskmate-state-file (locate-user-emacs-file "elpet/state.json")
        deskmate-desk-directory (locate-user-emacs-file "pet/desk/")
        deskmate-job-directory (locate-user-emacs-file "pet/jobs/"))
  (add-hook 'emacs-startup-hook #'my/pet-start)
  (add-hook 'server-after-make-frame-hook #'my/pet-start)
  (add-hook 'deskmate-view-mode-hook #'my/pet-clean-buffer)
  (add-hook 'deskmate-mode-hook #'my/pet-clean-frame)
  (add-hook 'deskmate-after-draw-functions #'my/pet-pin-window)
  (with-eval-after-load 'spacious-padding
    (advice-add 'spacious-padding-modify-frame-parameters :after #'my/pet-clean-frame))
  (dolist (key my/pet-wheel-events)
    (define-key deskmate-view-mode-map key #'ignore))
  (with-eval-after-load 'deskmate-desk
    (dolist (key (seq-take my/pet-wheel-events 6))
      (define-key deskmate-desk-view-mode-map key #'ignore))))

(provide 'init-deskmate)
;;; init-deskmate.el ends here
