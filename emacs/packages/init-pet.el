;;; init-pet.el --- Emacsに住むペット -*- lexical-binding: t; -*-

;;; Commentary:
;; elpet (https://github.com/vritser/elpet) の設定。
;; GUIのEmacs 30以上でだけ動く。-nw では何もしない。
;;
;; 有効にするには ~/.emacs.d/config.el に (setq my/pet-enabled t) を書く。
;; 自作キャラ: ~/.emacs.d/pet/pack.json を置いて M-x my/pet-restart。

;;; Code:

(require 'subr-x)

(defvar my/pet-jobs nil
  "ペットが定期的に実行するジョブの一覧。")

(defvar my/pet-rules nil
  "ジョブの値に適用するペットのルール一覧。")

(setq my/pet-jobs '(system disk reboot pacman))
(setq my/pet-rules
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

(autoload 'my/pet-top "pet/pet-top" nil t)
(autoload 'my/pet-desk "pet/pet-desk" nil t)
(autoload 'my/pet-status "pet/pet-jobs")
(autoload 'my/pet-stop-jobs "pet/pet-jobs" nil t)
(autoload 'my/pet-start-jobs "pet/pet-jobs" nil t)

(defvar my/pet-pack-file (locate-user-emacs-file "pet/pack.json")
  "自作キャラの定義ファイル。無ければelpet付属のキャラを使う。")

(defvar my/pet-labels
  '((idle . "ひま") (sleeping . "すやぁ…") (thinking . "うーん…")
    (working . "作業中！") (waiting . "待ってるよ") (success . "できた！")
    (error . "だめだった…") (happy . "えへへ"))
  "状態ごとのセリフ。")

(defun my/pet-configure ()
  "キャラとセリフをelpetに反映する。"
  ;; 付属キャラはrepos側を直接指す。build側はシンボリックリンクなので、
  ;; elpetの「フォルダの外を参照しない」検査に引っかかる。
  (setq elpet-pack-file
        (if (file-readable-p my/pet-pack-file)
            my/pet-pack-file
          (expand-file-name "repos/elpet/pack.json"
                            (straight--dir))))
  ;; elpetの内部変数。更新で無くなったら中国語に戻るだけにしておく。
  (when (boundp 'elpet--labels)
    (setq elpet--labels my/pet-labels)))

(defun my/pet-clean-buffer ()
  "全バッファ共通の飾り(行番号、現在行の強調、タブ)をペットには出さない。"
  (display-line-numbers-mode -1)
  (setq-local global-hl-line-mode nil)
  (setq-local tab-line-format nil
              header-line-format nil))

(with-eval-after-load 'tab-line
  (add-to-list 'tab-line-exclude-modes 'elpet-view-mode))

(defvar elpet--default-instance)
(declare-function elpet-instance-view "elpet-model")
(declare-function elpet-view-frame "elpet-render")
(declare-function my/pet-desk--clean-frame "pet/pet-desk")

(defun my/pet-clean-frame (&rest _)
  "ペットの小窓の枠と余白を消す。
フレーム名は `beframe' が付け替えるので、elpetが持つ小窓を直接見る。"
  (when-let* (((bound-and-true-p elpet-mode))
              (view (elpet-instance-view elpet--default-instance))
              (frame (elpet-view-frame view))
              ((frame-live-p frame)))
    (modify-frame-parameters frame '((internal-border-width . 0)
                                     (child-frame-border-width . 0)
                                     (right-divider-width . 0)
                                     (bottom-divider-width . 0)
                                     (scroll-bar-width . 0))))
  (when (fboundp 'my/pet-desk--clean-frame)
    (my/pet-desk--clean-frame)))

(defun my/pet-fix-replay (pet &rest _)
  "クリックの反応が1秒ごとに最初から再生されるelpetのバグを避ける。
elpet (df03574) は再生済みの印 `:rendered' を保存できていない。
PETの各依頼に先に項目を作っておくと、正しく保存される。"
  (let ((requests (elpet-instance-requests pet)))
    (dolist (id (hash-table-keys requests))
      (let ((request (gethash id requests)))
        (unless (plist-member request :rendered)
          (puthash id (append request (list :rendered nil :actual-animation nil))
                   requests))))))

(defconst my/pet-wheel-events
  '([wheel-up] [wheel-down] [wheel-left] [wheel-right]
	[mouse-4] [mouse-5] [mouse-6] [mouse-7])
  "ペットと机でスクロールさせないマウス操作。")

(defun my/pet-pin-window (&rest _)
  "ペットの窓を先頭に固定する。ずれても次の描画で戻す。"
  (when (and (boundp 'elpet--frame) (frame-live-p elpet--frame))
	(let ((window (frame-root-window elpet--frame)))
	  (set-window-vscroll window 0 t)
	  (set-window-start window (point-min) t)
	  (set-window-point window (with-current-buffer (window-buffer window) (point-min))))))


(defun my/pet-start ()
  "GUIフレームがあればペットを出す。失敗しても起動は止めない。"
  (when (and (display-graphic-p)
             (not (bound-and-true-p elpet-mode)))
    (with-demoted-errors "ペットを起動できない: %S"
      (elpet-mode 1))))

(defun my/pet-restart ()
  "キャラとセリフを読み直して、ペットを出し直す。"
  (interactive)
  (when (bound-and-true-p elpet-mode)
    (elpet-mode -1))
  (require 'elpet)
  (my/pet-configure)
  (elpet-mode 1))

(when (>= emacs-major-version 30)
  (use-package elpet
    :straight (:host github :repo "vritser/elpet"
					 :files ("elpet*.el" "pack.json" "crops.json" "assets"))
    :commands (elpet-mode elpet-hide elpet-play elpet-history elpet-doctor)
    :init
    (add-hook 'emacs-startup-hook #'my/pet-start)
    (add-hook 'elpet-view-mode-hook #'my/pet-clean-buffer)
    (add-hook 'elpet-mode-hook #'my/pet-clean-frame)
    (with-eval-after-load 'spacious-padding
      (advice-add 'spacious-padding-modify-frame-parameters :after #'my/pet-clean-frame))
    ;; daemonで起動したときは、最初のGUIフレームで出す
    (add-hook 'server-after-make-frame-hook #'my/pet-start)
    :custom
    (elpet-sleep-delay 300)             ; 5分放置で寝る
    :config
    (my/pet-configure)
    (advice-add 'elpet--request :after #'my/pet-fix-replay)
	;; 画像の上はホイールが素通りして窓ごと上下にずれる。吹き出しのスクロールはelpet側の割り当てが優先なので残る。
	(dolist (key my/pet-wheel-events)
	  (define-key elpet-view-mode-map key #'ignore))
	(advice-add 'elpet--draw :after #'my/pet-pin-window)
    (require 'pet-core "pet/pet-core")
    (add-hook 'elpet-mode-hook #'my/pet--sync-plugins)
    (my/pet--sync-plugins)))

(provide 'init-pet)
;;; init-pet.el ends here
