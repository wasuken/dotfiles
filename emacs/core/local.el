;;; font.el --- HackGen

;; 新規フレーム用（daemon起動でも効く）
(add-to-list 'default-frame-alist '(font . "HackGen-14"))

;; 現在のフレーム用
(when (display-graphic-p)
  (set-face-attribute 'default nil :family "HackGen" :height 120)
  (set-face-attribute 'fixed-pitch nil :family "HackGen" :height 120)
  ;; 日本語もHackGenで揃える
  (dolist (charset '(japanese-jisx0208
                     japanese-jisx0212
                     katakana-jisx0201))
    (set-fontset-font t charset (font-spec :family "HackGen"))))

(provide 'font)
;;; font.el ends here
