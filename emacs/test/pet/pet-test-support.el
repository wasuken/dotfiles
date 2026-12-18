;;; pet-test-support.el --- ペットのテスト用公開API -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)

(defvar my/pet-test--root
  (expand-file-name "../../" (file-name-directory load-file-name)))
(defvar my/pet-test--events nil)
(defvar my/pet-test--speech nil)
(defvar my/pet-test--states nil)
(defvar my/pet-test--sources nil)
(defvar elpet-mode nil)
(defvar elpet-mode-hook nil)

(defun my/pet-test--mode (enabled)
  (setq elpet-mode enabled)
  (run-hooks 'elpet-mode-hook))

(defmacro my/pet-test--with (plugins &rest body)
  (declare (indent 1))
  `(let ((my/pet-plugins ,plugins)
         (my/pet-speech-gap 0)
         (my/pet--last-reaction (make-hash-table :test #'equal))
         (my/pet-test--events nil)
         (my/pet-test--speech nil)
         (my/pet-test--states nil)
         (my/pet-test--sources nil)
         (elpet-mode-hook '(my/pet--sync)))
     (cl-letf (((symbol-function 'elpet-snapshot) (lambda () '(:id "test")))
               ((symbol-function 'elpet-register-source)
                (lambda (id) (push id my/pet-test--sources) 0))
               ((symbol-function 'elpet-unregister-source)
                (lambda (id) (setq my/pet-test--sources
                                   (delete id my/pet-test--sources))))
               ((symbol-function 'elpet-emit)
                (lambda (event)
                  (should (member (plist-get event :source-id) my/pet-test--sources))
                  (should (equal (plist-get event :pet-id) "test"))
                  (push event my/pet-test--events)))
               ((symbol-function 'elpet-set-state)
                (lambda (state) (push state my/pet-test--states)))
               ((symbol-function 'elpet-say)
                (lambda (text) (push text my/pet-test--speech))))
       (unwind-protect
           (progn (my/pet-test--mode t) ,@body)
         (my/pet-test--mode nil)))))

(defun my/pet-test--kinds ()
  (mapcar (lambda (event) (plist-get event :kind))
          (reverse my/pet-test--events)))

(defun my/pet-test--wait (predicate &optional timeout)
  (let ((deadline (+ (float-time) (or timeout 8))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (should (funcall predicate))))

(provide 'pet-test-support)
