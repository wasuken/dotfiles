;;; pet-desk.el --- ペットの隣にPCの状態を表示する -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'pet-core "pet/pet-core")
(require 'pet-desk-draw "pet/pet-desk-draw")
(require 'pet-jobs "pet/pet-jobs")

(declare-function my/pet-system--cpu-sample "pet/jobs/pet-job-system")
(declare-function my/pet-system--cpu-percent "pet/jobs/pet-job-system")
(declare-function my/pet-system--mem-free "pet/jobs/pet-job-system")
(declare-function my/pet-system--temp "pet/jobs/pet-job-system")

(let ((my/pet--job-definitions (make-hash-table :test #'eq)))
  (require 'pet-job-system "pet/jobs/pet-job-system"))

(cl-defstruct (my/pet-desk--model (:constructor my/pet-desk--make-model))
  (speed 0) (frame-base 0) motion-at candidate candidate-at
  heat-at (sweat 0) sweat-at alert-at
  (count 0) (papers 0) lower-level lower-at full-at drop-at
  next animated)

(defun my/pet-desk--speed (cpu)
  (cond ((>= cpu 80) 100) ((>= cpu 50) 150) ((>= cpu 20) 250) (t 0)))

(defun my/pet-desk--motion (model now cpu)
  (let ((speed (my/pet-desk--speed cpu))
        (previous (my/pet-desk--model-speed model)))
    (unless (my/pet-desk--model-motion-at model)
      (setf (my/pet-desk--model-motion-at model) now))
    (cond
     ((= speed previous)
      (setf (my/pet-desk--model-candidate-at model) nil))
     ((or (not (my/pet-desk--model-candidate-at model))
          (/= speed (my/pet-desk--model-candidate model)))
      (setf (my/pet-desk--model-candidate model) speed
            (my/pet-desk--model-candidate-at model) now))
     ((>= (- now (my/pet-desk--model-candidate-at model)) 5000)
      (setf (my/pet-desk--model-frame-base model)
            (if (and (> previous 0) (> speed 0))
                (mod (+ (my/pet-desk--model-frame-base model)
                        (/ (- now (my/pet-desk--model-motion-at model)) previous)) 4)
              0)
            (my/pet-desk--model-speed model) speed
            (my/pet-desk--model-motion-at model) now
            (my/pet-desk--model-candidate-at model) nil)))))

(defun my/pet-desk--paper-level (count)
  (cond ((>= count 10) 4) ((>= count 6) 3) ((>= count 3) 2) ((> count 0) 1) (t 0)))

(defun my/pet-desk--update-papers (model now count)
  (let ((level (my/pet-desk--paper-level count))
        (shown (my/pet-desk--model-papers model)))
    (when (> count (my/pet-desk--model-count model))
      (setf (my/pet-desk--model-drop-at model) now))
    (setf (my/pet-desk--model-count model) count)
    (cond
     ((>= level shown)
      (setf (my/pet-desk--model-papers model) level
            (my/pet-desk--model-lower-at model) nil))
     ((or (not (my/pet-desk--model-lower-at model))
          (/= level (my/pet-desk--model-lower-level model)))
      (setf (my/pet-desk--model-lower-level model) level
            (my/pet-desk--model-lower-at model) now))
     ((>= (- now (my/pet-desk--model-lower-at model)) 10000)
      (setf (my/pet-desk--model-papers model) level
            (my/pet-desk--model-lower-at model) nil)))
    (setf (my/pet-desk--model-full-at model)
          (when (= 4 (my/pet-desk--model-papers model))
            (or (my/pet-desk--model-full-at model) (+ now 6000))))))

(defun my/pet-desk--phase (now start step frames &optional repeat)
  ;; 値はコマと次の更新時刻。周期の途中に動かない区間があれば、次の周期まで待つ。
  (when start
    (if (< now start)
        (cons nil start)
      (let* ((cycle (if repeat (+ start (* (/ (- now start) repeat) repeat)) start))
             (index (/ (- now cycle) step)))
        (cond
         ((< index frames) (cons index (+ cycle (* (1+ index) step))))
         (repeat (cons nil (+ cycle repeat))))))))

(defun my/pet-desk--state (model now values)
  "ミリ秒の時刻NOWと測定値VALUESから、MODELを更新して描画用の状態を返す。"
  (let* ((cpu (or (plist-get values :cpu) 0))
         (temp (plist-get values :temp))
         (mem-free (plist-get values :mem-free))
         (mode (or (plist-get values :mode) 'ok))
         (count (+ (or (plist-get values :waiting) 0) (length (plist-get values :alerts)))))
    (my/pet-desk--motion model now cpu)
    (my/pet-desk--update-papers model now count)
    (setf (my/pet-desk--model-heat-at model)
          (when temp
            (if (my/pet-desk--model-heat-at model)
                (and (>= temp 77) (my/pet-desk--model-heat-at model))
              (and (>= temp 80) now)))
          (my/pet-desk--model-alert-at model)
          (and (eq mode 'alert) (or (my/pet-desk--model-alert-at model) now)))
    (let* ((speed (my/pet-desk--model-speed model))
           (running (> speed 0))
           (motion-at (my/pet-desk--model-motion-at model))
           (sweat (cond ((and running (>= cpu 80)) 3) ((and running (>= cpu 60)) 1) (t 0))))
      (unless (= sweat (my/pet-desk--model-sweat model))
        (setf (my/pet-desk--model-sweat model) sweat
              (my/pet-desk--model-sweat-at model) (and (> sweat 0) now)))
      (let* ((wheel (and running (my/pet-desk--phase now motion-at speed 4 (* speed 4))))
             (zzz (and (not running) (my/pet-desk--phase now (+ motion-at 10000) 400 5 10000)))
             (drops (my/pet-desk--phase now (my/pet-desk--model-sweat-at model) 200 5 1000))
             (heat (my/pet-desk--phase now (my/pet-desk--model-heat-at model) 200 8 1600))
             (blink (my/pet-desk--phase now (my/pet-desk--model-alert-at model) 800 2 1600))
             (drop (my/pet-desk--phase now (my/pet-desk--model-drop-at model) 100 6))
             (tilt (my/pet-desk--phase now (my/pet-desk--model-full-at model) 250 3 6000))
             (phases (list wheel zzz drops heat blink drop tilt))
             (candidate (my/pet-desk--model-candidate-at model))
             (lower (my/pet-desk--model-lower-at model))
             (deadlines (delq nil (append (mapcar #'cdr phases)
                                          (list (and candidate (+ candidate 5000))
                                                (and lower (+ lower 10000)))))))
        (setf (my/pet-desk--model-next model) (and deadlines (apply #'min deadlines))
              (my/pet-desk--model-animated model) (cl-some #'car phases))
        (list :mode mode :blink (eq (car blink) 1)
              :running running :frame (mod (+ (my/pet-desk--model-frame-base model)
                                             (or (car wheel) 0)) 4)
              :zzz (if (car zzz) (min 3 (1+ (car zzz))) 0)
              :sweat sweat :sweat-step (or (car drops) 0)
              :memory (and mem-free (- 100 mem-free)) :heat (car heat)
              :papers (my/pet-desk--model-papers model)
              :tilt (if (car tilt) (aref [4 -3 1] (car tilt)) 0) :drop (car drop))))))

(defvar my/pet-desk--sample nil)
(defvar my/pet-desk--sample-due nil)
(defvar my/pet-desk--previous-cpu nil)

(defun my/pet-desk--measure (now)
  (when (or (not my/pet-desk--sample-due) (>= now my/pet-desk--sample-due))
    (let ((sample (my/pet-system--cpu-sample))
          (due (or my/pet-desk--sample-due now)))
      (setq my/pet-desk--sample
            (list :cpu (my/pet-system--cpu-percent my/pet-desk--previous-cpu sample)
                  :mem-free (my/pet-system--mem-free) :temp (my/pet-system--temp))
            my/pet-desk--sample-due (+ due (* 3000 (1+ (/ (- now due) 3000)))))
      (when sample (setq my/pet-desk--previous-cpu sample))))
  my/pet-desk--sample)

(declare-function my/pet-top "pet/pet-top")
(autoload 'my/pet-top "pet/pet-top" nil t)

(defvar my/pet-desk--active nil)
(defvar my/pet-desk--enabled t)
(defvar my/pet-desk--timer nil)
(defvar my/pet-desk--frame nil)
(defvar my/pet-desk--buffer nil)
(defvar my/pet-desk--position nil)
(defvar my/pet-desk--model nil)
(defvar my/pet-desk--drawn-state nil)

(defconst my/pet-desk--padding
  '((internal-border-width . 0) (child-frame-border-width . 0) (scroll-bar-width . 0)
    (right-divider-width . 0) (bottom-divider-width . 0)
    (left-fringe . 0) (right-fringe . 0)))

(defconst my/pet-desk--frame-parameters
  (append my/pet-desk--padding
          '((minibuffer . nil) (undecorated . t) (no-accept-focus . t)
            (no-focus-on-map . t) (no-other-frame . t) (skip-taskbar . t)
            (desktop-dont-save . t) (visibility . nil) (border-width . 0)
            (menu-bar-lines . 0) (tool-bar-lines . 0) (tab-bar-lines . 0)
            (vertical-scroll-bars . nil) (horizontal-scroll-bars . nil)
            (min-width . 1) (min-height . 1))))

(defun my/pet-desk--clean-frame ()
  (when (frame-live-p my/pet-desk--frame)
    (modify-frame-parameters my/pet-desk--frame my/pet-desk--padding)))

(defun my/pet-desk--pet-frame ()
  (cl-find-if
   (lambda (frame)
     (when-let* ((parent (frame-parent frame)))
       (and (eq (frame-visible-p parent) t) (eq (frame-visible-p frame) t)
            (eq (buffer-local-value 'major-mode (window-buffer (frame-root-window frame)))
                'elpet-view-mode))))
   (frame-list)))

(defun my/pet-desk--fit (left top width height parent-width parent-height)
  (let ((y (- (+ top height) my/pet-desk-height))
        (before (- left my/pet-desk-width))
        (after (+ left width)))
    (when (and (>= y 0) (<= (+ y my/pet-desk-height) parent-height))
      (cond ((and (>= before 0) (<= left parent-width)) (cons before y))
            ((and (>= after 0) (<= (+ after my/pet-desk-width) parent-width))
             (cons after y))))))

(defun my/pet-desk--place (pet parent)
  (let ((left (frame-parameter pet 'left)) (top (frame-parameter pet 'top)))
    (when (and (numberp left) (numberp top))
      (my/pet-desk--fit left top (frame-pixel-width pet) (frame-pixel-height pet)
                        (frame-native-width parent) (frame-native-height parent)))))

(defun my/pet-desk--open-top ()
  "机の親フレームでジョブの一覧を開く。"
  (interactive)
  (when-let* (((frame-live-p my/pet-desk--frame))
              (parent (frame-parent my/pet-desk--frame)))
    (select-frame-set-input-focus parent)
	(my/pet-top)
	))

(defvar-keymap my/pet-desk--view-mode-map
  :parent special-mode-map
  "<down-mouse-1>" #'ignore
  "<mouse-1>" #'my/pet-desk--open-top
  "<wheel-up>" #'ignore "<wheel-down>" #'ignore
  "<wheel-left>" #'ignore "<wheel-right>" #'ignore
  "<mouse-4>" #'ignore "<mouse-5>" #'ignore)

(define-derived-mode my/pet-desk--view-mode special-mode "机"
  "PCの状態を描いた画像を表示する。"
  (setq-local mode-line-format nil
              header-line-format nil
              tab-line-format nil
              cursor-type nil
              cursor-in-non-selected-windows nil
              truncate-lines t
              line-spacing 0
              show-trailing-whitespace nil
              global-hl-line-mode nil)
  (display-line-numbers-mode -1)
  (buffer-disable-undo))

(defun my/pet-desk--new-frame (parent buffer)
  (let ((frame-resize-pixelwise t))
    (save-selected-window
      (let ((frame (make-frame `((parent-frame . ,parent)
                                 (terminal . ,(frame-terminal parent))
                                 ,@my/pet-desk--frame-parameters)))
            ready)
        (unwind-protect
            (let ((window (frame-root-window frame)))
              (modify-frame-parameters frame my/pet-desk--padding)
              (set-window-buffer window buffer)
              (set-window-fringes window 0 0 nil t)
              (set-window-margins window 0 0)
              (set-window-parameter window 'no-other-window t)
              (set-window-parameter window 'no-delete-other-windows t)
              (set-window-dedicated-p window t)
              (set-frame-size frame my/pet-desk-width my/pet-desk-height t)
              (setq ready t)
              frame)
          (unless ready (delete-frame frame)))))))

(defun my/pet-desk--delete-view ()
  (when (frame-live-p my/pet-desk--frame)
    (delete-frame my/pet-desk--frame))
  (when (buffer-live-p my/pet-desk--buffer)
    (kill-buffer my/pet-desk--buffer))
  (setq my/pet-desk--frame nil my/pet-desk--buffer nil
        my/pet-desk--drawn-state nil my/pet-desk--position nil))

(defun my/pet-desk--ensure-view (parent)
  (unless (and (frame-live-p my/pet-desk--frame) (buffer-live-p my/pet-desk--buffer)
               (eq parent (frame-parent my/pet-desk--frame)))
    (my/pet-desk--delete-view)
    (setq my/pet-desk--buffer (generate-new-buffer " *Pet Desk*"))
    (with-current-buffer my/pet-desk--buffer
      (my/pet-desk--view-mode))
    (setq my/pet-desk--frame (my/pet-desk--new-frame parent my/pet-desk--buffer))))

(defun my/pet-desk--render (state)
  (if (equal state my/pet-desk--drawn-state)
      t
    (when-let* ((image (my/pet-desk-draw state)))
      (with-current-buffer my/pet-desk--buffer
        (let ((inhibit-read-only t)
              (old (get-text-property (point-min) 'display)))
          (erase-buffer)
          (insert (propertize " " 'display image))
		  (goto-char (point-min))
          (when old (image-flush old my/pet-desk--frame))))
	  (when (frame-live-p my/pet-desk--frame)
		(let ((window (frame-root-window my/pet-desk--frame)))
		  (set-window-point window (point-min))
		  (set-window-hscroll window 0)))
      (setq my/pet-desk--drawn-state state)
      t)))

(defun my/pet-desk--show (position)
  (unless (equal position my/pet-desk--position)
    (set-frame-position my/pet-desk--frame (car position) (cdr position))
    (setq my/pet-desk--position position))
  (unless (eq (frame-visible-p my/pet-desk--frame) t)
    (save-selected-window (make-frame-visible my/pet-desk--frame))))

(defun my/pet-desk--hide ()
  (when (and (frame-live-p my/pet-desk--frame) (frame-visible-p my/pet-desk--frame))
    (make-frame-invisible my/pet-desk--frame t))
  (setq my/pet-desk--model nil my/pet-desk--sample nil
        my/pet-desk--sample-due nil my/pet-desk--previous-cpu nil))

(defun my/pet-desk--delay (now)
  (let* ((step (my/pet-desk--model-next my/pet-desk--model))
         (deadline (min (+ now 1000) my/pet-desk--sample-due (or step (+ now 1000)))))
    (if (my/pet-desk--model-animated my/pet-desk--model)
        (max 1 (- deadline now))
      1000)))

(defun my/pet-desk--tick ()
  (setq my/pet-desk--timer nil)
  (when (and my/pet-desk--active my/pet-desk--enabled)
    (let ((delay 1000))
      (condition-case nil
          (if-let* ((pet (my/pet-desk--pet-frame))
                    (parent (frame-parent pet))
                    (position (my/pet-desk--place pet parent)))
              (progn
                (my/pet-desk--ensure-view parent)
                (unless my/pet-desk--model
                  (setq my/pet-desk--model (my/pet-desk--make-model)))
                (let* ((now (round (* 1000 (float-time))))
                       (values (append (my/pet-desk--measure now) (my/pet-status)))
                       (state (my/pet-desk--state my/pet-desk--model now values)))
                  (if (my/pet-desk--render state)
                      (progn
                        (my/pet-desk--show position)
                        (setq delay (my/pet-desk--delay now)))
                    (setq delay nil)
                    (my/pet-desk--stop))))
            (my/pet-desk--hide))
        (error (setq delay nil) (my/pet-desk--stop)))
      (when (and delay my/pet-desk--active my/pet-desk--enabled)
        (setq my/pet-desk--timer (run-at-time (/ delay 1000.0) nil #'my/pet-desk--tick))))))

(defun my/pet-desk--start ()
  (when (and my/pet-desk--active my/pet-desk--enabled (not my/pet-desk--timer)
             (my/pet-desk-available-p))
    (my/pet-desk--tick)))

(defun my/pet-desk--stop ()
  (when my/pet-desk--timer
    (cancel-timer my/pet-desk--timer)
    (setq my/pet-desk--timer nil))
  (my/pet-desk--hide)
  (my/pet-desk--delete-view))

(defun my/pet-desk--on ()
  (setq my/pet-desk--active t)
  (my/pet-desk--start))

(defun my/pet-desk--off ()
  (setq my/pet-desk--active nil)
  (my/pet-desk--stop))

(defun my/pet-desk ()
  "ペットの隣にある机の表示を切り替える。"
  (interactive)
  (setq my/pet-desk--enabled (not my/pet-desk--enabled))
  (if my/pet-desk--enabled (my/pet-desk--start) (my/pet-desk--stop)))

(my/pet-define-plugin 'desk :on #'my/pet-desk--on :off #'my/pet-desk--off)

(provide 'pet-desk)
