;;; pet-speech.el --- ペットの発話順を管理する -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'pet-queue "pet/pet-queue")

(declare-function elpet-set-state "elpet")
(declare-function elpet-say "elpet-state")
(defvar elpet-mode)
(defvar my/pet--running)

(defcustom my/pet-speech-gap 10
  "ペットの発話の間に空ける秒数。"
  :group 'my/pet
  :type 'natnum)

(cl-defstruct (my/pet--utterance (:constructor my/pet--make-utterance))
  priority state text queued valid key cooldown)

(defvar my/pet--reactions nil)
(defvar my/pet--reaction-timer nil)
(defvar my/pet--last-reaction (make-hash-table :test #'equal))
(defvar my/pet--last-spoken nil)
(defvar my/pet--speech-history nil)

(defun my/pet--on-cooldown-p (key cooldown now)
  (let ((last (gethash key my/pet--last-reaction)))
    (and last (> cooldown 0) (< (- now last) cooldown))))

(defun my/pet--speech-discard-p (utterance now)
  (let ((cooldown (my/pet--utterance-cooldown utterance))
        (valid (my/pet--utterance-valid utterance)))
    (or (>= (- now (my/pet--utterance-queued utterance)) 60)
        (and cooldown (my/pet--on-cooldown-p (my/pet--utterance-key utterance) cooldown now))
        (and valid (not (funcall valid))))))

(defun my/pet--speech-cancel-timer ()
  (when my/pet--reaction-timer
    (cancel-timer my/pet--reaction-timer)
    (setq my/pet--reaction-timer nil)))

(defun my/pet--speech-off ()
  (my/pet--speech-cancel-timer)
  (setq my/pet--reactions nil my/pet--last-spoken nil))

(defun my/pet--speech-render (utterance now)
  (let ((state (my/pet--utterance-state utterance))
        (text (my/pet--utterance-text utterance)))
    (elpet-set-state state)
    (elpet-say text)
    (setq my/pet--last-spoken now)
    (when (my/pet--utterance-cooldown utterance)
      (puthash (my/pet--utterance-key utterance) now my/pet--last-reaction))
    (push (list now (my/pet--utterance-priority utterance) state text) my/pet--speech-history)
    (when-let* ((last (nthcdr 19 my/pet--speech-history)))
      (setcdr last nil))))

(defun my/pet--flush-reactions ()
  (let* ((now (float-time))
         (idle (current-idle-time))
         (ready (and idle (>= (float-time idle) 1.5) (not (input-pending-p)))))
    (setq my/pet--reactions
          (cl-delete-if (lambda (utterance) (my/pet--speech-discard-p utterance now))
                        my/pet--reactions))
    (while (and ready my/pet--reactions
                (or (null my/pet--last-spoken)
                    (>= (- now my/pet--last-spoken) my/pet-speech-gap)))
      (let ((utterance (pop my/pet--reactions)))
        (unless (my/pet--speech-discard-p utterance now)
          (my/pet--speech-render utterance now))))
    (unless my/pet--reactions
      (my/pet--speech-cancel-timer))))

(defun my/pet--speech-enqueue (priority state text &optional valid key cooldown)
  (when (and my/pet--running (bound-and-true-p elpet-mode))
    (let ((utterance (my/pet--make-utterance
                      :priority priority :state state :text text :queued (float-time)
                      :valid valid :key key :cooldown cooldown)))
      (setq my/pet--reactions
            (cl-stable-sort (append my/pet--reactions (list utterance))
                            #'> :key #'my/pet--utterance-priority))
      (unless my/pet--reaction-timer
        (setq my/pet--reaction-timer (run-at-time 0 0.2 #'my/pet--flush-reactions))))))

(cl-defun my/pet-react (key state text &key (cooldown 300) (priority 5))
  "入力が落ち着いたら優先度PRIORITYでSTATEとTEXTを出す。
KEYごとにCOOLDOWN秒あける。"
  (when (and my/pet--running (bound-and-true-p elpet-mode))
    (let ((now (float-time))
          (priority (my/pet--priority 'plugin key priority)))
      (unless (or (my/pet--on-cooldown-p key cooldown now)
                  (and (> cooldown 0)
                       (cl-find-if (lambda (utterance)
                                     (and (my/pet--utterance-cooldown utterance)
                                          (equal key (my/pet--utterance-key utterance))
                                          (not (my/pet--speech-discard-p utterance now))))
                                   my/pet--reactions)))
        (my/pet--speech-enqueue priority state text nil key cooldown)))))

(provide 'pet-speech)
