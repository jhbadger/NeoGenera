;;;; 69-notifications.lisp -- notifications: messages that arrive by themselves, as in Genera.
;;;;
;;;; Something happens while you are busy with something else -- a background process gets an error or finishes, a reminder falls due --
;;;; and the system tells you without stopping what you are doing.  (NOTIFY "text") records a notification, shows it on the bottom
;;;; line until the next key or click, and counts it in the who-line ("Notifications: 2") until you have read it.  They are kept
;;;; (the newest 200), so a message that went by can be looked at again:
;;;;
;;;;   :notifications        show the new ones (they are marked read);  :notifications all  shows every one
;;;;   :clear-notifications  forget them
;;;;   :remind 90 text       a notification of kind :reminder after 90 seconds (the text is the rest of the line)
;;;;
;;;; A process started with (process-run-function '(:name "Long job" :notify t) ...) notifies when it finishes, and the error of any
;;;; background process is a notification of kind :error.  NOTIFY is also for your own programs.

(in-package :cl)

(defstruct (notification (:constructor %make-notification (id time kind source text)) (:copier nil))
  id time kind source text (read nil))

(defmethod print-object ((n notification) stream)
  (format stream "#<NOTIFICATION ~D ~(~A~) ~S>" (notification-id n) (notification-kind n) (notification-text n)))

(defvar *notifications* nil "The notifications, newest first (see NOTIFY).")
(defparameter *notification-limit* 200 "How many notifications are kept.")
(defvar *notification-counter* 0)

(defun notifications-unread ()
  "How many notifications have not been read (shown by :notifications)."
  (count-if-not #'notification-read *notifications*))

(defun notify (text &key (kind :info) source)
  "Record a notification: TEXT, of KIND (:info, :error, :reminder, ...), from SOURCE (a string such as a process name, or NIL).  It is shown on
the bottom line of the window system until the next key or click, and counted in the who-line until it is read (:notifications).
Returns the notification.  It may be called from any process."
  (let ((n (%make-notification (setq *notification-counter* (+ 1 *notification-counter*)) (get-universal-time) kind source (princ-to-string text))))
    (setq *notifications* (cons n *notifications*))
    (when (> (length *notifications*) *notification-limit*) (setq *notifications* (subseq *notifications* 0 *notification-limit*)))
    (let ((wm *wm*))
      (when wm
        (setf (wm-message wm) (format nil "~A~@[ ~A~]: ~A   (:notifications lists them)" (if (eq kind :error) "Error" "Notification") source (notification-text n))
              (wm-dirty wm) t)))
    n))

(defun clear-notifications ()
  "Forget all the notifications."
  (setq *notifications* nil)
  (when *wm* (setf (wm-dirty *wm*) t))
  t)

(defun %notification-line (n)
  (multiple-value-bind (sec min hour) (decode-universal-time (notification-time n))
    (format nil "~2,'0D:~2,'0D:~2,'0D  ~(~A~)~@[ ~A~]: ~A" hour min sec (notification-kind n) (notification-source n) (notification-text n))))

(defun show-notifications (&optional all (stream *standard-output*))
  "Print the unread notifications (all of them with ALL), oldest first, and mark them read.  Returns how many were shown."
  (let ((shown (reverse (if all *notifications* (remove-if #'notification-read *notifications*)))))
    (if (null shown)
        (format stream "~&~A~%" (if all "No notifications." "No new notifications.  (:notifications all shows the old ones)"))
        (dolist (n shown) (format stream "~&~A~%" (%notification-line n))))
    (dolist (n shown) (setf (notification-read n) t))
    (when *wm* (setf (wm-dirty *wm*) t))
    (length shown)))

(define-command (notifications :documentation "Show the new notifications (and mark them read): :notifications, or :notifications all")
    ((which word :default ""))
  (show-notifications (string-equal which "all")))

(define-command (clear-notifications :documentation "Forget all the notifications") ()
  (clear-notifications)
  (format t "~&Notifications cleared~%"))

(defun remind (seconds text)
  "After SECONDS, record a notification of kind :reminder with TEXT.  Returns the process that waits."
  (unless (and (realp seconds) (>= seconds 0) (<= seconds 86400)) (error "REMIND: the time is a number of seconds from 0 to 86400, not ~S" seconds))
  (process-run-function "Reminder" (lambda () (process-sleep seconds) (notify text :kind :reminder))))

(define-command (remind :documentation "Be notified after some seconds: :remind 90 stir the sauce")
    ((seconds word :prompt "Seconds") (text string :prompt "Reminder" :default ""))
  (let ((n (ignore-errors (let ((*read-default-float-format* 'double-float)) (read-from-string seconds)))))
    (if (and (realp n) (>= n 0) (<= n 86400))
        (progn (remind n (if (string= text "") "Reminder" text)) (format t "~&I will remind you in ~A second~:P~%" seconds))
        (format t "~&:remind needs a number of seconds (up to 86400) and then the text, as in :remind 90 stir the sauce~%"))))

;;; processes: with :notify t the end of a process is a notification (the error of any process is one too: see %ANNOUNCE-PROCESS-ERROR in 70-peek.lisp)

(defun %announce-process-finished (p)
  (case (process-state p)
    (:done (notify (format nil "Process ~A finished" (process-name p))))
    (:killed (notify (format nil "Process ~A was killed" (process-name p))))
    (t nil)))                                                                   ; an error was announced when it happened

(setq *process-finish-hook* #'%announce-process-finished)
