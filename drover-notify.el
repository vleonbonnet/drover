;;; drover-notify.el --- Desktop notifications of the sessions needing you  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: tools, convenience

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; `drover-notify-mode' tells on the desktop of the sessions listed as
;; they come to need you: waiting on a request, their turn failed, or
;; ended unseen.  Only the sessions you chose to be notified of do (see
;; `drover-toggle-notify', `!' on a session), none by default: the count
;; of the mode line and the list tell of every one already.  A session
;; running a command past its timeout is told whatever the choice (see
;; `drover-stall-mode'): nothing else tells of it.  Those of
;; other hosts are told too, as their records tell them, the choice
;; their owner's: the owner tells its own desktop and phones, another
;; screen, and nothing is told twice here of one change, nor again once
;; a host not heard from for a while is back, its session needing you
;; as it did.
;;
;; It follows `drover-changed-hook', as the count and the pushes to
;; phones do, so that the sessions of every front end are told alike,
;; and the front ends' own notifications can be turned off.  A session
;; is told once it stood so `drover-notify-delay' seconds, unless you
;; look at it then, and again when it comes to need you otherwise, as
;; another request; its notification goes once it no longer needs you,
;; seen or answered.  Choosing to be notified of a session needing you
;; tells nothing of what you just saw: only what comes after.  Sessions
;; found needing you as the mode starts, and those a backend reports
;; late, as Emacs starts, needing you since before, are not told either.
;;
;; `drover-notify-function' shows a notification: by default with the
;; notifications of the operating system, as opencode.el shows its own.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 52))
  (load "drover-core" nil t))

(declare-function opencode-notify-os-native "opencode-notify" (notification))

(defcustom drover-notify-function #'drover-notify-native
  "Function showing a notification of a session needing you, or of a budget.
It is called with a plist:

 :key      the session's key, (BACKEND . ID); nil for a budget
 :id       a string naming the session's notifications
 :session  the session's record; nil for a budget
 :status   its status: `waiting', `failed' or `done'
 :kind     for a session waiting, the kind of its oldest request,
           `permission' or `question'; else nil
 :title    the session's title, on a line, and the host owning it
           for a session of another host
 :host     the name of the host owning the session, nil for this one
 :body     why it needs you, on a line
 :engine   the engine running it, a symbol, or nil
 :buffer   the buffer you answer it in, or nil
 :form     a form showing that session, printable, for a click to run
 :budget   for a budget passing a threshold of its cap (see
           `drover-budget-mode'), what `drover-budget-notification'
           tells of it; absent for a session

It returns a function of no argument removing the notification, which
drover calls once the session no longer needs you, or once the budget
passes no threshold; any other value when it cannot be removed."
  :type '(choice (function-item drover-notify-native) function)
  :group 'drover)

(defcustom drover-notify-unheard-wait 120
  "Seconds the notifications of a session whose backend went wait for it.
A backend registered anew, as the proxy of another host is once the
remote layer restarts, lists its sessions again: needing you as before,
they are not told again.  One not back by then has its notifications
removed."
  :type 'number
  :group 'drover)

(defcustom drover-notify-delay 1
  "Seconds a session stands in need of you before it is told.
A request answered at once, as by a rule of its front end, or a status
passing through tells nothing."
  :type 'number
  :group 'drover)

(defvar drover-notify-looking-function #'drover-notify-looking-p
  "Function of a session record, non-nil when you look at that session.
A session you look at is not told: you see it already.")

;;;; State

(cl-defstruct (drover-notify--state (:constructor drover-notify--state-make)
                                    (:copier nil))
  "What the notifications of sessions keep."
  ;; First, whatever the version: see `drover-layout-current-p'.
  (stamp (drover-layout 'drover-notify--state)
         :documentation "The layouts of the types it was made of.")
  (started nil :documentation "When the mode started, a float time.")
  (needs (make-hash-table :test #'equal)
         :documentation "The sessions needing you, told or not: signatures by key.")
  (shown (make-hash-table :test #'equal)
         :documentation "What was told, (SIGNATURE . REMOVE) by key; REMOVE nil when untold.")
  (pending (make-hash-table :test #'equal)
           :documentation "What is to be told, (SIGNATURE . DUE) by key.")
  (timer nil :documentation "Timer telling what is due.")
  (gone (make-hash-table :test #'equal)
        :documentation "Sessions whose backend went, by key: when it went, a float time.")
  (gone-timer nil :documentation "Timer forgetting the sessions whose backend did not come back."))

(drover-note-layout 'drover-notify--state)

(defvar drover-notify--state nil
  "What the notifications of sessions keep while `drover-notify-mode' is on.")

(defun drover-notify--current ()
  "Return the state of notifications, or nil.
One another version of drover made, as drover's files loaded anew while
the mode ran leave it, is carried over by the names of its slots (see
`drover-layout-carried'), what it told kept and its timers armed anew;
one whose layout is not known is dropped."
  (when drover-notify--state
    (if (drover-layout-current-p drover-notify--state 'drover-notify--state)
        drover-notify--state
      (let ((carried (drover-layout-carried drover-notify--state 'drover-notify--state
                                            #'drover-notify--state-make)))
        (setq drover-notify--state carried)
        (if carried
            (drover-notify--rearm carried)
          (drover-stale-layout "the state of notifications"))
        carried))))

(defun drover-notify--rearm (state)
  "Arm STATE's timers anew, carried over from a state another version made.
Those it holds lead to that state, and are cancelled."
  (dolist (timer (list (drover-notify--state-timer state) (drover-notify--state-gone-timer state)))
    (when (timerp timer)
      (cancel-timer timer)))
  (setf (drover-notify--state-timer state) nil
        (drover-notify--state-gone-timer state) nil)
  (drover-notify--schedule state)
  (when (> (hash-table-count (drover-notify--state-gone state)) 0)
    (drover-notify--schedule-forget state)))

;;;; What needs you

(defun drover-notify--unheard-p (key)
  "Return non-nil when the host or backend of the session KEY is not heard now.
Its record is as its host last told it (see `drover-session-stale'),
or its backend is not registered now, as the proxy of another host
while the remote layer restarts: what was told of it stands, until its
host or its backend tells more."
  (if-let* ((record (drover-index-session key)))
      (drover-session-stale record)
    (not (memq (car key) (drover-backends)))))

(defun drover-notify-looking-p (session)
  "Return non-nil when you look at SESSION.
That is when you look at it (see `drover-looking-at-p'), or at the
session you answer it from (see `drover-attention-target')."
  (let ((target (drover-attention-target session)))
    (or (drover-looking-at-p session)
        (and (not (eq target session))
             (drover-looking-at-p target)))))

(defun drover-notify--new-p (state record)
  "Return non-nil when RECORD came to need you once STATE's mode ran.
Not when it needed you before, as a session a backend reports late as
Emacs starts, or one whose status tells no start."
  (when-let* ((since (drover-session-since record)))
    (>= since (drover-notify--state-started state))))

;;;; Following sessions

(defun drover-notify--remove (state key)
  "Remove what STATE told of session KEY, if anything."
  (when-let* ((entry (gethash key (drover-notify--state-shown state))))
    (remhash key (drover-notify--state-shown state))
    (when (functionp (cdr entry))
      (drover-with-reporting "notification"
        (funcall (cdr entry))))))

(defun drover-notify--consider (state key)
  "Bring what STATE tells of session KEY up to date with the session.
A session needing you otherwise than STATE noted it before is told
once due, if you chose so; otherwise, what it was told goes.  A
session of a host not heard from is left as it was noted, so that it
is not told again once its host is back, needing you as before."
  (cond
   ((not (drover-notify--unheard-p key))
    (when (gethash key (drover-notify--state-gone state))
      (remhash key (drover-notify--state-gone state))
      (when (and (zerop (hash-table-count (drover-notify--state-gone state)))
                 (drover-notify--state-gone-timer state))
        (cancel-timer (drover-notify--state-gone-timer state))
        (setf (drover-notify--state-gone-timer state) nil)))
    (drover-notify--consider-heard state key))
   ((drover-index-session key))
   ((or (gethash key (drover-notify--state-needs state)) (gethash key (drover-notify--state-shown state))
        (gethash key (drover-notify--state-pending state)))
    (unless (gethash key (drover-notify--state-gone state))
      (puthash key (float-time) (drover-notify--state-gone state))
      (drover-notify--schedule-forget state)))))

(defun drover-notify--schedule-forget (state)
  "Arm STATE's timer forgetting the sessions whose backend did not come back."
  (unless (drover-notify--state-gone-timer state)
    (setf (drover-notify--state-gone-timer state)
          (run-at-time drover-notify-unheard-wait nil
                       (let ((link (drover-link state)))
                         (lambda ()
                           (drover-with-reporting "notifications"
                             (let ((state (drover-linked link)))
                               (setf (drover-notify--state-gone-timer state) nil)
                               (when (eq state (drover-notify--current))
                                 (drover-notify--forget state))))))))))

(defun drover-notify--forget (state)
  "Forget in STATE the sessions whose backend went and is not back in time.
Their notifications are removed; those still waiting are looked at later."
  (let ((now (float-time))
        (gone (drover-notify--state-gone state))
        (due nil))
    (maphash (lambda (key since) (when (>= (- now since) (- drover-notify-unheard-wait 0.05)) (push key due)))
             gone)
    (dolist (key due)
      (remhash key gone)
      (unless (memq (car key) (drover-backends))
        (drover-notify--consider-heard state key)))
    (when (> (hash-table-count gone) 0)
      (drover-notify--schedule-forget state))
    (drover-notify--schedule state)))

(defun drover-notify--consider-heard (state key)
  "Bring what STATE tells of session KEY, its host heard from, up to date.
See `drover-notify--consider'."
  (let* ((needs (drover-notify--state-needs state))
         (shown (drover-notify--state-shown state))
         (pending (drover-notify--state-pending state))
         (record (drover-index-needing key))
         (signature (and record (drover-session-need-signature record)))
         (before (gethash key needs)))
    (if signature
        (puthash key signature needs)
      (remhash key needs))
    (cond
     ((or (null signature) (not (drover-notify-told-p record)))
      (remhash key pending)
      (drover-notify--remove state key))
     ((equal signature (car (gethash key shown))))
     ((equal signature (car (gethash key pending))))
     ;; As it stood: it was noted needing you so, before you chose to be
     ;; notified of it, or before the mode ran.
     ((or (equal signature before)
          (and (null before) (not (drover-notify--new-p state record))))
      (remhash key pending)
      (drover-notify--remove state key)
      (puthash key (list signature) shown))
     (t
      (drover-notify--remove state key)
      (puthash key (cons signature (+ (float-time) drover-notify-delay)) pending)))))

(defun drover-notify--follow (state keys)
  "Bring what STATE tells up to date with the sessions KEYS, t for all."
  (when (eq keys t)
    (setq keys (delete-dups (append (hash-table-keys (drover-notify--state-needs state))
                                    (hash-table-keys (drover-notify--state-shown state))
                                    (hash-table-keys (drover-notify--state-pending state))
                                    (hash-table-keys (drover--index-records (drover-index)))))))
  (dolist (key keys)
    (drover-notify--consider state key))
  (drover-notify--schedule state))

(defun drover-notify--changed ()
  "Follow the changes of sessions, as `drover-changed-sessions' tells.
For `drover-changed-hook'."
  (drover-with-reporting "notifications"
    (when-let* ((state (drover-notify--current)))
      (drover-notify--follow state drover-changed-sessions))))

;;;; Telling

(defun drover-notify--schedule (state)
  "Arm STATE's timer for the next notification due, if any."
  (let ((due nil))
    (maphash (lambda (_key entry) (when (or (null due) (< (cdr entry) due)) (setq due (cdr entry))))
             (drover-notify--state-pending state))
    (when (drover-notify--state-timer state)
      (cancel-timer (drover-notify--state-timer state))
      (setf (drover-notify--state-timer state) nil))
    (when due
      (setf (drover-notify--state-timer state)
            (run-at-time (max 0 (- due (float-time))) nil
                         (let ((link (drover-link state)))
                           (lambda ()
                             (drover-with-reporting "notifications"
                               (let ((state (drover-linked link)))
                                 (setf (drover-notify--state-timer state) nil)
                                 (when (eq state (drover-notify--current))
                                   (drover-notify--deliver state)))))))))))

(defun drover-notify--deliver (state)
  "Tell what STATE has due: the sessions still needing you as noted, unseen.
A session whose host went unheard meanwhile is told once its host is
back, if it needs you still: it is noted needing you no more."
  (let ((now (float-time))
        (pending (drover-notify--state-pending state))
        (due nil))
    (maphash (lambda (key entry) (when (<= (cdr entry) (+ now 0.05)) (push (cons key (car entry)) due)))
             pending)
    (pcase-dolist (`(,key . ,signature) due)
      (remhash key pending)
      (when (drover-notify--unheard-p key)
        (remhash key (drover-notify--state-needs state)))
      (when-let* ((record (drover-index-needing key))
                  ((equal (drover-session-need-signature record) signature))
                  ((drover-notify-told-p record)))
        (drover-notify--remove state key)
        (puthash key (cons signature (unless (funcall drover-notify-looking-function record)
                                       (drover-notify--show record)))
                 (drover-notify--state-shown state))))
    (drover-notify--schedule state)))

(defun drover-notify--body (record)
  "Return why RECORD needs you, on a line."
  (let ((request (car (drover-session-requests record)))
        (why (or (drover-session-brief record) (drover-session-detail record))))
    (drover-bound-line
     (pcase (drover-session-status record)
       ((guard (drover-session-overdue record)) (concat "Overdue: " (drover-session-overdue record)))
       ('waiting (if (and request (plist-get request :summary)
                          (not (string-empty-p (plist-get request :summary))))
                     (concat (if (eq (plist-get request :kind) 'question) "Asks: " "Permission: ")
                             (plist-get request :summary))
                   "Waits for you"))
       ('failed (if why (concat "Failed: " why) "Failed"))
       (_ (or why "Turn ended")))
     240)))

(defun drover-notify-notification (record)
  "Return the notification of RECORD, as `drover-notify-function' takes it."
  (let* ((key (drover-session-key record))
         (status (drover-session-status record))
         (request (car (drover-session-requests record))))
    (list :key key
          :id (format "drover:%s:%s" (car key) (cdr key))
          :session record
          :status status
          :kind (and (eq status 'waiting) request
                     (if (eq (plist-get request :kind) 'question) 'question 'permission))
          :title (drover-bound-line
                  (if-let* ((host (drover-session-host record)))
                      (format "%s · %s" (drover-session-display-title record) (drover-host-label host))
                    (format "%s" (drover-session-display-title record)))
                  120)
          :host (drover-session-host record)
          :body (drover-notify--body record)
          :engine (drover-session-engine record)
          :buffer (drover-session-buffer (drover-attention-target record))
          :form `(drover-notify-visit ',key))))

(defun drover-notify--show (record)
  "Tell of RECORD through `drover-notify-function'; return its remover, or nil."
  (let ((remove (drover-with-reporting "notification"
                  (funcall drover-notify-function (drover-notify-notification record)))))
    (and (functionp remove) remove)))

(defun drover-notify-visit (key)
  "Show session KEY, as clicking its notification does.
It is the session you answer it from: a subagent waiting is answered
from the top of its tree (see `drover-attention-target')."
  (drover-open (drover-attention-target (or (drover-index-session key)
                                            (user-error "That session is gone")))))

(defun drover-notify-native (notification)
  "Show NOTIFICATION with the notifications of the operating system.
Through opencode.el's (see `opencode-notify-os-native'): D-Bus, else
terminal-notifier or osascript on macOS, tray notifications on Windows;
in the echo area without them."
  (if (require 'opencode-notify nil t)
      (opencode-notify-os-native
       `((title . ,(plist-get notification :title))
         (message . ,(plist-get notification :body))
         (variant . ,(pcase (plist-get notification :status)
                       ('failed "error") ('waiting "warning") (_ "success")))
         (kind . ,(plist-get notification :status))
         (session . ,(plist-get notification :id))))
    (message "%s: %s" (plist-get notification :title) (plist-get notification :body))
    nil))

;;;; The mode

;;;###autoload
(define-minor-mode drover-notify-mode
  "Tell on the desktop of the sessions listed as they come to need you.
This host's sessions and those of the other hosts it follows (see
`drover-remote-mode'), their owners telling their own desktops too.  A
session waiting on a request, whose turn failed or ended unseen is
told through `drover-notify-function' once it stood so
`drover-notify-delay' seconds, unless you look at it, and its
notification goes once it no longer needs you.  Only the sessions you
chose to be notified of are told, a subagent with the top of its tree
\(see `drover-toggle-notify'), none by default, and those running a
command past its timeout (see `drover-notify-told-p'); and of those, only
what comes to need you after the choice and the mode, not what needed
you before.  Enabling the mode starts the backends; disabling it
removes what it told, which enabling it again while on keeps."
  :global t
  :group 'drover
  (remove-hook 'drover-changed-hook #'drover-notify--changed)
  (if drover-notify-mode
      ;; On already, as after drover's files load anew, what it told stays.
      (let ((state (or (drover-notify--current) (drover-notify--state-make :started (float-time)))))
        (setq drover-notify--state state)
        (add-hook 'drover-changed-hook #'drover-notify--changed)
        (drover-start)
        (drover-notify--follow state t))
    (when-let* ((state (drover-notify--current)))
      (dolist (timer (list (drover-notify--state-timer state) (drover-notify--state-gone-timer state)))
        (when timer
          (cancel-timer timer)))
      (dolist (key (hash-table-keys (drover-notify--state-shown state)))
        (drover-notify--remove state key)))
    (setq drover-notify--state nil)))

;; Package reloaders read it: turned on while on, as after drover's
;; files load anew, the mode keeps what it told; turned off, it would
;; remove its notifications.
(put 'drover-notify-mode 'restart-on-reload t)

(defun drover-notify-unload-function ()
  "Disable `drover-notify-mode' before unloading."
  (drover-notify-mode -1)
  nil)

;; Reloaded with the mode on, follow anew: what was told stays.
(when (bound-and-true-p drover-notify-mode)
  (drover-with-reporting "notifications"
    (unless (drover-notify--current)
      (drover-notify-mode 1))))

(provide 'drover-notify)
;;; drover-notify.el ends here
