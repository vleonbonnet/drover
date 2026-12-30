;;; drover-failing.el --- Give routines that keep failing to an agent  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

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

;; A routine runs with nobody watching: an automation of OpenCode's
;; service, or a prompt of drover's queue (see `drover-routines').  One
;; that failed told nobody, and a job that ran every week could fail for
;; a month unseen.
;;
;; `drover-failing-mode' reads this host's routines every
;; `drover-failing-interval' seconds, and gives one that fails to an
;; agent, not to the user: to the session that created it, or to a new
;; session when that one is archived or gone.  The agent is told what
;; failed and how, and to fix the routine, run it at another time, pause
;; it or delete it, asking the user only what it cannot decide.
;;
;; A routine whose next run comes within `drover-failing-soon' seconds
;; may recover by itself: it is given once it failed
;; `drover-failing-patience' times in a row.  One that runs later than
;; that, or that will not run again, is given at its first failure.
;; One given is given again only when it failed again since, as often,
;; the failures of the first hour apart, which the agent has for its
;; work; and `drover-failing-attempts' times at most until it succeeds,
;; the last telling the agent to pause it and tell the user why.
;;
;; What was given is kept in `failing.eld' of `drover-state-directory'.
;; Each host gives its own routines, to its own sessions.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)
(require 'drover-links)
(require 'drover-routines)

(declare-function drover-schedule-deliver "drover-schedule" (target prompt &rest properties))
(declare-function drover-schedule-session-target "drover-schedule" (session))
(declare-function drover-summary-redact "drover-summary" (text))

(defgroup drover-failing nil
  "Give routines that keep failing to an agent."
  :group 'drover
  :prefix "drover-failing-")

(defcustom drover-failing-interval 300
  "Seconds between two looks at how this host's routines went."
  :type 'number
  :group 'drover-failing)

(defcustom drover-failing-soon 3600
  "Seconds within which a routine's next run may show it recovered.
A routine that runs again sooner is given to an agent only once it
failed `drover-failing-patience' times in a row; another at once.  It
is also how long the agent given a routine has before its failures
count again."
  :type 'number
  :group 'drover-failing)

(defcustom drover-failing-patience 3
  "Failures in a row after which a routine that runs often is given to an agent."
  :type 'natnum
  :group 'drover-failing)

(defcustom drover-failing-attempts 3
  "Times at most a routine is given to an agent until a run of it succeeds."
  :type 'natnum
  :group 'drover-failing)

(defconst drover-failing--recent 86400
  "Seconds within which a routine must have failed last to be given.
One that failed before, while no Emacs ran or before the mode came, is
left as it is.")

(defconst drover-failing--period (* 30 86400)
  "Seconds of runs looked at.")

(defconst drover-failing--version 1
  "Version of the format of `drover-failing-file'.")

(defconst drover-failing--shown 3
  "Failures at most an agent is shown, the newest.")

;;;; What was given

(defvar drover-failing--given nil
  "What was given, or nil until read: a hash table by routine's identifier.
Each value is a plist: :upto, when the newest failure given happened;
:at, when it was given; :count, how many times in a row.")

(defun drover-failing-file ()
  "Return the file of the routines given to agents."
  (expand-file-name "failing.eld" drover-state-directory))

(defun drover-failing--table ()
  "Return the table of the routines given, read the first time."
  (or drover-failing--given
      (let ((table (make-hash-table :test #'equal)))
        (condition-case err
            (dolist (entry (drover-read-data (drover-failing-file) drover-failing--version :entries))
              (pcase entry
                (`(,(and id (pred stringp)) ,(and upto (pred numberp)) ,(and at (pred numberp))
                   ,(and count (pred natnump)))
                 (puthash id (list :upto upto :at at :count count) table))))
          (error (drover-warn "The routines given to agents do not read, and are written anew: %s"
                              (drover-error-message err))))
        (setq drover-failing--given table))))

(defun drover-failing--save ()
  "Write the routines given, without those given before the runs looked at."
  (let ((oldest (- (float-time) (* 2 drover-failing--period)))
        (entries nil))
    (maphash (lambda (id entry)
               (when (> (plist-get entry :at) oldest)
                 (push (list id (plist-get entry :upto) (plist-get entry :at) (plist-get entry :count)) entries)))
             (drover-failing--table))
    (drover-write-data (drover-failing-file) "Routines that failed, given to agents"
                       drover-failing--version :entries (nreverse entries))))

(defun drover-failing--note (id entry)
  "Keep ENTRY as what was given of the routine ID, or forget it when nil."
  (if entry
      (puthash id entry (drover-failing--table))
    (remhash id (drover-failing--table)))
  (drover-failing--save))

;;;; Judging a routine

(defun drover-failing--run-time (run)
  "Return when RUN ended, or began, or 0."
  (or (plist-get run :ended) (plist-get run :time) 0))

(defun drover-failing--streak (routine)
  "Return the runs of ROUTINE that failed since it last succeeded, newest first.
Runs that did not happen, skipped or while automations were disabled,
tell nothing either way."
  (let ((runs (reverse (plist-get routine :runs)))
        (streak nil))
    (while (and runs (not (member (plist-get (car runs) :outcome) '("fired" "late" "sent"))))
      (when (member (plist-get (car runs) :outcome) '("failed" "interrupted"))
        (push (car runs) streak))
      (setq runs (cdr runs)))
    (nreverse streak)))

(defun drover-failing--next (routine streak now)
  "Return when ROUTINE runs again, a float time, `never', or nil.
Nil for one the user, or an agent, paused, cancelled or deleted: it is
settled.  `often' for one waiting for an event, which may come any time.
STREAK is its failures, newest first, and NOW the time.  OpenCode pauses
an automation that cannot run any more, as its folder is gone: its run
then failed as it was paused."
  (pcase (plist-get routine :status)
    ((or "active" "pending")
     (if-let* ((next (plist-get routine :next))) (max next now) 'often))
    ("paused"
     (and (numberp (plist-get routine :updated))
          (<= (plist-get routine :updated) (+ (drover-failing--run-time (car streak)) 5))
          'never))
    ((or "done" "failed" "interrupted") 'never)))

(defun drover-failing--due (routine entry now)
  "Return what to give of ROUTINE at NOW, a plist, or nil when nothing.
ENTRY is what was given of it last, or nil.  The plist has :streak, its
failures newest first; :next, as `drover-failing--next' tells it; and
:count, how many times it is given in a row, this one included."
  (when-let* ((streak (drover-failing--streak routine))
              (newest (drover-failing--run-time (car streak)))
              ((< (- now newest) drover-failing--recent))
              (next (drover-failing--next routine streak now)))
    (let* ((again (and entry (<= (drover-failing--run-time (car (last streak))) (plist-get entry :upto))))
           (count (if again (plist-get entry :count) 0))
           (after (if again (max (plist-get entry :upto) (+ (plist-get entry :at) drover-failing-soon)) 0))
           (fresh (seq-count (lambda (run) (> (drover-failing--run-time run) after)) streak)))
      (when (and (> fresh 0)
                 (< count drover-failing-attempts)
                 (or (eq next 'never)
                     (>= fresh drover-failing-patience)
                     (and (numberp next) (> (- next now) drover-failing-soon))))
        (list :streak streak :next next :count (1+ count))))))

;;;; Telling the agent

(defun drover-failing--time (time)
  "Return TIME, a float time, as the agent reads it, in the local zone."
  (format-time-string "%Y-%m-%d %H:%M %Z" time))

(defun drover-failing--fenced (text)
  "Return TEXT, from outside, in a Markdown block no line of it ends."
  (let ((fence "```"))
    (while (string-search fence text)
      (setq fence (concat fence "`")))
    (concat fence "\n" (string-trim-right text) "\n" fence)))

(defun drover-failing--prompt (routine due new)
  "Return what the agent given ROUTINE is told, Markdown.
DUE is as `drover-failing--due' returns it.  NEW is non-nil for a
session started for it."
  (require 'drover-summary)
  (let* ((streak (plist-get due :streak))
         (failures (length streak))
         (automation (equal (plist-get routine :source) "automation"))
         (next (plist-get due :next))
         (last (>= (plist-get due :count) drover-failing-attempts))
         (text (plist-get routine :text)))
    (string-join
     (delq
      nil
      (list
       (format "A scheduled job of this host fails, and nobody watches it: “%s” (%s%s%s)."
               (or (plist-get routine :name) "unnamed")
               (if automation "OpenCode's automation " "drover's scheduled prompt ")
               (plist-get routine :id)
               (if-let* ((trigger (plist-get routine :trigger))) (concat ", " trigger) ""))
       (format "It failed %s, last on %s.  %s"
               (if (= failures 1) "once" (format "%d times in a row" failures))
               (drover-failing--time (drover-failing--run-time (car streak)))
               (cond ((eq next 'never) "It will not run again by itself.")
                     ((numberp next) (format "It runs again on %s." (drover-failing--time next)))
                     (t "It runs again at its next event.")))
       (concat "Its last failures, as recorded:\n"
               (drover-failing--fenced
                (mapconcat (lambda (run)
                             (format "%s: %s" (drover-failing--time (drover-failing--run-time run))
                                     (drover-summary-redact (or (plist-get run :output) "no reason recorded"))))
                           (seq-take streak drover-failing--shown) "\n")))
       (and (stringp text) (not (string-blank-p text))
            (concat "What it runs:\n" (drover-failing--fenced (drover-summary-redact text))))
       (if new
           "The session that created it is archived or gone, so this one was started for it."
         "It was created here, or prompts this session.")
       (concat "Find out why it fails.  Then fix it, have it run at another time, or, when nobody needs it any more, "
               "pause or delete it"
               (if automation ", with your automation tools" ", through drover")
               ".  Do now what its failed runs should have done, when that still matters.")
       (and last (format "It was given to an agent %d times before, and still fails: it will not be given again.  %s"
                         (1- (plist-get due :count))
                         "Unless you are sure of your fix, pause it and tell the user why."))
       (concat "The user is not told of this.  Ask them only for what you cannot decide or do yourself, and say what "
               "that is in the first line of your reply.  Otherwise end with one line beginning with “Done:”.")))
     "\n\n")))

;;;; Giving it to a session

(defvar drover-failing--refused (make-hash-table :test #'equal)
  "Routines no session took, by identifier, to when that was tried last.
Each is tried again after `drover-failing-soon' seconds.")

(defun drover-failing--record (engine id)
  "Return the session at the top of the tree of ENGINE's session ID, or nil.
Nil too when it is archived."
  (when-let* ((key (cons engine id))
              (session (seq-find (lambda (session) (equal (drover-session-engine-key session) key))
                                 (drover-known-sessions nil t)))
              (top (or (drover-index-session (drover-index-root (drover-session-key session))) session))
              ((null (drover-session-host top)))
              ((not (drover-session-archived-p top))))
    top))

(defun drover-failing--target (routine)
  "Return where the prompt telling of ROUTINE goes, as the queue takes it, or nil.
To the session that created it, else, for a prompt of the user's, to
the one it prompts.  Nil when that session is archived or gone.  Of an
automation of OpenCode, the service's record tells whether it is, as
drover lists its newest sessions alone."
  (require 'drover-schedule)
  (let ((owner (plist-get routine :owner)))
    (cond
     (owner
      (unless (or (plist-get owner :archived)
                  (drover--archive-lookup (cons 'opencode (plist-get owner :id))))
        (let ((record (drover-failing--record 'opencode (plist-get owner :id))))
          (cond
           ((and record (drover-supports-p record :submit)) (drover-schedule-session-target record))
           ((and (memq 'opencode (drover-backends)) (plist-get owner :directory))
            (list :link (drover-links-link (list :engine 'opencode :id (plist-get owner :id) :host nil))
                  :backend 'opencode
                  :directory (file-name-as-directory (plist-get owner :directory))
                  :title (or (plist-get owner :title) "")))))))
     ((equal (plist-get routine :source) "automation") nil)
     (t
      (when-let* ((conversation (drover-routines--conversation (or (plist-get routine :by-link)
                                                                   (plist-get routine :link))))
                  (record (drover-failing--record (car conversation) (cdr conversation)))
                  ((drover-supports-p record :submit)))
        (drover-schedule-session-target record))))))

(defun drover-failing--directory (routine)
  "Return the directory a session started for ROUTINE works in.
The routine's, or the nearest above it that exists, as a worktree
deleted may be why it fails; else the home directory."
  (let ((directory (plist-get routine :directory)))
    (while (and directory (not (file-directory-p directory)))
      (setq directory (file-name-parent-directory directory)))
    (file-name-as-directory (expand-file-name (or directory "~/")))))

(defun drover-failing--backend (routine)
  "Return the backend starting a session for ROUTINE, or nil.
OpenCode for its own automations, which its agents alone can change,
else the first the user prefers."
  (let ((startable (seq-filter (lambda (backend)
                                 (and (functionp (drover-backend-property backend :create))
                                      (drover-backend-engines backend)))
                               (drover-backends))))
    (if (and (equal (plist-get routine :source) "automation") (memq 'opencode startable))
        'opencode
      (car (drover-preferred-backends startable)))))

(defun drover-failing--start (routine text failed)
  "Start a session for ROUTINE in no window, and queue TEXT for it.
Call FAILED with why, a line, when none starts."
  (let ((backend (drover-failing--backend routine)))
    (if (null backend)
        (funcall failed "no harness starts sessions here")
      (save-window-excursion
        (save-current-buffer
          (drover-quietly
            (funcall (drover-backend-property backend :create)
                     (drover-failing--directory routine) (car (drover-backend-engines backend))
                     (list :title (drover-bound-line (concat "Failing job: " (or (plist-get routine :name) "unnamed")) 100)
                           :hidden t)
                     (lambda (session)
                       (drover-with-reporting "failing routine"
                         (condition-case err
                             (drover-schedule-deliver (drover-schedule-session-target session) text
                                                      :hidden t :origin "failing")
                           (error (funcall failed (drover-error-message err))))))
                     (lambda (why)
                       (drover-with-reporting "failing routine"
                         (funcall failed (format "%s" why)))))))))))

(defun drover-failing--give (routine due now)
  "Give ROUTINE, failing as DUE tells at NOW, to an agent.
It is noted given before, so that nothing gives it twice, and as it was
when no session takes it, for a later look to try again."
  (require 'drover-schedule)
  (let* ((id (plist-get routine :id))
         (before (gethash id (drover-failing--table)))
         (failed (lambda (why)
                   (drover-failing--note id before)
                   (puthash id now drover-failing--refused)
                   (drover-warn "No session took the failing job “%s”: %s"
                                (plist-get routine :name) (drover-bound-line why)))))
    (drover-failing--note id (list :upto (drover-failing--run-time (car (plist-get due :streak)))
                                   :at now :count (plist-get due :count)))
    (condition-case err
        (if-let* ((target (drover-failing--target routine)))
            (drover-schedule-deliver target (drover-failing--prompt routine due nil)
                                     :hidden t :origin "failing")
          (drover-failing--start routine (drover-failing--prompt routine due t) failed))
      (error (funcall failed (drover-error-message err))))))

;;;; Looking

(defvar drover-failing--timer nil
  "Timer looking at the routines, or nil.")

(defun drover-failing-check (&optional now)
  "Give this host's routines that fail to agents, as they stand at NOW.
Return the identifiers of those given."
  (let ((now (or now (float-time)))
        (given nil))
    (dolist (routine (drover-routines-recent (- now drover-failing--period) (1+ now)))
      (when-let* ((id (plist-get routine :id))
                  ((> (- now (gethash id drover-failing--refused 0)) drover-failing-soon))
                  (due (drover-failing--due routine (gethash id (drover-failing--table)) now)))
        (drover-failing--give routine due now)
        (push id given)))
    (nreverse given)))

(defun drover-failing--look ()
  "Look at the routines, from the timer."
  (drover-with-reporting "failing routines"
    (drover-failing-check)))

;;;###autoload
(define-minor-mode drover-failing-mode
  "Give this host's scheduled jobs that keep failing to an agent.
OpenCode's automations, and the prompts of drover's queue: the session
that created one that fails, or a new session when that one is archived
or gone, is told to fix it, and to ask you only what it cannot decide.
A job that runs again within `drover-failing-soon' seconds is given
after `drover-failing-patience' failures in a row, another at its first."
  :global t
  :group 'drover
  (when (timerp drover-failing--timer)
    (cancel-timer drover-failing--timer))
  (setq drover-failing--timer nil)
  (when drover-failing-mode
    (drover-start)
    ;; Not at once: as Emacs starts, the sessions are not listed yet.
    (setq drover-failing--timer (run-at-time drover-failing-interval drover-failing-interval
                                             #'drover-failing--look))))

;; Package reloaders read it: turned on while on, the timer runs the
;; functions as loaded anew.
(put 'drover-failing-mode 'restart-on-reload t)

(defun drover-failing-unload-function ()
  "Disable `drover-failing-mode' before unloading."
  (drover-failing-mode -1)
  nil)

(provide 'drover-failing)
;;; drover-failing.el ends here
