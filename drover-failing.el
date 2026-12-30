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
;; session when that one is archived or gone, or is the very one a
;; prompt could not reach.  The agent is told what failed and how, and
;; to fix the routine, run it at another time, pause it or delete it,
;; asking the user only what it cannot decide.
;;
;; A routine whose next run comes within `drover-failing-soon' seconds
;; may recover by itself: it is given once it failed
;; `drover-failing-patience' times in a row.  One that runs later than
;; that, or that will not run again, is given at its first failure; so
;; is a prompt stuck for that long, which the queue tries for ever (see
;; `drover-schedule-stuck').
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
(declare-function drover-schedule-stuck "drover-schedule" (job))
(declare-function drover-schedule-cancel "drover-schedule" (&optional job))
(declare-function drover-schedule-forget "drover-schedule" (id))
(declare-function drover-schedule--jobs "drover-schedule" ())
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
is also how long a prompt is stuck before it counts as failed, and how
long the agent given a routine has before its failures count again."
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

(defun drover-failing--succeeded-p (run)
  "Return non-nil when RUN succeeded."
  (member (plist-get run :outcome) '("fired" "late" "sent")))

(defun drover-failing--streak (routine)
  "Return the runs of ROUTINE that failed since it last succeeded, newest first.
Runs that did not happen, skipped or while automations were disabled,
tell nothing either way."
  (let ((runs (reverse (plist-get routine :runs)))
        (streak nil))
    (while (and runs (not (drover-failing--succeeded-p (car runs))))
      (when (member (plist-get (car runs) :outcome) '("failed" "interrupted"))
        (push (car runs) streak))
      (setq runs (cdr runs)))
    (nreverse streak)))

(defun drover-failing--stuck (routine)
  "Return the prompt of ROUTINE stuck for long, as a run that failed, or nil.
It failed once it was stuck for `drover-failing-soon' seconds, a time
that stays the same as long as it is."
  (when-let* ((stuck (plist-get routine :stuck))
              ((> (plist-get stuck :seconds) drover-failing-soon))
              (since (plist-get stuck :since)))
    (list :time since :ended (+ since drover-failing-soon) :outcome "stuck" :output (plist-get stuck :output))))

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
failures newest first, its prompt stuck among them; :stuck, non-nil
with one; :next, as `drover-failing--next' tells it; :count, how many
times it is given in a row, this one included; and :at, NOW."
  (let* ((stuck (drover-failing--stuck routine))
         (failed (drover-failing--streak routine))
         (streak (if stuck (cons stuck failed) failed))
         ;; One stuck is so now, however long ago it began.
         (next (if stuck
                   (or (drover-failing--next routine streak now) 'never)
                 (and streak
                      (< (- now (drover-failing--run-time (car streak))) drover-failing--recent)
                      (drover-failing--next routine streak now)))))
    (when next
      (let* ((again (and entry
                         (not (seq-some (lambda (run)
                                          (and (drover-failing--succeeded-p run)
                                               (> (drover-failing--run-time run) (plist-get entry :upto))))
                                        (plist-get routine :runs)))))
             (count (if again (plist-get entry :count) 0))
             (after (if again (max (plist-get entry :upto) (+ (plist-get entry :at) drover-failing-soon)) 0))
             (fresh (seq-count (lambda (run) (> (drover-failing--run-time run) after)) streak)))
        (when (and (> fresh 0)
                   (< count drover-failing-attempts)
                   (or stuck
                       (eq next 'never)
                       (>= fresh drover-failing-patience)
                       (and (numberp next) (> (- next now) drover-failing-soon))))
          (list :streak streak :stuck (and stuck t) :next next :count (1+ count) :at now))))))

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

(defun drover-failing--means (routine)
  "Return how the agent given ROUTINE changes it, a sentence or more."
  (if (equal (plist-get routine :source) "automation")
      "Your automation tools change, run, pause and delete it."
    (let ((job (format "(drover-schedule-job %S)" (plist-get routine :id))))
      (concat (format "Evaluated in this host's Emacs, `(drover-schedule-retry-job %s t)` sends it again now, and " job)
              (format "`(drover-schedule-cancel %s)` cancels it when it still waits or recurs.  " job)
              "Your tool drover-schedule schedules another."))))

(defun drover-failing--prompt (routine due new)
  "Return what the agent given ROUTINE is told, Markdown.
DUE is as `drover-failing--due' returns it.  NEW is non-nil for a
session started for it."
  (require 'drover-summary)
  (let* ((streak (plist-get due :streak))
         (newest (car streak))
         (automation (equal (plist-get routine :source) "automation"))
         (next (plist-get due :next))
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
       (if (plist-get due :stuck)
           (format "Its prompt has not gone since %s.  Drover tries again and again, until it goes or is cancelled."
                   (drover-failing--time (plist-get newest :time)))
         (format "It failed %s, last on %s.  %s"
                 (if (cdr streak) (format "%d times in a row" (length streak)) "once")
                 (drover-failing--time (drover-failing--run-time newest))
                 (cond ((eq next 'never) "It will not run again by itself.")
                       ((numberp next) (format "It runs again on %s." (drover-failing--time next)))
                       (t "It runs again at its next event."))))
       (concat "Its last failures, as recorded:\n"
               (drover-failing--fenced
                (mapconcat (lambda (run)
                             (format "%s: %s" (drover-failing--time (or (plist-get run :time) (drover-failing--run-time run)))
                                     (drover-summary-redact (or (plist-get run :output) "no reason recorded"))))
                           (seq-take streak drover-failing--shown) "\n")))
       (and (stringp text) (not (string-blank-p text))
            (concat "What it runs:\n" (drover-failing--fenced (drover-summary-redact text))))
       (and (not automation)
            (format "It was to go to the session “%s” (%s)."
                    (or (plist-get routine :title) "untitled") (plist-get routine :link)))
       (cond ((not new) "It was created here.")
             (automation "The session that created it is archived or gone, so this one was started for it.")
             (t "This session was started for it, as no other could take it."))
       (concat "Find out why it fails.  Then fix it, have it run at another time, or, when nobody needs it any more, "
               "pause, cancel or delete it.  " (drover-failing--means routine)
               "  Do now what its failed runs should have done, when that still matters.")
       (and (>= (plist-get due :count) drover-failing-attempts)
            (format "It was given to an agent %d times before, and still fails: it will not be given again.  %s"
                    (1- (plist-get due :count))
                    "Unless you are sure of your fix, pause or cancel it and tell the user why."))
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

(defun drover-failing--creator (routine)
  "Return where a prompt to the session that created ROUTINE goes, or nil.
As the queue takes it; nil when that session is archived or gone.  Of
an automation of OpenCode, the service's record tells whether it is, as
drover lists its newest sessions alone.  A prompt of the queue failed as
it did not reach its session: another would not either, so that session
is not told, though it often scheduled the prompt itself."
  (if-let* ((owner (plist-get routine :owner)))
      (unless (or (plist-get owner :archived)
                  (drover--archive-lookup (cons 'opencode (plist-get owner :id))))
        (let ((record (drover-failing--record 'opencode (plist-get owner :id))))
          (cond
           ((and record (drover-supports-p record :submit)) (drover-schedule-session-target record))
           ((and (memq 'opencode (drover-backends)) (plist-get owner :directory))
            (list :link (drover-links-link (list :engine 'opencode :id (plist-get owner :id) :host nil))
                  :backend 'opencode
                  :directory (file-name-as-directory (plist-get owner :directory))
                  :title (or (plist-get owner :title) ""))))))
    (when-let* (((not (equal (plist-get routine :source) "automation")))
                (conversation (drover-routines--conversation (plist-get routine :by-link)))
                (record (drover-failing--record (car conversation) (cdr conversation)))
                ((not (equal (drover-session-engine-key record)
                             (drover-routines--conversation (plist-get routine :link)))))
                ((drover-supports-p record :submit)))
      (drover-schedule-session-target record))))

(defun drover-failing--target (routine)
  "Return where the prompt telling of ROUTINE goes, or nil for a new session.
The session that created it (see `drover-failing--creator'), unless the
directory it works in was deleted, as a worktree is: it opens no more."
  (when-let* ((target (drover-failing--creator routine))
              ((file-directory-p (plist-get target :directory))))
    target))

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

(defun drover-failing--refuse (routine due why)
  "Note that no session took ROUTINE, failing as DUE tells, WHY telling, a line.
The user is warned the first time.  It is forgotten as given, and given
again after `drover-failing-soon' seconds."
  (let ((id (plist-get routine :id)))
    (drover-failing--note id nil)
    (unless (gethash id drover-failing--refused)
      (drover-warn "No session took the failing job “%s”: %s" (plist-get routine :name) (drover-bound-line why)))
    (puthash id (plist-get due :at) drover-failing--refused)))

(defun drover-failing--start (routine due)
  "Start a session for ROUTINE, failing as DUE tells, in no window."
  (let ((backend (drover-failing--backend routine))
        (refuse (lambda (why)
                  (drover-with-reporting "failing routine"
                    (drover-failing--refuse routine due (format "%s" why))))))
    (if (null backend)
        (funcall refuse "no harness starts sessions here")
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
                             (drover-failing--send routine due (drover-schedule-session-target session) t)
                           (error (funcall refuse (drover-error-message err))))))
                     refuse)))))))

(defun drover-failing--send (routine due target new)
  "Queue for TARGET the prompt telling of ROUTINE, failing as DUE tells.
NEW is non-nil for a session started for it.  The prompt names ROUTINE
\(:failing), for `drover-failing--follow'."
  (drover-schedule-deliver target (drover-failing--prompt routine due new)
                           :hidden t :origin "failing" :failing (plist-get routine :id) :anew new))

(defun drover-failing--give (routine due)
  "Give ROUTINE, failing as DUE tells, to an agent.
It is noted as given before, so that nothing gives it twice."
  (drover-failing--note (plist-get routine :id)
                        (list :upto (drover-failing--run-time (car (plist-get due :streak)))
                              :at (plist-get due :at) :count (plist-get due :count)))
  (condition-case err
      (if-let* ((target (drover-failing--target routine)))
          (drover-failing--send routine due target nil)
        (drover-failing--start routine due))
    (error (drover-failing--refuse routine due (drover-error-message err)))))

(defun drover-failing--follow (routines now)
  "Follow the prompts telling agents of ROUTINES, as they stand at NOW.
One gone leaves the queue.  One that failed, or is as stuck as those it
tells of, goes to a session started for it; had it one already, the
user is warned, as no agent can be told."
  (dolist (job (copy-sequence (drover-schedule--jobs)))
    (when (equal (plist-get job :origin) "failing")
      (let ((id (plist-get job :id))
            (stuck (and (memq (plist-get job :status) '(opening waiting))
                        (> (or (cdr (drover-schedule-stuck job)) 0) drover-failing-soon))))
        (when (eq (plist-get job :status) 'sent)
          (remhash (plist-get job :failing) drover-failing--refused))
        (when stuck
          (drover-schedule-cancel job))
        (when (and (or stuck (memq (plist-get job :status) '(sent failed interrupted cancelled)))
                   (not (drover-schedule-forget id)))
          (error "The prompt %s stays in the queue" id))
        (when (or stuck (memq (plist-get job :status) '(failed interrupted)))
          (when-let* ((routine (seq-find (lambda (routine) (equal (plist-get routine :id) (plist-get job :failing)))
                                         routines))
                      (due (drover-failing--due routine nil now)))
            (if (plist-get job :anew)
                (drover-warn "No agent could be told of the failing job “%s”: %s" (plist-get routine :name)
                             (or (plist-get job :error) "its session took no prompt"))
              (plist-put due :count (or (plist-get (gethash (plist-get routine :id) (drover-failing--table)) :count) 1))
              (drover-failing--start routine due))))))))

;;;; Looking

(defvar drover-failing--timer nil
  "Timer looking at the routines, or nil.")

(defun drover-failing-check (&optional now)
  "Give this host's routines that fail to agents, as they stand at NOW.
Return the identifiers of those given."
  (require 'drover-schedule)
  (let* ((now (or now (float-time)))
         (routines (drover-routines-recent (- now drover-failing--period) (1+ now)))
         (given nil))
    (drover-failing--follow routines now)
    (dolist (routine routines)
      (when-let* ((id (plist-get routine :id))
                  ((> (- now (gethash id drover-failing--refused 0)) drover-failing-soon))
                  (due (drover-failing--due routine (gethash id (drover-failing--table)) now)))
        (drover-failing--give routine due)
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
