;;; drover-schedule.el --- Prompts sent to the sessions of coding agents later  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: tools, calendar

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

;; A prompt scheduled goes to an existing conversation later: at a time,
;; once the session's running turn ends, or after an event the user's
;; configuration names, such as a restart (`drover-schedule-define-trigger').
;; `drover-schedule-prompt', the prompt action `schedule' of drover's
;; prompt (S-RET in `drover-dispatch'), asks for the session, then when;
;; the time is read locally (`drover-schedule-parse-time'), shown as it
;; is typed, and refused when unreadable or past.  OpenCode session
;; buffers schedule their input the same way (see `drover-opencode').
;;
;; The queue is kept in `drover-state-directory', and survives the
;; session's buffer and Emacs: `drover-schedule-restore' arms its timers
;; again, catching up the prompts that fell due meanwhile, once Emacs
;; runs.  At delivery, the session's front end resumes the conversation
;; if no buffer shows it, in the window `drover-schedule-display-function'
;; gives, applies the agent, model and effort the prompt was scheduled
;; with, as a send does, and submits the prompt once the session can
;; take it without touching a draft (its backend's :blocker and :submit,
;; see `drover-register-backend').  A conversation drover archived is
;; restored first, as a send restores it; one its front end archived,
;; the front end restores as it takes the prompt.  "Sent" means
;; submitted to the front end, not answered.
;;
;; A prompt its session cannot take yet waits as long as that lasts, the
;; list telling why: a question or a permission request open, a draft,
;; a host away.  One that did not go is tried again, later each time;
;; one that may have gone, as when the machine slept or Emacs ended
;; meanwhile, is looked for in what its engine recorded of the
;; conversation (:received of `drover-register-engine'), and goes again
;; only once known not to be there.  `drover-schedule--settle' alone
;; decides so.  "Failed" means never sent, for a cause that does not
;; pass by itself; "interrupted", that nobody can tell.
;;
;; `drover-schedule-list' (# in `drover-dispatch') lists the prompts: k
;; cancels one, r retries it or sends it now, RET shows it whole, +
;; schedules one for a session chosen there.  It lists beside them the
;; automations agent services run by themselves, such as OpenCode's,
;; which drover delivers none of (see `drover-automations'): RET shows
;; one whole, p pauses or resumes it, r runs it now, k deletes it and e
;; edits it, by replacing it.
;;
;; A session of another host gets its prompts from that host's queue,
;; which delivers them through its own front ends: scheduling one here
;; reads when as for a session of this host, the events offered being
;; that host's, and sends it there (`drover-remote-schedule').  The list
;; shows every connected host's queue too, as it told it last, which k
;; and r act on there; this host's prompts and theirs are shown and acted
;; on alike, as `drover-schedule-view' describes them.  An event may be
;; shared between hosts, such as a reply in a Slack thread, which any
;; host may see: this host asks for it on behalf of the prompts of other
;; hosts waiting for it, and tells them once it happened (:shared of
;; `drover-schedule-define-trigger').
;;
;; An event may concern something, its argument, such as the Slack
;; thread whose replies are the event, and may repeat: a prompt waiting
;; for such an event, a watch, is sent on each, out of every window, and
;; goes on waiting until cancelled or quiet past the event's lifetime.
;; A prompt the user sends that names such an argument the session
;; neither waits for nor mentioned before is offered to wait for it,
;; asked once per conversation (`drover-schedule-offer').
;;
;; A prompt may recur, "every day 7:00" or "every 30m"
;; (`drover-schedule-parse-recurrence'): it stays due at its next run,
;; and sends a copy at each, the runs missed while Emacs did not run
;; skipped but for one (`drover-schedule-recurrence-catch-up').  Callers
;; with no buffer, agents and scripts, schedule through
;; `drover-schedule-for-session'.  Where no terminal is graphical, as on
;; a daemon, deliveries open no frame (`drover-schedule-display-default').

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'time-date)
(require 'drover-core)
(require 'drover-model)
(require 'drover-links)
(require 'drover-prompt)
(require 'drover-pending)
(require 'drover-automations)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 40))
  (load "drover-core" nil t))

(defvar vertico-preselect)
(autoload 'drover-handoff-expand "drover-handoff")
(autoload 'drover-handoff-expand-sent "drover-handoff")
(autoload 'drover-handoff-scheduled-sources "drover-handoff")
(autoload 'drover-handoff-scheduled-there "drover-handoff")
(declare-function drover-prompt--handed "drover-prompt" (content target label))
(declare-function drover-remote-schedule-target "drover-remote-schedule" (session))
(declare-function drover-remote-schedule-events "drover-remote-schedule" (name))
(declare-function drover-remote-schedule-now "drover-remote-schedule"
                  (session when text argument &optional by options then))
(declare-function drover-remote-schedule-ask "drover-remote-schedule"
                  (session when text argument by options callback &optional once then))
(declare-function drover-remote-schedule-views "drover-remote-schedule" ())
(declare-function drover-remote-schedule-act "drover-remote-schedule" (view action &optional now))
(declare-function drover-remote-schedule-follow-all "drover-remote-schedule" (&optional again))
(declare-function drover-remote-schedule-received "drover-remote-schedule" (host query callback))

;;;; Options

(defcustom drover-schedule-wait-seconds 600
  "Seconds one step of delivering a scheduled prompt may take at most.
A step opens its session, hands the prompt to the front end, or looks
for it in its conversation.  One that did not end by then is given up,
and the prompt tried again, or looked for first when it may have gone.
The time the machine slept does not count.  This bounds no wait for the
session to take the prompt, such as for the user to answer a question."
  :type 'natnum
  :group 'drover)

(defcustom drover-schedule-retry-seconds 300
  "Seconds at most between two tries to deliver a scheduled prompt.
The second try comes 2 seconds after the first, and each after that
twice as late as the one before, up to this."
  :type 'natnum
  :group 'drover)

(defconst drover-schedule--look-seconds 30
  "Seconds at most between two looks at whether a session takes a prompt.
They come further apart the longer it does not.")

(defconst drover-schedule--settle-seconds 15
  "Seconds after which a prompt not found in its conversation did not go.
A front end or a service may still be recording it before.")

(defcustom drover-schedule-candidates '("in 24h" "in 55m" "in 8h" "in 7 days")
  "Times offered when scheduling a prompt, the first being the default.
The end of the running turn comes first while one runs, and the events
of `drover-schedule-define-trigger' last."
  :type '(repeat string)
  :group 'drover)

(defcustom drover-schedule-display-function #'drover-schedule-display-default
  "Function showing the session a scheduled prompt goes to, as it is delivered.
It is called with the session's live BUFFER, or nil when its front end
must resume it first, and the prompt's TITLE, and returns the window the
session is to show in: the resumed session opens there, with that
window selected.  It may return the symbol `hidden' instead: the
prompt is then delivered out of every window, as a prompt another host
scheduled is.  The default makes a frame when a terminal is graphical,
and delivers hidden otherwise, as on a daemon nobody opened a
graphical frame of."
  :type 'function
  :group 'drover)

(defcustom drover-schedule-recurrence-catch-up t
  "Whether a recurring prompt catches up the runs it missed, and how.
Runs are missed while Emacs does not run or the machine sleeps.  Nil
sends none of them; t sends one copy for all of them, once Emacs runs
again; a number of seconds sends that one copy only when the latest run
missed is at most that old.  Missed runs are never sent one by one."
  :type '(choice (const :tag "One copy for all of them" t)
                 (const :tag "None" nil)
                 (number :tag "One copy, when the latest is at most this old"))
  :group 'drover)

(defcustom drover-schedule-recurrence-keep 5
  "Copies of each recurring prompt the queue keeps once they went or failed.
Older ones are removed as the next is sent.  The ledger keeps every
delivery longer (see `drover-schedule-ledger-size')."
  :type 'natnum
  :group 'drover)

(defcustom drover-schedule-ledger-size (* 4 1024 1024)
  "Bytes past which the ledger of deliveries starts a new file.
The ledger tells what became of each prompt the queue delivered, and
when each prompt that recurs or watches ended (see
`drover-schedule-ledger').  Past this size, its file is renamed with
.1 appended, replacing the one before: the two hold weeks of
deliveries, a few hundred bytes each."
  :type 'natnum
  :group 'drover)

(defcustom drover-schedule-zoneinfo-directories
  '("/usr/share/zoneinfo" "/usr/lib/zoneinfo" "/usr/share/lib/zoneinfo")
  "Directories holding the system's time zone files, by IANA name.
A recurring prompt naming a zone such as Europe/Paris is refused unless
one of them, or the directory of the environment variable TZDIR, holds
it: an unknown zone would silently read as UTC."
  :type '(repeat directory)
  :group 'drover)

(defcustom drover-schedule-former-files nil
  "Queue files of earlier configurations, taken into drover's once.
Their prompts join the queue, those already in it by identifier left
alone; once the queue is saved, each file is renamed with \".migrated\"
appended, and no longer read.  A file that does not read is left where
it is, and told of."
  :type '(repeat file)
  :group 'drover)

(defconst drover-schedule--version 2
  "Version of the queue's file.
Version 1, of earlier configurations, named front ends where version 2
names backends, and printed models whole.")

(defconst drover-schedule--statuses '(pending opening waiting sending sent failed interrupted cancelled)
  "Statuses of a scheduled prompt.")

(defconst drover-schedule--list-buffer "*drover scheduled prompts*"
  "Name of the buffer listing the scheduled prompts.")

;;;; The queue

(cl-defstruct (drover-schedule--queue (:constructor drover-schedule--queue-make)
                                      (:copier nil))
  "The scheduled prompts, and how each is being delivered."
  (stamp (drover-layout 'drover-schedule--queue)
         :documentation "The layout it was made of, see `drover-layout'.")
  (jobs nil :documentation "The prompts, each a plist, newest first.")
  (loaded nil :documentation "Non-nil once the file was read.")
  (timers (make-hash-table :test #'equal)
          :documentation "Timers of the pending prompts, by identifier.")
  (active (make-hash-table :test #'equal)
          :documentation "The deliveries in progress, each a plist, by identifier."))

(drover-note-layout 'drover-schedule--queue)

(defvar drover-schedule--queue nil
  "The queue of scheduled prompts, a `drover-schedule--queue', or nil.")

(defvar drover-schedule--triggers nil
  "Events prompts may wait for, an alist (NAME . PLIST) in registration order.")

(defvar drover-schedule--events nil
  "The events of another host, while reading when a prompt goes there, or nil.
As (HOST . EVENTS), EVENTS as `drover-schedule--triggers' holds them:
those HOST told, and this host's taking an argument, which HOST does
not tell, read here (see `drover-schedule--events-of').  Nil while
reading for a session of this host, whose events are its own.")

(defun drover-schedule--event-list ()
  "Return the events a time being read may name, as `drover-schedule--triggers'."
  (if drover-schedule--events (cdr drover-schedule--events) drover-schedule--triggers))

(defvar drover-schedule-changed-hook nil
  "Hook run, with no argument, whenever the scheduled prompts changed.
A prompt scheduled, its status changed, or the queue read again: as the
list redraws.  Its functions run out of a command, reported briefly.")

(defun drover-schedule--stray-timers ()
  "Cancel the timers of scheduled prompts no queue knows any more."
  (dolist (timer timer-list)
    (when (memq (timer--function timer) '(drover-schedule--run drover-schedule--poll drover-schedule--expire))
      (cancel-timer timer))))

(defun drover-schedule--state ()
  "Return the queue, made anew when another version of drover made it.
The file is read again then, and its timers armed anew."
  (if (drover-layout-current-p drover-schedule--queue 'drover-schedule--queue)
      drover-schedule--queue
    (let ((stale drover-schedule--queue))
      (when stale
        (drover-stale-layout "the queue of scheduled prompts")
        (drover-schedule--stray-timers))
      (setq drover-schedule--queue (drover-schedule--queue-make))
      ;; It had been read: what it held is in the file.
      (when stale
        (drover-with-reporting "scheduled prompts"
          (drover-schedule--start)))
      drover-schedule--queue)))

(defun drover-schedule--jobs ()
  "Return the scheduled prompts."
  (drover-schedule--queue-jobs (drover-schedule--state)))

(defun drover-schedule--timers ()
  "Return the timers of the pending prompts, by identifier."
  (drover-schedule--queue-timers (drover-schedule--state)))

(defun drover-schedule--active ()
  "Return the deliveries in progress, by identifier."
  (drover-schedule--queue-active (drover-schedule--state)))

(defun drover-schedule-file ()
  "Return the file keeping the scheduled prompts."
  (expand-file-name "scheduled-prompts.eld" drover-state-directory))

(defun drover-schedule--job (id)
  "Return the scheduled prompt ID, or nil."
  (seq-find (lambda (job) (equal id (plist-get job :id))) (drover-schedule--jobs)))

(defun drover-schedule-conversation (job)
  "Return the conversation JOB goes to, as `drover-links-parse' returns it."
  (drover-links-parse (string-remove-prefix (concat drover-links-type ":") (plist-get job :link))))

(defun drover-schedule--key (job)
  "Return the engine key, (ENGINE . ID), of the conversation of JOB.
For a conversation of another host, (HOST ENGINE . ID), as the sessions
of other hosts key theirs."
  (map-let (:engine :id :host) (drover-schedule-conversation job)
    (if (and host (not (drover-host-local-p host)))
        (cons host (cons engine id))
      (cons engine id))))

(defun drover-schedule--host (job)
  "Return the host of the conversation of JOB, when another's, or nil."
  (when-let* ((host (plist-get (drover-schedule-conversation job) :host)))
    (unless (drover-host-local-p host) host)))

(defun drover-schedule--uuid ()
  "Return a random version 4 UUID, identifying a scheduled prompt."
  (format "%04X%04X-%04X-4%03X-%04X-%04X%04X%04X"
          (random #x10000) (random #x10000) (random #x10000) (random #x1000)
          (logior #x8000 (random #x4000))
          (random #x10000) (random #x10000) (random #x10000)))

;;;; Records

(defun drover-schedule--options-valid-p (options)
  "Return non-nil when OPTIONS are explicit choices delivery can apply."
  (and (listp options)
       (or (null (plist-get options :agent)) (stringp (plist-get options :agent)))
       (or (null (plist-get options :model)) (drover-model-p (plist-get options :model)))
       (or (null (plist-get options :provider)) (stringp (plist-get options :provider)))
       (memq (plist-get options :selection) '(nil t))
       (symbolp (plist-get options :variant))))

(defun drover-schedule-job-valid-p (job)
  "Return non-nil when JOB is a scheduled prompt as the queue holds them."
  (and (plistp job)
       (stringp (plist-get job :id))
       (stringp (plist-get job :link))
       (string-prefix-p (concat drover-links-type ":") (plist-get job :link))
       (drover-schedule-conversation job)
       (plist-get job :backend) (symbolp (plist-get job :backend))
       (stringp (plist-get job :directory))
       (stringp (plist-get job :title))
       (stringp (plist-get job :prompt)) (not (string-blank-p (plist-get job :prompt)))
       (drover-schedule--options-valid-p (plist-get job :options))
       (cond ((plist-get job :due) (and (numberp (plist-get job :due)) (> (plist-get job :due) 0)))
             ((plist-get job :turn) (eq (plist-get job :turn) t))
             (t (and (stringp (plist-get job :after))
                     (plist-get job :trigger) (symbolp (plist-get job :trigger)))))
       (or (null (plist-get job :argument)) (stringp (plist-get job :argument)))
       (memq (plist-get job :repeat) '(nil t))
       ;; A watch waits for its event, and is never due itself.
       (or (null (plist-get job :repeat))
           (and (null (plist-get job :due)) (stringp (plist-get job :after))))
       (or (null (plist-get job :expires)) (numberp (plist-get job :expires)))
       (or (null (plist-get job :fired)) (natnump (plist-get job :fired)))
       ;; A recurring prompt is due at its next run, and waits for no event.
       (or (null (plist-get job :every))
           (and (drover-schedule-recurrence-valid-p (plist-get job :every))
                (plist-get job :due) (null (plist-get job :repeat))))
       (or (null (plist-get job :skipped)) (natnump (plist-get job :skipped)))
       (or (null (plist-get job :recurrence)) (stringp (plist-get job :recurrence)))
       (or (null (plist-get job :by-link)) (stringp (plist-get job :by-link)))
       (memq (plist-get job :handoff-lines) '(nil t))
       ;; A follower waits for the end of the turn the prompt it follows starts.
       (or (null (plist-get job :follows))
           (and (stringp (plist-get job :follows)) (eq (plist-get job :turn) t)))
       (or (null (plist-get job :went)) (numberp (plist-get job :went)))
       (or (null (plist-get job :started)) (numberp (plist-get job :started)))
       ;; What finds it in its conversation (see `drover-schedule--look-for').
       (or (null (plist-get job :run)) (stringp (plist-get job :run)))
       (or (null (plist-get job :run-at)) (numberp (plist-get job :run-at)))
       (or (null (plist-get job :uncertain)) (numberp (plist-get job :uncertain)))
       (memq (plist-get job :status) drover-schedule--statuses)))

(defun drover-schedule--model-in (model)
  "Return MODEL, as a file holds it, as a `drover-model', or nil.
Version 2 holds the plist of `drover--model-data'; version 1 a record
printed whole, read through the accessors of the definition loaded."
  (let ((data (cond ((drover--model-data-p model) model)
                    ((and (recordp model) (eq (type-of model) 'drover-model))
                     (ignore-errors (drover--model-data model))))))
    (and data (drover--model-data-p data) (drover--model-from-data data))))

(defun drover-schedule--job-in (job)
  "Return JOB, as a file holds it, as the queue holds it.
Its model becomes a `drover-model', dropped with its variant when it
does not read; a job of version 1 names its front end, which becomes
its backend."
  (if (not (plistp job))
      job
    (let ((copy nil))
      (while job
        (let ((key (pop job))
              (value (pop job)))
          (pcase key
            (:frontend (setq copy (plist-put copy :backend (if (eq value 'ide) 'claude-code-ide value))))
            (:options
             (setq copy (plist-put copy :options
                                   (if-let* (((listp value))
                                             (stored (plist-get value :model)))
                                       (let ((model (drover-schedule--model-in stored)))
                                         (plist-put (plist-put (copy-sequence value) :model model)
                                                    :variant (and model (plist-get value :variant))))
                                     value))))
            (_ (setq copy (plist-put copy key value))))))
      (dolist (key '(:error :sent-at))
        (unless (plist-member copy key)
          (setq copy (plist-put copy key nil))))
      copy)))

(defun drover-schedule--job-out (job)
  "Return JOB as the file holds it: its model as the data it is made of."
  (if-let* ((options (plist-get job :options))
            (model (plist-get options :model)))
      (plist-put (copy-sequence job) :options
                 (plist-put (copy-sequence options) :model (drover--model-data model)))
    job))

(defun drover-schedule--check-jobs (jobs file)
  "Return JOBS, read from FILE, or signal an error when one is not valid.
Each must be a valid prompt (see `drover-schedule-job-valid-p'), and
their identifiers unique."
  (unless (and (proper-list-p jobs)
               (seq-every-p #'drover-schedule-job-valid-p jobs)
               (= (length jobs)
                  (length (delete-dups (mapcar (lambda (job) (plist-get job :id)) jobs)))))
    (error "Invalid queue of scheduled prompts: %s" (abbreviate-file-name file)))
  jobs)

(defun drover-schedule--read (file)
  "Return the prompts FILE holds, of the current version, or nil without FILE.
Signal an error when it does not read."
  (drover-schedule--check-jobs
   (mapcar #'drover-schedule--job-in
           (condition-case err
               (drover-read-data file drover-schedule--version :jobs)
             (error (error "Unreadable queue of scheduled prompts %s: %s"
                           (abbreviate-file-name file) (drover-error-message err)))))
   file))

(defun drover-schedule--read-former (file)
  "Return the prompts FILE, a queue of an earlier configuration, holds.
Signal an error when it does not read."
  (let ((data (with-temp-buffer
                (insert-file-contents file)
                (read (current-buffer)))))
    (unless (and (plistp data) (eql (plist-get data :version) 1))
      (error "Unknown format of %s" (abbreviate-file-name file)))
    (drover-schedule--check-jobs (mapcar #'drover-schedule--job-in (plist-get data :jobs)) file)))

(defun drover-schedule--save ()
  "Write the queue to its file, atomically, or signal an error.
Never before the file was read: a file that did not read is kept."
  (let ((queue (drover-schedule--state)))
    (unless (drover-schedule--queue-loaded queue)
      (error "The queue of scheduled prompts was not read: not writing over it"))
    (drover-write-data (drover-schedule-file) "Scheduled prompts" drover-schedule--version :jobs
                       (mapcar #'drover-schedule--job-out (drover-schedule--queue-jobs queue)))))

(defun drover-schedule--take-former ()
  "Return the prompts of `drover-schedule-former-files', with the files read.
As (JOBS . FILES).  A file that does not read is told of and left out."
  (let ((jobs nil) (files nil))
    (dolist (file drover-schedule-former-files)
      (when (file-exists-p file)
        (condition-case err
            (progn (setq jobs (append jobs (drover-schedule--read-former file)))
                   (push file files))
          (error (drover-warn "Scheduled prompts of %s left where they are: %s"
                              (abbreviate-file-name file) (drover-error-message err))))))
    (cons jobs (nreverse files))))

(defun drover-schedule-load ()
  "Read the queue of scheduled prompts, once, and return it.
The prompts of `drover-schedule-former-files' join it, and the files are
renamed once the queue is saved.  A prompt Emacs stopped while
delivering is pending again; one it stopped while submitting may have
gone, and is looked for in its conversation before it goes again (see
`drover-schedule--look-for').  Signal an error when the file does not
read: it is then left as it is, and nothing is scheduled."
  (let ((queue (drover-schedule--state)))
    (unless (drover-schedule--queue-loaded queue)
      (let* ((file (drover-schedule-file))
             (jobs (drover-schedule--read file))
             (former (drover-schedule--take-former))
             (known (mapcar (lambda (job) (plist-get job :id)) jobs)))
        (dolist (job (car former))
          (unless (member (plist-get job :id) known)
            (setq jobs (append jobs (list job)))))
        (dolist (job jobs)
          (pcase (plist-get job :status)
            ((or 'opening 'waiting)
             (setf (plist-get job :status) 'pending (plist-get job :error) nil))
            ('sending
             (setf (plist-get job :status) 'pending)
             (plist-put job :uncertain (float-time))
             ;; An older drover kept neither when it went.
             (unless (plist-get job :due)
               (plist-put job :due (float-time)))
             (unless (plist-get job :run-at)
               (plist-put job :run-at (plist-get job :due))))))
        (setf (drover-schedule--queue-jobs queue) jobs
              (drover-schedule--queue-loaded queue) t)
        (drover-schedule--follow-sessions)
        ;; A prompt keeping the sessions it quotes tells them as it goes.
        (when (seq-some (lambda (job) (plist-get job :handoff)) jobs)
          (require 'drover-handoff))
        (when (or (file-exists-p file) (cdr former))
          (drover-schedule--save))
        (dolist (former-file (cdr former))
          (condition-case err
              (rename-file former-file (concat former-file ".migrated") t)
            (error (drover-warn "Could not rename %s, taken into drover's queue: %s"
                                (abbreviate-file-name former-file) (drover-error-message err)))))))
    queue))

;;;; Timers

(defun drover-schedule--follow-sessions ()
  "Have the prompts waiting for something of their sessions follow them."
  (add-hook 'drover-changed-hook #'drover-schedule--turn-check)
  (add-hook 'drover-changed-hook #'drover-schedule--wake))

(defun drover-schedule--arm (job &optional delay)
  "Arm the timer of JOB, firing when it is due, or after DELAY seconds."
  (let ((id (plist-get job :id))
        (timers (drover-schedule--timers)))
    (when-let* ((timer (gethash id timers)))
      (cancel-timer timer))
    (puthash id (run-at-time (or delay (max 0 (- (plist-get job :due) (float-time))))
                             nil #'drover-schedule--run id)
             timers)))

(defun drover-schedule--start ()
  "Read the queue, then arm the timers of its pending prompts anew.
Overdue prompts go out at once; a prompt waiting for a turn that ended
meanwhile too; a watch quiet past its lifetime ends.  Signal an error
when the queue does not read."
  (drover-schedule-load)
  (drover-schedule--follow-sessions)
  (let ((timers (drover-schedule--timers)))
    (maphash (lambda (_ timer) (cancel-timer timer)) timers)
    (clrhash timers)
    (dolist (job (drover-schedule--jobs))
      (when (eq (plist-get job :status) 'pending)
        (cond ((plist-get job :due) (drover-schedule--arm job))
              ((plist-get job :expires) (drover-schedule--arm-expiry job))))))
  ;; A turn may have ended while Emacs was away: its session, once listed idle, gets the prompt.
  (when (seq-some #'drover-schedule--turn-waiting-p (drover-schedule--jobs))
    (drover-start)
    (drover-schedule--turn-check)))

;;;###autoload
(defun drover-schedule-restore ()
  "Restore the scheduled prompts: read the queue and arm its timers.
Prompts that fell due while Emacs did not run go out now.  For a hook
run as Emacs starts, once the session buffers are restored: a queue
that does not read is reported, not signalled."
  (drover-with-reporting "scheduled prompts"
    (drover-schedule--start)))

(defun drover-schedule--status (job status &optional error)
  "Note STATUS and ERROR, a message or nil, of JOB, and save the queue.
The prompts following JOB follow it in the same write (see
`drover-schedule--lead').  A status a prompt ends in goes to the
ledger (see `drover-schedule-ledger')."
  (setf (plist-get job :status) status
        (plist-get job :error) (and error (drover-bound-line (substring-no-properties error))))
  (drover-schedule--lead job status)
  (drover-schedule--save)
  (when (memq status '(sent failed interrupted cancelled))
    (drover-schedule--log job status))
  (drover-schedule--refresh))

;;;; The ledger of deliveries

;; The queue keeps only the newest copies of a prompt that recurs
;; (`drover-schedule-recurrence-keep') and forgets a prompt delivered
;; once its caller is done with it (`drover-schedule-forget'), while a
;; review of what prompts did over a week reads each delivery.  So each
;; status a prompt ends in, sent, failed, interrupted or cancelled, is
;; appended to a ledger, a line of JSON each, with the runs a recurring
;; prompt skipped: `drover-schedule-ledger' reads a period of it.

(defun drover-schedule-ledger-file ()
  "Return the file of the ledger of deliveries."
  (expand-file-name "schedule-runs.jsonl" drover-state-directory))

(defun drover-schedule-job-kind (job)
  "Return what JOB is: `recurring', `watch', `copy' of one of those, or `once'."
  (cond ((plist-get job :every) 'recurring)
        ((plist-get job :repeat) 'watch)
        ((or (plist-get job :recurrence) (plist-get job :watch)) 'copy)
        (t 'once)))

(defun drover-schedule--ledger-when (job)
  "Return when JOB goes, as the ledger tells it."
  (cond ((plist-get job :every) (drover-schedule-describe-recurrence (plist-get job :every)))
        ((plist-get job :after) (drover-schedule--event-text job))
        ((plist-get job :turn) "when its turn ends")
        ((plist-get job :recurrence) "a run of a recurring prompt")
        ((plist-get job :watch) "an event of a watch")
        (t "once")))

(defun drover-schedule--log (job status &optional count)
  "Append to the ledger that JOB ended as STATUS, or skipped COUNT runs.
STATUS is a symbol, `skipped' with COUNT.  A failure is warned about,
once in a while, and the prompt goes on as if logged."
  (let ((file (drover-schedule-ledger-file))
        (line (concat
               (json-serialize
                (drover-schedule--ledger-entry job status count)
                :null-object :null :false-object :false)
               "\n")))
    (condition-case err
        (let ((coding-system-for-write 'utf-8-unix)
              (attributes (file-attributes file)))
          (make-directory (file-name-directory file) t)
          (when (and attributes (> (file-attribute-size attributes) drover-schedule-ledger-size))
            (rename-file file (concat file ".1") t))
          (write-region line nil file t 'silent))
      (error
       (when (drover--report-due-p (list "schedule ledger" (car-safe err)))
         (drover-warn "The deliveries of scheduled prompts go unlogged: %s cannot be written: %s"
                      (abbreviate-file-name file) (drover-error-message err)))))))

(defun drover-schedule--ledger-entry (job status count)
  "Return the entry of the ledger telling JOB ended as STATUS, a plist.
With COUNT, the runs it skipped (see `drover-schedule--log')."
  (let ((series (or (plist-get job :recurrence) (plist-get job :watch) (plist-get job :id))))
    (append
     (list :t (float-time) :id (plist-get job :id) :series series
           :kind (symbol-name (drover-schedule-job-kind job)) :status (symbol-name status)
           :link (plist-get job :link) :title (plist-get job :title)
           :when (drover-schedule--ledger-when job)
           :prompt (drover-bound-text (plist-get job :prompt) 6 300))
     (and count (list :count count))
     (cl-loop for (key name) on '(:created :created :sent-at :sent :due :due) by #'cddr
              for value = (plist-get job key)
              when (numberp value) append (list name value))
     (cl-loop for key in '(:by :by-link :origin :error)
              for value = (plist-get job key)
              when (stringp value) append (list key (drover-bound-line value 300))))))

(defun drover-schedule--ledger-read (file since until)
  "Return the entries of the ledger FILE from SINCE to UNTIL, oldest first.
A line that does not read, as one being written, is left out."
  (when (file-readable-p file)
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8-unix))
        (insert-file-contents file))
      (goto-char (point-min))
      (let ((entries nil))
        (while (not (eobp))
          (let* ((end (line-end-position))
                 (entry (ignore-errors
                          (json-parse-string (buffer-substring-no-properties (point) end)
                                             :object-type 'plist :null-object nil :false-object nil)))
                 (time (and (plistp entry) (plist-get entry :t))))
            (when (and (numberp time) (<= since time) (< time until))
              (push entry entries)))
          (forward-line 1))
        (nreverse entries)))))

(defun drover-schedule-ledger (since until)
  "Return what the ledger tells from SINCE to UNTIL, float times, oldest first.
Each entry is a plist: :t, when its prompt ended so; :id, the prompt's;
:series, the recurring prompt or watch a copy is of, else :id; :kind,
\"once\", \"recurring\", \"watch\" or \"copy\"; :status, \"sent\",
\"failed\", \"interrupted\", \"cancelled\" or \"skipped\", with :count
runs; :link, :title, :when, :prompt, cut, and, when known, :created,
:sent, :due, :by, :by-link, who scheduled it as a conversation's link,
:origin and :error."
  (let ((file (drover-schedule-ledger-file)))
    (append (drover-schedule--ledger-read (concat file ".1") since until)
            (drover-schedule--ledger-read file since until))))

(defun drover-schedule-deliveries (since until)
  "Return the prompts the queue sent their sessions from SINCE to UNTIL.
Each is a plist: :id, the prompt's; :link, its conversation's; :time,
when it was submitted; :prompt, its text, cut as the ledger keeps it;
:kind, as `drover-schedule-job-kind' names it; :origin and :by, when
known.  From the ledger, and from the queue, once read, the prompts it
still holds that the ledger does not tell, sent before it began."
  (let ((seen (make-hash-table :test #'equal))
        (deliveries nil))
    (dolist (entry (drover-schedule-ledger since until))
      (when (and (equal (plist-get entry :status) "sent") (numberp (plist-get entry :sent)))
        (puthash (plist-get entry :id) t seen)
        (push (list :id (plist-get entry :id) :link (plist-get entry :link) :time (plist-get entry :sent)
                    :prompt (plist-get entry :prompt) :kind (plist-get entry :kind)
                    :origin (plist-get entry :origin) :by (plist-get entry :by))
              deliveries)))
    (dolist (job (drover-schedule--jobs-if-read))
      (let ((time (plist-get job :sent-at)))
        (when (and (eq (plist-get job :status) 'sent) (numberp time) (<= since time) (< time until)
                   (not (gethash (plist-get job :id) seen)))
          (push (list :id (plist-get job :id) :link (plist-get job :link) :time time
                      :prompt (plist-get job :prompt) :kind (symbol-name (drover-schedule-job-kind job))
                      :origin (plist-get job :origin) :by (plist-get job :by))
                deliveries))))
    (sort deliveries :key (lambda (delivery) (plist-get delivery :time)) :in-place t)))

(defun drover-schedule--jobs-if-read ()
  "Return the prompts of the queue, or nil when it was not read, reading nothing."
  (and (drover-layout-current-p drover-schedule--queue 'drover-schedule--queue)
       (drover-schedule--queue-loaded drover-schedule--queue)
       (drover-schedule--queue-jobs drover-schedule--queue)))

;;;; Events prompts wait for

(defun drover-schedule-define-trigger (name label &rest properties)
  "Let prompts wait for event NAME, a symbol, which LABEL names.
LABEL reads after \"after the next\" or \"on each\", such as \"Emacs
restart\" or \"Slack reply\"; the time \"after LABEL\" is offered when
scheduling, \"on each LABEL\" for an event that repeats.  PROPERTIES is
a plist of:

 :request    Function asking for the event to happen, as a prompt is
             scheduled to wait for it, and returning a KEY, a string
             telling what was asked for: `drover-schedule-fire' with KEY
             releases the prompts.  It takes the prompt's ARGUMENT when
             the event takes one (:read), no argument otherwise.
             Without it, KEY is the ARGUMENT, or NAME's name.
 :release    Function of KEY called once no prompt waits for it any
             more, cancelled, sent at once or ended, to withdraw what
             :request asked.
 :read       Function of no argument reading, in a command, what the
             event concerns, its ARGUMENT, a string such as the link to
             a thread whose replies are the event.  With it, each prompt
             waiting for NAME has an argument, and peers schedule none
             (see `drover-schedule-triggers').
 :describe   Function of an ARGUMENT returning how lists name it, on a
             line; by default the ARGUMENT itself.
 :recognize  Function of a TEXT returning the ARGUMENTS it names, each
             spelled one way however TEXT spells it: a prompt the user
             sends naming one is offered to wait for it (see
             `drover-schedule-offer').
 :followed   Function of a SESSION and an ARGUMENT returning non-nil when
             SESSION is told of that event otherwise: no offer is made.
 :prompt     The prompt an offer accepted schedules, a string or a
             function of the ARGUMENT returning one; an empty prompt
             read when scheduling stands for it.
 :repeat     Non-nil for an event that recurs, such as a reply: a prompt
             waiting for it, a watch, is sent on each, a copy delivered
             through `drover-schedule-deliver' out of every window, and
             goes on waiting until cancelled.
 :lifetime   Seconds a watch goes on waiting after it was scheduled or
             last sent; past them, it ends.  Nil, until cancelled.
 :shared     Non-nil for an event outside any host, which every host
             may see, such as a reply in a Slack thread, rather than one
             of this host's own, such as its restart.  The prompts of
             other hosts waiting for it, which another host defining it
             shared too keeps, are then waited for here as well: their
             event is asked for here (:request), and once it happens,
             their hosts are told, and release them (see
             `drover-schedule-relay-functions').  An event two hosts both
             see releases such a prompt twice.

Defining NAME again replaces its label and properties and keeps its
place."
  (let ((properties (append (list :label label) properties)))
    (if-let* ((entry (assq name drover-schedule--triggers)))
        (setcdr entry properties)
      (setq drover-schedule--triggers (append drover-schedule--triggers
                                              (list (cons name properties))))))
  name)

(defun drover-schedule-undefine-trigger (name)
  "Forget event NAME; the prompts waiting for it go on waiting."
  (setq drover-schedule--triggers (assq-delete-all name drover-schedule--triggers)))

(defun drover-schedule--trigger-get (trigger property)
  "Return PROPERTY of event TRIGGER, nil when it is not defined."
  (plist-get (alist-get trigger drover-schedule--triggers) property))

(defun drover-schedule--event-get (event property)
  "Return PROPERTY of EVENT, among those a time being read may name, or nil.
This host's events, or another host's while reading when a prompt goes
there (see `drover-schedule--events'); only what reads a time asks
them, timers running meanwhile asking this host's."
  (plist-get (alist-get event (drover-schedule--event-list)) property))

(defun drover-schedule--event-label (event)
  "Return the label of EVENT, as `drover-schedule--event-get' finds it."
  (or (drover-schedule--event-get event :label) (symbol-name event)))

(defun drover-schedule-shared-p (trigger)
  "Return non-nil when the event TRIGGER, defined here, is shared between hosts.
See :shared of `drover-schedule-define-trigger'."
  (and (symbolp trigger)
       (plist-get (alist-get trigger drover-schedule--triggers) :shared)
       t))

(defun drover-schedule-triggers (&optional all)
  "Return the events prompts may wait for, as (NAME . LABEL), in order.
Those taking an argument (:read of `drover-schedule-define-trigger'),
which only the user here can tell, are left out unless ALL is non-nil."
  (seq-keep (lambda (entry)
              (when (or all (not (plist-get (cdr entry) :read)))
                (cons (car entry) (plist-get (cdr entry) :label))))
            drover-schedule--triggers))

(defun drover-schedule--trigger-label (trigger)
  "Return the label of event TRIGGER, its name when undefined."
  (or (drover-schedule--trigger-get trigger :label)
      (symbol-name trigger)))

(defun drover-schedule--describe-argument (trigger argument)
  "Return how lists name ARGUMENT of event TRIGGER, on a line, or nil without one."
  (when argument
    (drover-bound-line
     (or (when-let* ((describe (drover-schedule--trigger-get trigger :describe))
                     ((functionp describe)))
           (let ((text (drover-with-reporting "event description" (funcall describe argument))))
             (and (stringp text) (not (string-blank-p text)) text)))
         argument))))

(defun drover-schedule--event-text (job)
  "Return when JOB, waiting for an event, goes, as lists and messages tell it."
  (let ((trigger (plist-get job :trigger)))
    (drover-schedule--event-line
     (list :each (plist-get job :repeat) :after (drover-schedule--trigger-label trigger)
           :argument (drover-schedule--describe-argument trigger (plist-get job :argument))))))

(defun drover-schedule--waiting-p (job &optional key)
  "Return non-nil when JOB waits for an event, the one of KEY when given."
  (and (eq (plist-get job :status) 'pending)
       (null (plist-get job :due))
       (plist-get job :after)
       (or (null key) (equal key (plist-get job :after)))))

(defvar drover-schedule--held (make-hash-table :test #'equal)
  "The events asked for here on behalf of the prompts of other hosts, by key.
Each (TRIGGER ARGUMENT COUNT): COUNT prompts of other hosts wait for
the shared event TRIGGER on ARGUMENT (see
`drover-schedule-hold-for-peers').")

(defun drover-schedule--held-count (key)
  "Return how many prompts of other hosts wait for the event of KEY here."
  (or (nth 2 (gethash key drover-schedule--held)) 0))

(defun drover-schedule-waiting-count (key)
  "Return how many prompts wait for the event of KEY.
Those of other hosts waiting for it here count (see :shared of
`drover-schedule-define-trigger').  It reads nothing: before the queue
was read, only theirs."
  (+ (drover-schedule--held-count key)
     (if (and (drover-schedule--queue-p drover-schedule--queue)
              (drover-layout-current-p drover-schedule--queue 'drover-schedule--queue))
         (seq-count (lambda (job) (drover-schedule--waiting-p job key))
                    (drover-schedule--queue-jobs drover-schedule--queue))
       0)))

(defun drover-schedule--request (trigger &optional argument)
  "Ask for event TRIGGER to happen, and return the key it was asked by.
ARGUMENT is what it concerns, for an event that takes one."
  (let* ((request (drover-schedule--trigger-get trigger :request))
         (takes (drover-schedule--trigger-get trigger :read))
         (key (cond ((not (functionp request)) (or argument (symbol-name trigger)))
                    (takes (funcall request argument))
                    (t (funcall request)))))
    (unless (stringp key)
      (error "The request of %s returned no key" (drover-schedule--trigger-label trigger)))
    key))

(defun drover-schedule--release-key (key trigger)
  "Withdraw the request of KEY, for event TRIGGER, once nothing waits for it.
Neither a pending prompt here, nor one of another host waiting for it
here."
  (unless (or (null key)
              (gethash key drover-schedule--held)
              (seq-some (lambda (other) (drover-schedule--waiting-p other key)) (drover-schedule--jobs)))
    (when-let* ((release (drover-schedule--trigger-get trigger :release))
                ((functionp release)))
      (funcall release key))))

(defun drover-schedule--release (job)
  "Withdraw the request JOB made, once no pending prompt waits for it."
  (drover-schedule--release-key (plist-get job :after) (plist-get job :trigger)))

(defun drover-schedule-hold-for-peers (wanted)
  "Wait here for the shared events WANTED tells, on behalf of other hosts.
WANTED holds a (TRIGGER . ARGUMENT) for each prompt of another host
waiting for a shared event, as that host told it (see :shared of
`drover-schedule-define-trigger'); those of events not shared here are
left out.  Each event is asked for here once, as a prompt here waiting
for it asks it, unless one does already; each asked before that no
prompt waits for any more, here or there, is withdrawn.  Once one
happens, the hosts of those prompts are told (see
`drover-schedule-relay-functions').  Nothing asks: a request that
fails is reported."
  (let ((counts (make-hash-table :test #'equal)))
    ;; Which prompts here wait for an event is in the queue's file.
    (when (or wanted (> (hash-table-count drover-schedule--held) 0))
      (drover-schedule-load))
    (pcase-dolist (`(,trigger . ,argument) wanted)
      (when (drover-schedule-shared-p trigger)
        (let ((event (cons trigger (and (drover-schedule--trigger-get trigger :read) argument))))
          (puthash event (1+ (gethash event counts 0)) counts))))
    (maphash (lambda (key entry)
               (unless (gethash (cons (nth 0 entry) (nth 1 entry)) counts)
                 (remhash key drover-schedule--held)
                 (drover-with-reporting "events of other hosts"
                   (drover-schedule--release-key key (nth 0 entry)))))
             (copy-hash-table drover-schedule--held))
    (maphash (lambda (wanted count)
               (pcase-let ((`(,trigger . ,argument) wanted))
                 (drover-with-reporting "events of other hosts"
                   (let ((key (or (seq-find (lambda (key)
                                              (equal (seq-take (gethash key drover-schedule--held) 2)
                                                     (list trigger argument)))
                                            (hash-table-keys drover-schedule--held))
                                  (seq-some (lambda (job)
                                              (and (drover-schedule--waiting-p job)
                                                   (eq (plist-get job :trigger) trigger)
                                                   (equal (plist-get job :argument) argument)
                                                   (plist-get job :after)))
                                            (drover-schedule--jobs))
                                  (let ((inhibit-interaction t))
                                    (drover-schedule--request trigger argument)))))
                     (puthash key (list trigger argument count) drover-schedule--held)))))
             counts)))

(defvar drover-schedule-relay-functions nil
  "Functions called as an event shared between hosts happened here.
With (TRIGGER ARGUMENT CANCELLED TEXT), as `drover-schedule-fire'
releases the prompts waiting for it, ARGUMENT nil for every argument:
the remote layer tells the hosts whose prompts wait for it (see :shared
of `drover-schedule-define-trigger').  Not for an event another host
told of, which goes no further.")

(defvar drover-schedule--relayed nil
  "Non-nil while releasing the prompts of an event another host told of.")

(defun drover-schedule--relay (trigger argument cancelled text)
  "Tell other hosts that the event TRIGGER on ARGUMENT happened, when shared.
CANCELLED and TEXT are as `drover-schedule-fire' takes them.  An event
another host told of is not told again."
  (when (and (not drover-schedule--relayed) (drover-schedule-shared-p trigger))
    (drover-run-hook-reporting 'drover-schedule-relay-functions trigger argument cancelled text)))

(defun drover-schedule--forget-timer (job)
  "Cancel the timer of JOB, a due prompt's or a watch's lifetime, if any."
  (let ((timers (drover-schedule--timers)))
    (when-let* ((timer (gethash (plist-get job :id) timers)))
      (cancel-timer timer))
    (remhash (plist-get job :id) timers)))

(defun drover-schedule--going (job)
  "Return the prompt of JOB as it goes to its session.
Its lines /handoff replaced with their instruction, when JOB asks so
\(:handoff-lines): a prompt a peer holding no instruction scheduled, as
a phone, which keeps its lines as written until it goes, and takes the
instruction this host has then (see `drover-handoff-expand').  A prompt
this host's user schedules has them replaced as it is scheduled."
  (let ((prompt (plist-get job :prompt)))
    (if (plist-get job :handoff-lines)
        (car (drover-handoff-expand prompt))
      prompt)))

(defun drover-schedule--with-text (prompt text)
  "Return PROMPT followed by TEXT, telling what happened, when TEXT is a string."
  (if (and (stringp text) (not (string-blank-p text)))
      (concat prompt "\n\n" (string-trim text))
    prompt))

(defun drover-schedule-fire (key &optional cancelled text)
  "Release the prompts waiting for the event of KEY, which happened.
They are sent now, followed by TEXT, a string telling what happened,
when non-nil.  A watch, a prompt waiting for an event that repeats, is
sent a copy instead, and goes on waiting (see :repeat of
`drover-schedule-define-trigger'); while that copy has not gone yet, as
another prompt goes to its conversation, the next event's TEXT joins
it rather than send another.  With CANCELLED, the event will not
happen, and they are cancelled instead, CANCELLED telling why when a
string, such as \"dismissed\".  An event shared between hosts is told
to the hosts whose prompts wait for it, which release theirs (see
:shared of `drover-schedule-define-trigger').  Return how many prompts
were released, those of other hosts waiting for it here counted."
  (drover-schedule-load)
  (let* ((waiting (seq-filter (lambda (job) (drover-schedule--waiting-p job key)) (drover-schedule--jobs)))
         (watches (seq-filter (lambda (job) (plist-get job :repeat)) waiting))
         (once (seq-remove (lambda (job) (plist-get job :repeat)) waiting))
         (held (gethash key drover-schedule--held))
         (shared (if held
                     (cons (nth 0 held) (nth 1 held))
                   (when-let* ((job (seq-find (lambda (job) (drover-schedule-shared-p (plist-get job :trigger)))
                                              waiting)))
                     (cons (plist-get job :trigger) (plist-get job :argument)))))
         (now (float-time)))
    (when waiting
      (dolist (job waiting)
        (if cancelled
            (progn
              (setf (plist-get job :status) 'cancelled
                    (plist-get job :error) (format "The %s it waited for was %s"
                                                   (drover-schedule--trigger-label (plist-get job :trigger))
                                                   (if (stringp cancelled) cancelled "called off")))
              (drover-schedule--log job 'cancelled))
          (if (plist-get job :repeat)
              (setf (plist-get job :fired) (1+ (or (plist-get job :fired) 0))
                    (plist-get job :sent-at) now
                    (plist-get job :expires) (drover-schedule--expiry job now))
            ;; Its lines /handoff are replaced now: what the event tells is no prompt's to replace.
            (let ((going (drover-schedule--going job)))
              (when (plist-get job :handoff-lines)
                (setf (plist-get job :handoff-lines) nil))
              (setf (plist-get job :prompt) (drover-schedule--with-text going text)
                    (plist-get job :due) now)))))
      (drover-schedule--save)
      (if cancelled
          (mapc #'drover-schedule--forget-timer watches)
        (mapc #'drover-schedule--arm once)
        (dolist (job watches)
          (drover-schedule--arm-expiry job)
          (drover-schedule--notify job text)))
      (drover-schedule--refresh))
    (when shared
      (drover-schedule--relay (car shared) (cdr shared) cancelled text))
    (+ (length waiting) (if held (nth 2 held) 0))))

;;;; Watches

(defun drover-schedule--expiry (job &optional since)
  "Return when watch JOB ends, quiet since SINCE, by default its creation, or nil.
Nil when its event has no lifetime (:lifetime of
`drover-schedule-define-trigger')."
  (when-let* ((lifetime (drover-schedule--trigger-get (plist-get job :trigger) :lifetime))
              ((numberp lifetime)))
    (+ (or since (plist-get job :created) (float-time)) lifetime)))

(defun drover-schedule--arm-expiry (job)
  "Arm the timer ending watch JOB once quiet past its lifetime, if it has one."
  (when-let* ((expires (plist-get job :expires)))
    (let ((id (plist-get job :id))
          (timers (drover-schedule--timers)))
      (when-let* ((timer (gethash id timers)))
        (cancel-timer timer))
      (puthash id (run-at-time (max 0 (- expires (float-time))) nil #'drover-schedule--expire id)
               timers))))

(defun drover-schedule--span (seconds)
  "Return SECONDS as days, hours or minutes, such as \"7 days\"."
  (let ((seconds (round seconds)))
    (pcase-let ((`(,unit ,size) (cond ((and (>= seconds 86400) (zerop (% seconds 86400))) '("day" 86400))
                                      ((and (>= seconds 3600) (zerop (% seconds 3600))) '("hour" 3600))
                                      (t '("minute" 60)))))
      (let ((count (max 1 (round seconds size))))
        (format "%d %s%s" count unit (if (= count 1) "" "s"))))))

(defun drover-schedule--expire (id)
  "End the watch ID once quiet past its lifetime.
From its timer: a watch sent since, or whose end moved, is armed again."
  (drover-with-reporting "scheduled prompt"
    (remhash id (drover-schedule--timers))
    (when-let* ((job (drover-schedule--job id))
                ((drover-schedule--waiting-p job))
                (expires (plist-get job :expires)))
      (if (< (float-time) expires)
          (drover-schedule--arm-expiry job)
        (drover-schedule--status
         job 'cancelled
         (format "Ended: no %s in %s" (drover-schedule--trigger-label (plist-get job :trigger))
                 (drover-schedule--span (or (drover-schedule--trigger-get (plist-get job :trigger) :lifetime)
                                            (- expires (or (plist-get job :sent-at) (plist-get job :created)
                                                           expires))))))
        (drover-message "Scheduled prompt ended — %s: %s" (plist-get job :title) (plist-get job :error))
        (drover-schedule--release job)))))

(defun drover-schedule--job-target (job)
  "Return the target of JOB, as `drover-schedule-target' does, with its options."
  (list :link (plist-get job :link) :backend (plist-get job :backend)
        :directory (plist-get job :directory) :title (plist-get job :title)
        :options (plist-get job :options)))

(defun drover-schedule--notify (watch text)
  "Send a copy of the prompt of WATCH, followed by TEXT, out of every window.
While the copy sent last has not gone, TEXT joins it instead, unless
it may have gone already."
  (let ((pending (seq-find (lambda (job)
                             (and (equal (plist-get job :watch) (plist-get watch :id))
                                  (memq (plist-get job :status) '(pending opening waiting))
                                  (null (plist-get job :uncertain))))
                           (drover-schedule--jobs))))
    (cond
     ((null pending)
      (drover-schedule-deliver (drover-schedule--job-target watch)
                               (drover-schedule--with-text (drover-schedule--going watch) text)
                               :hidden t :origin "watch" :watch (plist-get watch :id)))
     ((and (stringp text) (not (string-blank-p text)))
      (setf (plist-get pending :prompt) (concat (plist-get pending :prompt) "\n" (string-trim text)))
      (drover-schedule--save)))))

(defun drover-schedule--rewatch (job)
  "Have JOB, a watch cancelled, ended or failed, wait for its event again.
Its event is asked for anew, as when it was scheduled."
  (let ((key (drover-schedule--request (plist-get job :trigger) (plist-get job :argument))))
    (setf (plist-get job :after) key
          (plist-get job :expires) (drover-schedule--expiry job (float-time)))
    (drover-schedule--status job 'pending)
    (drover-schedule--arm-expiry job)
    job))

;;;; Waiting for a turn to end

(defun drover-schedule--turn-waiting-p (job)
  "Return non-nil when JOB waits for the end of its session's turn."
  (and (eq (plist-get job :status) 'pending)
       (null (plist-get job :due))
       (eq (plist-get job :turn) t)))

(defun drover-schedule--turn-over-p (job sessions)
  "Return non-nil when the turn JOB waits for ended, as drover's SESSIONS tell.
A session listed ended it once its turn is out of
`drover-active-statuses', whatever its status shows (see
`drover-session-turn-status').  One not listed ran no turn drover
sees: when its buffer ran the agent (:runs-in-buffer), its turn ended
with it; a service's session, once the backend lists every session the
service runs (:ready).  A backend not loaded tells nothing yet, nor
does another host not listing the session, as while not connected.
A prompt following another waits for the turn that one starts (see
`drover-schedule--follower-over-p')."
  (if (plist-get job :follows)
      (drover-schedule--follower-over-p job sessions)
    (if-let* ((session (drover-schedule--session-of job sessions)))
        (not (memq (drover-session-turn-status session) drover-active-statuses))
      (drover-schedule--unlisted-over-p job))))

(defun drover-schedule--session-of (job sessions)
  "Return the session of JOB's conversation among drover's SESSIONS, or nil."
  (let ((key (drover-schedule--key job)))
    (seq-find (lambda (session) (equal (drover-session-engine-key session) key)) sessions)))

(defun drover-schedule--unlisted-over-p (job)
  "Return non-nil when the turn of JOB's session ended, drover not listing it.
See `drover-schedule--turn-over-p'."
  (let ((backend (plist-get job :backend)))
    (cond ((drover-schedule--host job) nil)
          ((not (memq backend (drover-backends))) nil)
          ((drover-backend-property backend :runs-in-buffer) t)
          ((functionp (drover-backend-property backend :ready))
           (funcall (drover-backend-property backend :ready)))
          (t t))))

(defun drover-schedule--sessions ()
  "Return the sessions a scheduled prompt may go to, as drover lists them.
Those drover archived itself, a buffer still showing them, are among
them: delivery restores them first."
  (append (drover-known-sessions) (drover-archived-live-sessions)))

(defun drover-schedule--turn-check ()
  "Send the prompts waiting for a turn that ended, giving them the time now.
On `drover-changed-hook', which runs once backends reported changes."
  (drover-with-reporting "scheduled prompts after a turn"
    (let ((queue (drover-schedule--state)))
      (when-let* ((waiting (and (drover-schedule--queue-loaded queue)
                                (seq-filter #'drover-schedule--turn-waiting-p
                                            (drover-schedule--queue-jobs queue)))))
        (let* ((sessions (drover-schedule--sessions))
               (waiting (drover-schedule--follow-turns waiting sessions))
               (ended (seq-filter (lambda (job) (drover-schedule--turn-over-p job sessions)) waiting)))
          (when ended
            (dolist (job ended)
              (setf (plist-get job :due) (float-time)))
            (condition-case err
                (drover-schedule--save)
              (error (dolist (job ended)
                       (setf (plist-get job :due) nil))
                     (signal (car err) (cdr err))))
            (dolist (job ended)
              (drover-schedule--arm job 0))
            (drover-schedule--refresh)))))))

;;;; Following the turn another prompt starts

(defun drover-schedule--leader (job)
  "Return the prompt JOB follows, or nil.
Nil when JOB follows none, or the one it follows left the queue."
  (when-let* ((id (plist-get job :follows)))
    (drover-schedule--job id)))

(defun drover-schedule--followers (job)
  "Return the prompts waiting for the end of the turn JOB starts."
  (let ((id (plist-get job :id)))
    (seq-filter (lambda (other)
                  (and (equal (plist-get other :follows) id) (drover-schedule--turn-waiting-p other)))
                (drover-schedule--jobs))))

(defun drover-schedule--lead (job status)
  "Bring the prompts following JOB in line with STATUS, JOB's new one.
Before the queue is saved with it.  As JOB is submitted, each waits
from now for its session's turn to start, then to end: its :went is
now, its :started none yet.  As JOB is cancelled, each is cancelled,
and those following them.  Failed or interrupted, JOB may be retried,
and they wait: submitted again, the turn they wait for starts then."
  (pcase status
    ('sending
     (let ((now (float-time)))
       (dolist (follower (drover-schedule--followers job))
         (setf (plist-get follower :went) now
               (plist-get follower :started) nil))))
    ('cancelled
     (let ((line (drover-schedule--prompt-line (plist-get job :prompt))))
       (dolist (follower (drover-schedule--followers job))
         (setf (plist-get follower :status) 'cancelled
               (plist-get follower :error)
               (drover-bound-line (format "The prompt it followed, %s, was cancelled" line)))
         (drover-schedule--lead follower 'cancelled))))))

(defun drover-schedule--leader-went-p (job)
  "Return non-nil when the prompt JOB follows went, surely.
The turn it starts is the one JOB waits for: that prompt was submitted
\(:went), and its front end took it, or it left the queue since."
  (and (plist-get job :went)
       (let ((leader (drover-schedule--leader job)))
         (or (null leader) (eq (plist-get leader :status) 'sent)))))

(defun drover-schedule--follow-turns (waiting sessions)
  "Note how the turns the prompts WAITING follow stand; return those waiting.
SESSIONS are drover's.  A prompt following another notes, once that one
was submitted, that its session's turn started (:started), as SESSIONS
show it running: once the front end took the prompt, or, while it is
being taken, a turn that began since it was submitted, as a service
tells the turn before answering the request.  One whose prompt before
was cancelled, or left the queue before it went, is cancelled.  The
queue is saved when any changed."
  (let ((changed nil)
        (now (float-time)))
    (dolist (job waiting)
      (when (plist-get job :follows)
        (let ((leader (drover-schedule--leader job))
              (went (plist-get job :went)))
          (cond
           ((and (null leader) (null went))
            (setf (plist-get job :status) 'cancelled
                  (plist-get job :error) "The prompt it followed left the queue before it went")
            (setq changed t))
           ;; Cancelled otherwise than through its status, as by its event.
           ((and leader (eq (plist-get leader :status) 'cancelled))
            (drover-schedule--lead leader 'cancelled)
            (setq changed t))
           ((and went (null (plist-get job :started))
                 (when-let* ((session (drover-schedule--session-of job sessions)))
                   (and (drover-session-turn-active-p session)
                        (or (drover-schedule--leader-went-p job)
                            (and (or (eq (plist-get leader :status) 'sending)
                                     (plist-get leader :uncertain))
                                 (>= (or (drover-session-since session) 0) went))))))
            (setf (plist-get job :started) now)
            (setq changed t))))))
    (when changed
      (drover-schedule--save)
      (drover-schedule--refresh))
    (seq-filter #'drover-schedule--turn-waiting-p waiting)))

(defun drover-schedule--follower-over-p (job sessions)
  "Return non-nil when the turn the prompt before JOB started ended.
SESSIONS are drover's.  Once that prompt went (see
`drover-schedule--leader-went-p'): the turn seen running since, now out
of `drover-active-statuses'; or, never seen running, a turn ended since
it went, unseen, done or failed, as one too short to be seen, or one
run while Emacs did not.  A turn ended and seen, idle, tells nothing
alone: a turn ended before may have been seen meanwhile.  A session
drover does not list tells as for any prompt waiting for a turn (see
`drover-schedule--turn-over-p'), once its turn was seen running."
  (and (drover-schedule--leader-went-p job)
       (if-let* ((session (drover-schedule--session-of job sessions)))
           (and (not (drover-session-turn-active-p session))
                (or (plist-get job :started)
                    (and (memq (drover-session-turn-status session) '(done failed))
                         (> (or (drover-session-since session) 0) (plist-get job :went)))))
         (and (plist-get job :started) (drover-schedule--unlisted-over-p job)))))

;;;; Adding prompts

(defun drover-schedule--new-job (target prompt instruction &rest when)
  "Return a new pending prompt of TARGET, PROMPT and INSTRUCTION.
WHEN is a plist telling when it goes: (:due TIME), (:turn t) or (:after
KEY :trigger TRIGGER)."
  (append (list :id (drover-schedule--uuid))
          when
          (unless (plist-member when :due) (list :due nil))
          (list :prompt prompt :instruction instruction :created (float-time)
                :status 'pending :error nil :sent-at nil)
          (copy-sequence target)))

(defun drover-schedule--push (job &optional undo)
  "Add JOB to the queue and save it, or signal an error.
JOB not valid, or the queue not saved, it is left out, and UNDO, a
function of no argument, called."
  (unless (drover-schedule-job-valid-p job)
    (when undo (funcall undo))
    (error "Invalid scheduled prompt"))
  (let ((queue (drover-schedule-load)))
    (push job (drover-schedule--queue-jobs queue))
    (condition-case err
        (drover-schedule--save)
      (error (setf (drover-schedule--queue-jobs queue) (delq job (drover-schedule--queue-jobs queue)))
             (when undo (funcall undo))
             (signal (car err) (cdr err))))
    job))

(defun drover-schedule--prompt-line (prompt)
  "Return PROMPT on one line, bounded, as messages and the list show it."
  (drover-bound-line (replace-regexp-in-string "[\n\r]+" " " (drover-bound-text prompt 4))))

(defun drover-schedule-add (target time prompt &optional instruction reference-time)
  "Schedule PROMPT for TARGET at TIME, and return the scheduled prompt.
TARGET is what `drover-schedule-target' returns, with the explicit
:options to apply first, if any; INSTRUCTION is what the time was read
from.  TIME must be after REFERENCE-TIME, by default now: a prompt
scheduled a moment ago goes at once."
  (unless (and (time-less-p (or reference-time (current-time)) time)
               (stringp prompt) (not (string-blank-p prompt)))
    (error "Need a future time and a nonempty prompt"))
  (let ((job (drover-schedule--push (drover-schedule--new-job target prompt instruction
                                                              :due (float-time time)))))
    (drover-schedule--arm job)
    (drover-schedule--refresh)
    (drover-message "Scheduled %S for %s — %s" (drover-schedule--prompt-line prompt)
                    (format-time-string "%a %F %R %Z" time) (plist-get job :title))
    job))

(defun drover-schedule-add-after-trigger (target trigger prompt &optional instruction argument)
  "Schedule PROMPT for TARGET after the next event TRIGGER, asking for it.
See `drover-schedule-add' for TARGET and INSTRUCTION, and
`drover-schedule-define-trigger' for TRIGGER.  ARGUMENT is what the
event concerns, needed when it takes one (:read).  For an event that
repeats, the prompt is a watch, sent on each (:repeat).  Return the
prompt."
  (unless (and (stringp prompt) (not (string-blank-p prompt)))
    (error "Need a nonempty prompt"))
  (when (and (drover-schedule--trigger-get trigger :read)
             (not (and (stringp argument) (not (string-blank-p argument)))))
    (error "The %s needs what it concerns" (drover-schedule--trigger-label trigger)))
  (let* ((argument (and (drover-schedule--trigger-get trigger :read) argument))
         (key (drover-schedule--request trigger argument))
         (repeat (and (drover-schedule--trigger-get trigger :repeat) t))
         (job (apply #'drover-schedule--new-job target prompt instruction :after key :trigger trigger
                     (append (and argument (list :argument argument))
                             (and repeat (list :repeat t :fired 0))))))
    (when repeat
      (setq job (plist-put job :expires (drover-schedule--expiry job))))
    (drover-schedule--push job (lambda () (drover-schedule--release job)))
    (drover-schedule--arm-expiry job)
    (drover-schedule--refresh)
    (drover-message "Scheduled %S %s — %s" (drover-schedule--prompt-line prompt)
                    (drover-schedule--event-text job) (plist-get job :title))
    job))

(defun drover-schedule-add-after-turn (target prompt &optional instruction)
  "Schedule PROMPT for TARGET once its session's running turn ends.
See `drover-schedule-add' for TARGET and INSTRUCTION.  Return the prompt."
  (unless (and (stringp prompt) (not (string-blank-p prompt)))
    (error "Need a nonempty prompt"))
  (let ((job (drover-schedule--push (drover-schedule--new-job target prompt instruction :turn t))))
    (drover-schedule--refresh)
    (drover-message "Scheduled %S after the turn of %s" (drover-schedule--prompt-line prompt)
                    (plist-get job :title))
    ;; The turn may have ended while the time was read.
    (drover-schedule--turn-check)
    job))

(defconst drover-schedule-chain-limit 8
  "Prompts at most of a chain, the first included.
See `drover-schedule-add-chain'.")

(defconst drover-schedule--target-keys '(:link :backend :directory :title :options :hidden :by)
  "The keys of a prompt telling where and how it goes.
The prompts following it share them.")

(defun drover-schedule--following (leader prompts)
  "Return new prompts of PROMPTS, each following the one before it.
The first follows LEADER.  Not saved.  Each waits for the end of the
turn the one before it starts, going where LEADER goes, as LEADER goes
\(`drover-schedule--target-keys')."
  (unless (and (consp prompts)
               (seq-every-p (lambda (prompt) (and (stringp prompt) (not (string-blank-p prompt)))) prompts))
    (error "Need nonempty prompts"))
  (when (length> prompts (1- drover-schedule-chain-limit))
    (error "A chain holds %d prompts at most" drover-schedule-chain-limit))
  (let ((target (cl-loop for key in drover-schedule--target-keys
                         when (plist-member leader key)
                         append (list key (plist-get leader key))))
        (previous leader))
    (mapcar (lambda (prompt)
              (setq previous (drover-schedule--new-job
                              target prompt
                              (format "after the turn %s starts"
                                      (drover-schedule--prompt-line (plist-get previous :prompt)))
                              :turn t :follows (plist-get previous :id) :went nil :started nil)))
            prompts)))

(defun drover-schedule--push-all (jobs)
  "Add JOBS to the queue and save it, all of them or none; return JOBS.
Signal an error when one is not valid, or the queue was not saved."
  (unless (seq-every-p #'drover-schedule-job-valid-p jobs)
    (error "Invalid scheduled prompt"))
  (let* ((queue (drover-schedule-load))
         (before (drover-schedule--queue-jobs queue)))
    (setf (drover-schedule--queue-jobs queue) (append (reverse jobs) before))
    (condition-case err
        (drover-schedule--save)
      (error (setf (drover-schedule--queue-jobs queue) before)
             (signal (car err) (cdr err))))
    jobs))

(defun drover-schedule-add-followers (leader prompts)
  "Schedule PROMPTS to follow LEADER, a prompt of the queue, one after another.
Each goes once the turn the one before it starts ended: the first once
LEADER's turn ended, the next once the first's did.  They go where
LEADER goes, as LEADER goes, its agent, model and effort applied.  All
are saved together, or none; LEADER may wait for anything, a time, a
turn or an event.  Return them, in order."
  (let ((followers (drover-schedule--push-all (drover-schedule--following leader prompts))))
    (drover-schedule--refresh)
    followers))

(defun drover-schedule-add-chain (target prompts &optional instruction)
  "Schedule PROMPTS for TARGET one after the other; return them, in order.
The first goes once its session's running turn ended, at once when
none runs; each next once the turn the one before it starts ended (see
`drover-schedule-add-followers'), so that one prompt's turn runs whole
before the next goes, whatever the user does between.  See
`drover-schedule-add' for TARGET, and INSTRUCTION, what the first's
time was read from.  All are saved together, or none."
  (unless (and (consp prompts) (stringp (car prompts)) (not (string-blank-p (car prompts))))
    (error "Need nonempty prompts"))
  (let* ((leader (drover-schedule--new-job target (car prompts) instruction :turn t))
         (jobs (drover-schedule--push-all
                (cons leader (and (cdr prompts) (drover-schedule--following leader (cdr prompts)))))))
    (drover-schedule--refresh)
    (drover-message "Scheduled %s — %s"
                    (mapconcat (lambda (job) (format "%S" (drover-schedule--prompt-line (plist-get job :prompt))))
                               jobs ", then ")
                    (plist-get leader :title))
    ;; The turn may have ended already: the first goes at once.
    (drover-schedule--turn-check)
    jobs))

(defun drover-schedule-chain (session prompts)
  "Send PROMPTS to SESSION one after another, each once the turn before ended.
The first goes once SESSION's running turn ended, at once when none
runs, the next once the turn the first starts ended, and so on (see
`drover-schedule-add-chain'), each out of every window, as a front end
takes a prompt typed: one beginning with a command of the session runs
it.  The chain is kept in the queue of scheduled prompts, through
restarts of Emacs, and listed there.  A session of another host has its
host keep it (see `drover-remote-schedule-now').  Return the first
prompt, a plist, as the queue holds it, or as `drover-schedule-view'
describes one of another host.  Signal a `user-error' when SESSION
takes no prompt here, or its host refuses."
  (unless (and (consp prompts)
               (seq-every-p (lambda (prompt) (and (stringp prompt) (not (string-blank-p prompt)))) prompts))
    (user-error "No prompts to send"))
  (when (length> prompts drover-schedule-chain-limit)
    (user-error "A chain holds %d prompts at most" drover-schedule-chain-limit))
  (drover-schedule--start)
  (let ((target (drover-schedule-session-target session)))
    (if (plist-get target :host)
        (progn
          (require 'drover-remote-schedule)
          (let ((view (drover-remote-schedule-now (plist-get target :session) "when turn ends" (car prompts)
                                                  nil nil nil (cdr prompts))))
            (drover-message "Scheduled %s — %s on %s"
                            (mapconcat (lambda (prompt) (format "%S" (drover-schedule--prompt-line prompt)))
                                       prompts ", then ")
                            (plist-get view :title) (drover-host-label (plist-get view :host)))
            view))
      (car (drover-schedule-add-chain (append target (list :hidden t)) prompts "when turn ends")))))

(defun drover-schedule-enqueue (target chosen text)
  "Schedule TEXT for TARGET when CHOSEN tells, and return the prompt.
CHOSEN is what `drover-schedule-read-when' returns.  A TARGET of another
host (:host, see `drover-schedule-session-target') has that host keep
the prompt, waited for: the prompt returned is then as
`drover-schedule-view' describes it (see `drover-schedule--enqueue-there')."
  (if (plist-get target :host)
      (drover-schedule--enqueue-there target chosen text)
    (pcase-let ((`(,when ,input ,read-at ,argument) chosen))
      (cond ((eq when 'turn-end) (drover-schedule-add-after-turn target text input))
            ((symbolp when) (drover-schedule-add-after-trigger target when text input argument))
            ((drover-schedule-recurrence-p when)
             (drover-schedule-add-recurring target (plist-get when :every) text input))
            (t (drover-schedule-add target when text input read-at))))))

(defun drover-schedule--told-when (chosen)
  "Return when CHOSEN tells, as another host reads it: a time, or a text.
CHOSEN is what `drover-schedule-read-when' returns.  A time goes as it
is, moved to that host's clock; the end of a turn, a recurrence and an
event go as text, which that host reads with its own zone and events
\(see `drover-schedule-when'), the event by its label."
  (pcase-let ((`(,when ,input ,_read-at ,_argument) chosen))
    (cond ((eq when 'turn-end) "when turn ends")
          ((drover-schedule-recurrence-p when) input)
          ((symbolp when)
           (concat (if (drover-schedule--event-get when :repeat) "on each " "after the next ")
                   (drover-schedule--event-label when)))
          (t when))))

(defun drover-schedule--enqueue-there (target chosen text &optional then)
  "Have the host of TARGET, a session of another host, keep TEXT for CHOSEN.
TARGET and CHOSEN are as `drover-schedule-enqueue' takes them, with
TARGET's :options, the agent, model and effort to apply first, and
:by, who asked.  Waited for, told, and returned as
`drover-schedule-view' describes it, or a `user-error' telling why
not; with THEN, a function, nothing is waited for, and THEN is called
once with the prompt or nil, then why not."
  (require 'drover-remote-schedule)
  (let ((session (plist-get target :session))
        (when (drover-schedule--told-when chosen))
        (argument (nth 3 chosen))
        (options (plist-get target :options))
        (by (plist-get target :by)))
    (if then
        (drover-remote-schedule-ask session when text argument by options then)
      (let ((view (drover-remote-schedule-now session when text argument by options)))
        (drover-message "Scheduled %S: %s — %s on %s" (drover-schedule--prompt-line text)
                        (drover-schedule-view-when view) (plist-get view :title)
                        (drover-host-label (plist-get view :host)))
        view))))

(defun drover-schedule-default-prompt (chosen)
  "Return the prompt an empty one stands for when CHOSEN tells when, or nil.
CHOSEN is what `drover-schedule-read-when' returns: the :prompt of its
event, if any (see `drover-schedule-define-trigger')."
  (pcase-let ((`(,when ,_input ,_read-at ,argument) chosen))
    (when (and when (symbolp when) (not (eq when 'turn-end)))
      (drover-schedule--trigger-prompt when argument))))

(defun drover-schedule--trigger-prompt (trigger argument)
  "Return the :prompt of event TRIGGER for ARGUMENT, or nil.
Of the events a time being read names (see `drover-schedule--event-get')."
  (let* ((prompt (drover-schedule--event-get trigger :prompt))
         (text (if (functionp prompt) (funcall prompt argument) prompt)))
    (and (stringp text) (not (string-blank-p text)) text)))

;;;; Prompts other modules deliver

(defun drover-schedule-deliver (target prompt &rest properties)
  "Deliver PROMPT to TARGET now, through the queue, and return the prompt.
TARGET is as for `drover-schedule-add'.  PROPERTIES are properties more
the prompt keeps, keywords it has not, such as :hidden t, resuming the
session in no window, or :origin, a string naming what sent it, as a
goal (`drover-goal').  As a prompt scheduled, it is saved before it is
armed, goes one at a time to its conversation, restores an archived
one first, and is submitted once the session's backend can take it
without touching a draft (its :blocker and :submit).  Its delivery is
followed with `drover-schedule-job' as `drover-schedule-changed-hook'
runs; `drover-schedule-forget' removes it from the queue once over."
  (unless (and (stringp prompt) (not (string-blank-p prompt)))
    (error "Need a nonempty prompt"))
  (let ((job (drover-schedule--new-job target prompt nil :due (float-time))))
    (cl-loop for (key value) on properties by #'cddr
             unless (plist-member job key)
             do (setq job (plist-put job key value)))
    (drover-schedule--push job)
    (drover-schedule--arm job 0)
    (drover-schedule--refresh)
    job))

(defun drover-schedule-job (id)
  "Return the scheduled prompt ID, a plist, or nil, reading nothing.
Its :status tells how its delivery stands, one of
`drover-schedule--statuses', :sent-at when it went, and :error why it
failed.  Nil before the queue was read."
  (and (drover-layout-current-p drover-schedule--queue 'drover-schedule--queue)
       (drover-schedule--queue-loaded drover-schedule--queue)
       (drover-schedule--job id)))

(defun drover-schedule-forget (id)
  "Remove the scheduled prompt ID from the queue, once it went or failed.
Return non-nil when it was removed; one pending or being delivered
stays.  Signal an error when the queue cannot be saved."
  (when-let* ((job (drover-schedule-job id))
              ((memq (plist-get job :status) '(sent failed interrupted cancelled))))
    (let ((queue (drover-schedule--state)))
      (setf (drover-schedule--queue-jobs queue) (delq job (drover-schedule--queue-jobs queue)))
      (condition-case err
          (drover-schedule--save)
        (error (push job (drover-schedule--queue-jobs queue))
               (signal (car err) (cdr err))))
      (drover-schedule--refresh)
      t)))

;;;; Reading the time

(defconst drover-schedule-day-parts
  '(("morning" . 9) ("noon" . 12) ("afternoon" . 14) ("evening" . 18) ("night" . 21))
  "Hours the parts of a day stand for.")

(defconst drover-schedule--weekdays
  '(("sunday" . 0) ("sun" . 0) ("monday" . 1) ("mon" . 1) ("tuesday" . 2) ("tues" . 2) ("tue" . 2)
    ("wednesday" . 3) ("wed" . 3) ("thursday" . 4) ("thurs" . 4) ("thur" . 4) ("thu" . 4)
    ("friday" . 5) ("fri" . 5) ("saturday" . 6) ("sat" . 6))
  "Weekday names and abbreviations, with their `decode-time' numbers.")

(defun drover-schedule--clock (text)
  "Return the (HOUR . MINUTE) TEXT names, a time of day, or nil."
  (cond
   ((string-match "\\`\\([0-9]\\{1,2\\}\\)\\(?::\\([0-9]\\{2\\}\\)\\)? ?\\([ap]\\)m\\'" text)
    (let ((hour (string-to-number (match-string 1 text)))
          (minute (if (match-string 2 text) (string-to-number (match-string 2 text)) 0)))
      (when (and (<= 1 hour 12) (< minute 60))
        (cons (+ (% hour 12) (if (equal (match-string 3 text) "p") 12 0)) minute))))
   ((string-match "\\`\\([0-9]\\{1,2\\}\\):\\([0-9]\\{2\\}\\)\\'" text)
    (let ((hour (string-to-number (match-string 1 text)))
          (minute (string-to-number (match-string 2 text))))
      (when (and (< hour 24) (< minute 60))
        (cons hour minute))))
   ((assoc text drover-schedule-day-parts)
    (cons (cdr (assoc text drover-schedule-day-parts)) 0))))

(defun drover-schedule--local-time (second minute hour day month year zone)
  "Return the first time reading SECOND MINUTE HOUR on a day in ZONE, or nil.
The day is DAY of MONTH of YEAR; DAY may overflow the month.  When the
clock goes back, a local time happens twice, an hour apart: it is the
first, the one in daylight saving time, on every platform, where
`encode-time' leaves the choice to the platform's own.  A local time
the clock skips is nil."
  (let ((wanted (list hour minute second)))
    (car (sort (seq-filter (lambda (time)
                             (let ((back (decode-time time zone)))
                               (equal (list (decoded-time-hour back) (decoded-time-minute back)
                                            (decoded-time-second back))
                                      wanted)))
                           (seq-keep (lambda (dst)
                                       (ignore-errors
                                         (encode-time (list second minute hour day month year nil dst zone))))
                                     '(t nil)))
               #'time-less-p))))

(defun drover-schedule--at (year month day clock zone)
  "Return the time of CLOCK, (HOUR . MINUTE), on a day in ZONE, or nil.
The day is DAY of MONTH of YEAR; DAY may overflow the month.  A local
time the day has twice is the first, one it does not have nil (see
`drover-schedule--local-time')."
  (drover-schedule--local-time 0 (cdr clock) (car clock) day month year zone))

(defun drover-schedule--on-day (day clock now zone)
  "Return the time of CLOCK on DAY, the next one after NOW when DAY recurs.
DAY is a string a DAY of `drover-schedule-parse-time' matched; CLOCK is
\(HOUR . MINUTE).  Nil when that date or time does not exist."
  (let* ((today (decode-time now zone))
         (year (decoded-time-year today))
         (month (decoded-time-month today))
         (date (decoded-time-day today)))
    (cond
     ((equal day "today") (drover-schedule--at year month date clock zone))
     ((equal day "tomorrow") (drover-schedule--at year month (1+ date) clock zone))
     ((assoc day drover-schedule--weekdays)
      (let* ((ahead (mod (- (cdr (assoc day drover-schedule--weekdays)) (decoded-time-weekday today)) 7))
             (time (drover-schedule--at year month (+ date ahead) clock zone)))
        (if (or (null time) (time-less-p now time))
            time
          (drover-schedule--at year month (+ date ahead 7) clock zone))))
     ((string-match "\\`\\([0-9]\\{1,2\\}\\)/\\([0-9]\\{1,2\\}\\)\\(?:/\\([0-9]\\{4\\}\\)\\)?\\'" day)
      (let ((wanted-month (string-to-number (match-string 1 day)))
            (wanted-day (string-to-number (match-string 2 day)))
            (wanted-year (and (match-string 3 day) (string-to-number (match-string 3 day)))))
        (cl-flet ((valid (year)
                    (<= wanted-day (date-days-in-month year wanted-month))))
          (when (<= 1 wanted-month 12)
            (if wanted-year
                (and (valid wanted-year)
                     (drover-schedule--at wanted-year wanted-month wanted-day clock zone))
              ;; February 29 recurs only in leap years.
              (catch 'found
                (dolist (offset (number-sequence 0 8))
                  (when (valid (+ year offset))
                    (let ((time (drover-schedule--at (+ year offset) wanted-month wanted-day clock zone)))
                      (when (or (null time) (time-less-p now time))
                        (throw 'found time))))))))))))))

(defun drover-schedule--normalize (text)
  "Return TEXT in lower case, its blanks single spaces, trimmed."
  (downcase (string-trim (replace-regexp-in-string "[ \t\n]+" " " text))))

(defun drover-schedule--trigger-named (text)
  "Return the event TEXT, normalized, names, or nil.
As \"after [the [next]] LABEL\", or \"on each LABEL\" or \"on every
LABEL\"."
  (when (or (string-match "\\`after \\(?:the \\(?:next \\)?\\)?\\(.+\\)\\'" text)
            (string-match "\\`on \\(?:each\\|every\\) \\(.+\\)\\'" text))
    (let ((label (match-string 1 text)))
      (car (seq-find (lambda (entry)
                       (equal (drover-schedule--normalize (plist-get (cdr entry) :label)) label))
                     (drover-schedule--event-list))))))

(defun drover-schedule--time-re ()
  "Return the regexp of a time of day, as `drover-schedule--clock' reads it."
  (concat "\\(?:[0-9]\\{1,2\\}\\(?::[0-9]\\{2\\}\\)? ?[ap]m\\|[0-9]\\{1,2\\}:[0-9]\\{2\\}\\|"
          (regexp-opt (mapcar #'car drover-schedule-day-parts)) "\\)"))

(defun drover-schedule-parse-time (text now &optional zone)
  "Return when TEXT asks a prompt to be sent, relative to NOW, or nil.
The result is a time, the name of an event of
`drover-schedule-define-trigger', read \"after [the [next]] LABEL\" or
\"on each LABEL\", or a recurrence, (:every EVERY), read \"every ...\"
\(see `drover-schedule-parse-recurrence').
TEXT is \"in N UNIT\" with minutes, hours, days or weeks; \"[on] DAY
\[[at] TIME]\", \"[at] TIME [[on] DAY]\" or \"tonight\", DAY being today,
tomorrow, a weekday or a month/day[/year] date and TIME 9am, 5:30pm,
17:30 or a part of the day of `drover-schedule-day-parts'.  Minutes and
hours elapse; days and weeks keep the time of day across a change of
daylight saving time.  A weekday or date is the next one after NOW, a
day alone means 9:00, a time alone today, or tomorrow once past.  Case
and spacing do not matter; anything else is nil rather than a guess.
An explicit day can be past; the caller refuses it.  ZONE is as for
`decode-time', the local zone when nil."
  (let* ((recurrence (drover-schedule-parse-recurrence text))
         (text (drover-schedule--normalize text))
         (time-re (drover-schedule--time-re))
         (day-re (concat "\\(?:today\\|tomorrow\\|" (regexp-opt (mapcar #'car drover-schedule--weekdays))
                         "\\|[0-9]\\{1,2\\}/[0-9]\\{1,2\\}\\(?:/[0-9]\\{4\\}\\)?\\)")))
    (cond
     (recurrence)
     ((drover-schedule--trigger-named text))
     ((string-match (concat "\\`in \\([0-9]+\\|an?\\) ?"
                            "\\(m\\|mins?\\|minutes?\\|h\\|hrs?\\|hours?\\|d\\|days?\\|w\\|wks?\\|weeks?\\)\\'")
                    text)
      (let ((count (if (string-prefix-p "a" (match-string 1 text)) 1 (string-to-number (match-string 1 text))))
            (unit (aref (match-string 2 text) 0)))
        (pcase unit
          (?m (time-add now (* 60 count)))
          (?h (time-add now (* 3600 count)))
          (_ (let* ((decoded (decode-time now zone))
                    (day (+ (decoded-time-day decoded) (* count (if (eq unit ?w) 7 1)))))
               ;; A time of day the clock skips that day is left to `encode-time'.
               (or (drover-schedule--local-time (decoded-time-second decoded) (decoded-time-minute decoded)
                                                (decoded-time-hour decoded) day (decoded-time-month decoded)
                                                (decoded-time-year decoded) zone)
                   (progn (setf (decoded-time-day decoded) day
                                (decoded-time-dst decoded) -1
                                (decoded-time-zone decoded) zone)
                          (encode-time decoded))))))))
     ((equal text "tonight") (drover-schedule--on-day "today" '(21 . 0) now zone))
     ((or (string-match (concat "\\`\\(?:on \\)?\\(" day-re "\\)\\(?: \\(?:at \\)?\\(" time-re "\\)\\)?\\'") text)
          (string-match (concat "\\`\\(?:at \\)?\\(?2:" time-re "\\)\\(?: \\(?:on \\)?\\(?1:" day-re "\\)\\)?\\'") text))
      (let ((day (match-string 1 text))
            (clock (if (match-string 2 text) (drover-schedule--clock (match-string 2 text)) '(9 . 0))))
        (cond
         ((null clock) nil)
         (day (drover-schedule--on-day day clock now zone))
         (t (let ((time (drover-schedule--on-day "today" clock now zone)))
              (if (and time (time-less-p now time))
                  time
                (drover-schedule--on-day "tomorrow" clock now zone))))))))))

(defun drover-schedule-describe (when now &optional zone)
  "Describe WHEN, for a reader at NOW in ZONE.
WHEN is `turn-end', an event, a recurrence or a time."
  (cl-flet ((at (time)
              (format-time-string (if (= (decoded-time-year (decode-time time zone))
                                         (decoded-time-year (decode-time now zone)))
                                      "%a %-d %b %H:%M"
                                    "%a %-d %b %Y %H:%M")
                                  time zone)))
    (pcase when
      ('turn-end "after the running turn")
      ((pred symbolp) (format (if (drover-schedule--event-get when :repeat) "on each %s" "after the next %s")
                              (drover-schedule--event-label when)))
      ((pred drover-schedule-recurrence-p)
       (let* ((every (plist-get when :every))
              (next (drover-schedule-next-run every (float-time now) (float-time now) zone)))
         (concat (drover-schedule-describe-recurrence every)
                 (if next (concat ", next " (at (seconds-to-time next))) ", never"))))
      (_ (at when)))))

(defun drover-schedule--past-p (when now)
  "Return non-nil when WHEN is a time past NOW.
WHEN is as `drover-schedule-parse-time' returns it."
  (and when (not (symbolp when)) (not (drover-schedule-recurrence-p when))
       (not (time-less-p now when))))

(defun drover-schedule--unreadable (input)
  "Say why INPUT, which reads as no time, does not, on a line."
  (pcase (cdr (drover-schedule--split-zone input))
    (`(:unknown ,zone) (format "no time zone %s here" (drover-bound-line zone 60)))
    (_ (format "cannot read “%s” as a time" (drover-bound-line input 60)))))

;;;; Recurring prompts

(defconst drover-schedule--day-sets
  '(("day" 0 1 2 3 4 5 6) ("days" 0 1 2 3 4 5 6)
    ("weekday" 1 2 3 4 5) ("weekdays" 1 2 3 4 5)
    ("weekend" 0 6) ("weekends" 0 6))
  "Words naming sets of days, with their `decode-time' numbers.")

(defconst drover-schedule--day-names
  ["Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"]
  "Names of days, by their `decode-time' numbers.")

(defconst drover-schedule--minimum-interval 60
  "Seconds between two runs of a recurring prompt, at least.")

(defconst drover-schedule--recurrence-tolerance 120
  "Seconds a run of a recurring prompt may come late, and still be on time.
A timer comes late while Emacs is busy; past this, the run was missed,
as when the machine slept, and `drover-schedule-recurrence-catch-up'
decides.")

(defconst drover-schedule--recurrence-runs-limit 10000
  "Runs of a recurring prompt counted at most, as those missed are.")

(defconst drover-schedule--posix-zone-regexp
  (let ((offset "[-+]?[0-9]\\{1,2\\}\\(?::[0-9]\\{2\\}\\)\\{0,2\\}")
        (name "\\(?:[A-Za-z]\\{3,\\}\\|<[A-Za-z0-9+-]\\{3,\\}>\\)")
        (rule "M[0-9]\\{1,2\\}\\.[1-5]\\.[0-6]\\(?:/[0-9]\\{1,3\\}\\(?::[0-9]\\{2\\}\\)\\{0,2\\}\\)?"))
    (concat "\\`" name offset "\\(?:" name "\\(?:" offset "\\)?\\(?:," rule "," rule "\\)?\\)?\\'"))
  "Regexp of a time zone as POSIX TZ rules tell it.
Such as EST5EDT,M3.2.0,M11.1.0.")

(defconst drover-schedule--iana-zone-regexp
  "\\`[A-Za-z][A-Za-z0-9_+-]*\\(?:/[A-Za-z0-9_+-]+\\)+\\'"
  "Regexp of the name of an IANA time zone, such as America/Los_Angeles.")

(defun drover-schedule--zone-shape-p (zone)
  "Return non-nil when ZONE, a string, has the shape of a time zone.
UTC or GMT, POSIX TZ rules, or the name of an IANA zone."
  (and (stringp zone)
       (or (member zone '("UTC" "GMT"))
           (string-match-p drover-schedule--posix-zone-regexp zone)
           (string-match-p drover-schedule--iana-zone-regexp zone))
       t))

(defun drover-schedule-zone-known-p (zone)
  "Return non-nil when ZONE names a time zone this system reads as such.
UTC, GMT and POSIX TZ rules always; an IANA name when the system's time
zone files hold it (see `drover-schedule-zoneinfo-directories'):
otherwise the C library would read it as UTC, saying nothing."
  (and (drover-schedule--zone-shape-p zone)
       (or (not (string-match-p drover-schedule--iana-zone-regexp zone))
           (seq-some (lambda (directory)
                       (and (stringp directory) (not (string-empty-p directory))
                            (file-regular-p (expand-file-name zone directory))))
                     (cons (getenv "TZDIR") drover-schedule-zoneinfo-directories)))
       t))

(defun drover-schedule--split-zone (text)
  "Return (REST . ZONE) of TEXT, ZONE the time zone its last word names.
The word may follow \"in\", and keeps its case.  ZONE is nil when the
last word names none, and (:unknown WORD) when it has the shape of one
this system does not know (see `drover-schedule-zone-known-p')."
  (let ((text (string-trim text)))
    (if (string-match "\\(?:[ \t\n]+in\\)?[ \t\n]+\\([^ \t\n]+\\)\\'" text)
        (let* ((word (match-string 1 text))
               (rest (substring text 0 (match-beginning 0)))
               (zone (if (member (upcase word) '("UTC" "GMT")) (upcase word) word)))
          (cond ((not (drover-schedule--zone-shape-p zone)) (cons text nil))
                ;; A word of letters alone, of no digit nor slash, is no zone but UTC's or GMT's.
                ((and (not (member zone '("UTC" "GMT"))) (not (string-match-p "[0-9/]" zone)))
                 (cons text nil))
                ((drover-schedule-zone-known-p zone) (cons rest zone))
                (t (cons rest (list :unknown word)))))
      (cons text nil))))

(defun drover-schedule--days (text)
  "Return the sorted `decode-time' numbers of the days TEXT names, or nil.
A set, such as day, weekday or weekend, or weekdays by name, separated
by commas, spaces or \"and\", plural or not."
  (or (alist-get text drover-schedule--day-sets nil nil #'equal)
      (let ((words (split-string text "\\(?: *, *\\| and \\| \\)+" t))
            (days nil))
        (and words
             (catch 'unknown
               (dolist (word words)
                 (push (or (alist-get word drover-schedule--weekdays nil nil #'equal)
                           (and (string-suffix-p "s" word)
                                (alist-get (substring word 0 -1) drover-schedule--weekdays nil nil #'equal))
                           (throw 'unknown nil))
                       days))
               (sort (delete-dups days) #'<))))))

(defun drover-schedule-parse-recurrence (text)
  "Return the recurrence TEXT asks for, (:every EVERY), or nil.
TEXT is \"every N UNIT\", minutes or hours, at least a minute apart,
counted from when the prompt is scheduled: \"every 30m\", \"every 2
hours\", \"every hour\"; or \"every DAYS [[at] TIME] [[in] ZONE]\",
\"daily\" standing for \"every day\".  DAYS is day, weekday, weekend,
or weekdays by name, such as \"mon,wed,fri\" or \"monday and
thursday\"; TIME is as for `drover-schedule-parse-time', 9:00 when not
given, alone meaning every day (\"every morning\").  ZONE, a time zone
this system knows, such as UTC, Europe/Paris or POSIX TZ rules, reads
TIME there rather than in the local zone (see
`drover-schedule-zone-known-p').  EVERY is (:interval SECONDS), or
\(:days DAYS :at (HOUR . MINUTE)) with :zone ZONE when given.  Case and
spacing do not matter, but ZONE's; anything else is nil."
  (pcase-let* ((`(,rest . ,zone) (drover-schedule--split-zone text))
               (rest (drover-schedule--normalize rest))
               (rest (if (string-match "\\`daily\\(\\'\\| \\)" rest)
                         (concat "every day" (substring rest 5))
                       rest)))
    (cond
     ((consp zone) nil)
     ((string-match "\\`every \\(?:\\([0-9]+\\) ?\\)?\\(m\\|mins?\\|minutes?\\|h\\|hrs?\\|hours?\\)\\'" rest)
      (let ((seconds (* (if (match-string 1 rest) (string-to-number (match-string 1 rest)) 1)
                        (if (eq (aref (match-string 2 rest) 0) ?h) 3600 60))))
        (and (>= seconds drover-schedule--minimum-interval) (null zone)
             (list :every (list :interval seconds)))))
     ((string-match "\\`every \\(.+\\)\\'" rest)
      (let* ((body (match-string 1 rest))
             (timed (string-match (concat "\\(?:\\`\\| \\)\\(?:at \\)?\\(" (drover-schedule--time-re) "\\)\\'")
                                  body))
             (time-text (and timed (match-string 1 body)))
             (days-text (if timed (string-trim (substring body 0 timed)) body))
             (clock (if timed (drover-schedule--clock time-text) '(9 . 0)))
             (days (if (string-empty-p days-text)
                       (and timed '(0 1 2 3 4 5 6))
                     (drover-schedule--days days-text))))
        (and clock days
             (list :every (append (list :days days :at clock) (and zone (list :zone zone))))))))))

(defun drover-schedule-recurrence-p (when)
  "Return non-nil when WHEN is a recurrence.
See `drover-schedule-parse-recurrence'."
  (and (consp when) (eq (car when) :every)))

(defun drover-schedule-recurrence-valid-p (every)
  "Return non-nil when EVERY is a recurrence as the queue holds it.
See `drover-schedule-parse-recurrence'."
  (and (plistp every)
       (let ((interval (plist-get every :interval))
             (days (plist-get every :days))
             (at (plist-get every :at))
             (zone (plist-get every :zone)))
         (if interval
             (and (natnump interval) (>= interval drover-schedule--minimum-interval)
                  (null days) (null at) (null zone))
           (and (proper-list-p days) days
                (seq-every-p (lambda (day) (and (natnump day) (< day 7))) days)
                (= (length days) (length (delete-dups (copy-sequence days))))
                (consp at) (natnump (car at)) (< (car at) 24) (natnump (cdr at)) (< (cdr at) 60)
                (or (null zone) (drover-schedule--zone-shape-p zone)))))
       t))

(defun drover-schedule-next-run (every after &optional anchor zone)
  "Return the first run of the recurrence EVERY strictly after AFTER, or nil.
AFTER and the run are float times.  The runs of an interval count from
ANCHOR, by default AFTER.  Clock times are read in EVERY's zone, else
ZONE, as `decode-time' takes it, the local zone when nil: a time of day
keeps its hour across changes of daylight saving time, a day that lacks
it, skipped by the spring change, has no run, and a day that has it
twice, at the fall change, runs at the first."
  (if-let* ((interval (plist-get every :interval)))
      (let ((anchor (or anchor after)))
        (+ anchor (* interval (1+ (floor (- after anchor) interval)))))
    (let* ((zone (or (plist-get every :zone) zone))
           (today (decode-time (seconds-to-time after) zone))
           (days (plist-get every :days))
           (clock (plist-get every :at)))
      (cl-loop for offset from 0 below 15
               for time = (and (memq (mod (+ (decoded-time-weekday today) offset) 7) days)
                               (drover-schedule--at (decoded-time-year today) (decoded-time-month today)
                                                    (+ (decoded-time-day today) offset) clock zone))
               when (and time (< after (float-time time)))
               return (float-time time)))))

(defun drover-schedule-describe-recurrence (every)
  "Describe the recurrence EVERY, such as \"every weekday at 09:00\"."
  (if-let* ((interval (plist-get every :interval)))
      (cond ((= interval 3600) "every hour")
            ((zerop (% interval 3600)) (format "every %d hours" (/ interval 3600)))
            ((= interval 60) "every minute")
            (t (format "every %d minutes" (/ interval 60))))
    (let ((days (plist-get every :days))
          (at (plist-get every :at))
          (zone (plist-get every :zone)))
      (concat (pcase days
                ('(0 1 2 3 4 5 6) "every day")
                ('(1 2 3 4 5) "every weekday")
                ('(0 6) "every Saturday and Sunday")
                (_ (let ((names (mapcar (lambda (day) (aref drover-schedule--day-names day)) days)))
                     (concat "every "
                             (if (cdr names)
                                 (concat (string-join (butlast names) ", ") " and " (car (last names)))
                               (car names))))))
              (format " at %02d:%02d" (car at) (cdr at))
              (and zone (format " %s" zone))))))

(defun drover-schedule--next-of (job after)
  "Return the first run of the recurring prompt JOB after AFTER, or nil."
  (drover-schedule-next-run (plist-get job :every) after (plist-get job :created)))

(defun drover-schedule--runs-from (job from now)
  "Return (COUNT . LATEST) of the runs of the recurring prompt JOB in FROM..NOW.
FROM, a run, and NOW are included; COUNT is bounded by
`drover-schedule--recurrence-runs-limit'.  LATEST is nil when none."
  (if-let* ((interval (plist-get (plist-get job :every) :interval)))
      (if (> from now)
          (cons 0 nil)
        (let ((count (min drover-schedule--recurrence-runs-limit (1+ (floor (- now from) interval)))))
          (cons count (+ from (* interval (1- count))))))
    (let ((count 0) (latest nil) (run from))
      (while (and run (<= run now) (< count drover-schedule--recurrence-runs-limit))
        (setq count (1+ count) latest run run (drover-schedule--next-of job run)))
      (cons count latest))))

(defun drover-schedule--copy-pending (job)
  "Return the copy of the recurring prompt JOB that has not gone yet, or nil."
  (seq-find (lambda (other)
              (and (equal (plist-get other :recurrence) (plist-get job :id))
                   (memq (plist-get other :status) '(pending opening waiting sending))))
            (drover-schedule--jobs)))

(defun drover-schedule--prune-copies (job)
  "Remove the oldest copies of the recurring prompt JOB that went or failed.
`drover-schedule-recurrence-keep' of them stay."
  (let* ((queue (drover-schedule--state))
         (over (seq-filter (lambda (other)
                             (and (equal (plist-get other :recurrence) (plist-get job :id))
                                  (memq (plist-get other :status) '(sent failed interrupted cancelled))))
                           (drover-schedule--queue-jobs queue)))
         (old (nthcdr drover-schedule-recurrence-keep over)))
    (when old
      (setf (drover-schedule--queue-jobs queue) (seq-difference (drover-schedule--queue-jobs queue) old #'eq))
      (drover-schedule--save))))

(defun drover-schedule--send-copy (job)
  "Deliver a copy of the prompt of JOB, a recurring prompt, now; return it.
The copy goes through the queue as any prompt, to the same session,
with JOB's options, and out of every window when JOB was scheduled so."
  (apply #'drover-schedule-deliver (drover-schedule--job-target job) (drover-schedule--going job)
         :origin "recurring" :recurrence (plist-get job :id)
         (append (and (plist-get job :hidden) (list :hidden t))
                 (and (plist-get job :by) (list :by (plist-get job :by)))
                 (and (plist-get job :by-link) (list :by-link (plist-get job :by-link))))))

(defun drover-schedule--recur (job)
  "Send a copy of JOB, a recurring prompt whose run fell due, then arm the next.
The runs JOB missed meanwhile, while Emacs did not run or the machine
slept, are skipped, but for one copy as `drover-schedule-recurrence-catch-up'
says; so is a run whose copy before has not gone yet.  JOB is saved
with its next run before the copy is armed."
  (let* ((now (float-time))
         (due (plist-get job :due)))
    (if (> due (1+ now))
        (drover-schedule--arm job)
      (pcase-let* ((`(,count . ,latest) (drover-schedule--runs-from job due now))
                   (late (- now (or latest due)))
                   (send (and (not (drover-schedule--copy-pending job))
                              (or (<= late drover-schedule--recurrence-tolerance)
                                  (pcase drover-schedule-recurrence-catch-up
                                    ('nil nil)
                                    ((pred numberp) (<= late drover-schedule-recurrence-catch-up))
                                    (_ t)))))
                   (next (drover-schedule--next-of job (max now due)))
                   (before (list (plist-get job :due) (plist-get job :fired)
                                 (plist-get job :sent-at) (plist-get job :skipped))))
        (if (null next)
            (drover-schedule--status job 'failed "It has no run in the next two weeks")
          (let ((skipped (- count (if send 1 0))))
            (setf (plist-get job :due) next)
            ;; `plist-put' adds a key in place, where `setf' would add it to a copy.
            (when (> skipped 0)
              (plist-put job :skipped (+ skipped (or (plist-get job :skipped) 0))))
            (condition-case err
                (if (not send)
                    (drover-schedule--save)
                  (plist-put job :fired (1+ (or (plist-get job :fired) 0)))
                  (plist-put job :sent-at now)
                  ;; The copy's save carries JOB's next run: one write for both.
                  (drover-schedule--send-copy job))
              (error
               (pcase-let ((`(,due ,fired ,sent-at ,skipped) before))
                 (plist-put job :due due)
                 (plist-put job :fired fired)
                 (plist-put job :sent-at sent-at)
                 (plist-put job :skipped skipped))
               (drover-schedule--arm job drover-schedule--minimum-interval)
               (signal (car err) (cdr err))))
            (drover-schedule--prune-copies job)
            (when (> skipped 0)
              (drover-schedule--log job 'skipped skipped))
            (drover-schedule--arm job)
            (when (and (not send) (> skipped 0))
              (drover-message "Recurring prompt skipped %d run%s — %s" skipped (if (= skipped 1) "" "s")
                              (plist-get job :title)))
            (drover-schedule--refresh)))))))

(defun drover-schedule-add-recurring (target every prompt &optional instruction)
  "Schedule PROMPT for TARGET at each run of the recurrence EVERY; return it.
See `drover-schedule-add' for TARGET and INSTRUCTION, and
`drover-schedule-parse-recurrence' for EVERY.  The prompt stays in the
queue, due at its next run, and sends a copy at each, until cancelled."
  (unless (and (drover-schedule-recurrence-valid-p every)
               (stringp prompt) (not (string-blank-p prompt)))
    (error "Need a recurrence and a nonempty prompt"))
  (when-let* ((zone (plist-get every :zone))
              ((not (drover-schedule-zone-known-p zone))))
    (error "No time zone %s here" zone))
  (let* ((now (float-time))
         (next (or (drover-schedule-next-run every now now)
                   (error "%s has no run in the next two weeks" (drover-schedule-describe-recurrence every))))
         (job (drover-schedule--new-job target prompt instruction :due next :every every :fired 0 :skipped 0)))
    (setf (plist-get job :created) now)
    (drover-schedule--push job)
    (drover-schedule--arm job)
    (drover-schedule--refresh)
    (drover-message "Scheduled %S %s, first %s — %s" (drover-schedule--prompt-line prompt)
                    (drover-schedule-describe-recurrence every)
                    (format-time-string "%a %F %R %Z" (seconds-to-time next)) (plist-get job :title))
    job))

(defvar drover-schedule--history nil
  "Times read when scheduling prompts.")

(defvar drover-schedule--turn nil
  "Non-nil while reading a time for a session whose turn is running.")

(defvar drover-schedule--default nil
  "The time scheduling sends to with empty input.")

(defvar-local drover-schedule--preview-overlay nil
  "Overlay showing in the minibuffer what the input resolves to.")

(defun drover-schedule--resolve (input now)
  "Return what INPUT asks for at NOW: `turn-end', an event, a time, or nil."
  (if (equal (drover-schedule--normalize input) "when turn ends")
      (and drover-schedule--turn 'turn-end)
    (drover-schedule-parse-time input now)))

(defun drover-schedule--preview-text (input)
  "Return what INPUT resolves to, for display while it is typed."
  (let* ((now (current-time))
         (when (drover-schedule--resolve input now)))
    (cond
     ((null when) (propertize "not a time" 'face 'error))
     ((drover-schedule--past-p when now)
      (propertize (concat (drover-schedule-describe when now) " is past") 'face 'error))
     (t (concat "→ " (drover-schedule-describe when now))))))

(defun drover-schedule--annotate (candidate)
  "Annotate a time CANDIDATE with the time it resolves to."
  (concat "  " (propertize (drover-schedule--preview-text candidate) 'face 'completions-annotations)))

(defun drover-schedule--preview ()
  "Show after the minibuffer's prompt what the input, or the default, resolves to."
  (drover-with-reporting "scheduling preview"
    (let* ((input (minibuffer-contents-no-properties))
           (text (drover-schedule--preview-text
                  (if (string-blank-p input) drover-schedule--default input))))
      (unless (and drover-schedule--preview-overlay (overlay-buffer drover-schedule--preview-overlay))
        (setq drover-schedule--preview-overlay (make-overlay (point-min) (minibuffer-prompt-end))))
      (overlay-put drover-schedule--preview-overlay 'after-string
                   (concat (propertize "[" 'face 'minibuffer-prompt) text
                           (propertize "] " 'face 'minibuffer-prompt))))))

(defun drover-schedule--candidates (turn)
  "Return the times offered, the end of the running turn first with TURN."
  (append (and turn '("when turn ends"))
          drover-schedule-candidates
          (mapcar (lambda (entry)
                    (concat (if (plist-get (cdr entry) :repeat) "on each " "after ")
                            (plist-get (cdr entry) :label)))
                  (drover-schedule--event-list))))

(defun drover-schedule-read-when (&optional turn)
  "Read when to send a prompt; return (WHEN INPUT READ-AT ARGUMENT).
WHEN is `turn-end', an event of `drover-schedule-define-trigger' or a
future time, INPUT the text it was read from and READ-AT the time it
was read at.  ARGUMENT is what the event concerns, read then by its
:read, for an event taking one, else nil.  TURN non-nil offers \"when
turn ends\" first, for a session whose turn runs.  What the input
resolves to shows as it is typed; RET takes the input as typed, never a
candidate it completes to.  Input that is not a time, or a time past,
is refused and read again."
  (let* ((candidates (drover-schedule--candidates turn))
         (drover-schedule--turn turn)
         (drover-schedule--default (car candidates))
         (table (lambda (string predicate action)
                  (if (eq action 'metadata)
                      '(metadata (category . drover-schedule-time)
                                 (annotation-function . drover-schedule--annotate)
                                 (display-sort-function . identity)
                                 (cycle-sort-function . identity))
                    (complete-with-action action candidates string predicate))))
         (problem nil)
         (result nil))
    (while (not result)
      (let* ((input (string-trim
                     (minibuffer-with-setup-hook
                         (lambda ()
                           ;; RET sends what was typed; a candidate is taken by moving onto it.
                           (setq-local vertico-preselect 'prompt)
                           (add-hook 'post-command-hook #'drover-schedule--preview nil t)
                           ;; The minibuffer is reused: the overlay must not outlive this read.
                           (add-hook 'minibuffer-exit-hook
                                     (lambda () (when drover-schedule--preview-overlay
                                                  (delete-overlay drover-schedule--preview-overlay)))
                                     nil t)
                           (drover-schedule--preview))
                       (completing-read (if problem (format "Send when (%s): " problem) "Send when: ")
                                        table nil nil nil 'drover-schedule--history
                                        drover-schedule--default))))
             (input (if (string-empty-p input) drover-schedule--default input))
             (now (current-time))
             (when (drover-schedule--resolve input now)))
        (cond
         ((null when)
          (setq problem (if (equal (drover-schedule--normalize input) "when turn ends")
                            "no turn is running"
                          (drover-schedule--unreadable input))))
         ((drover-schedule--past-p when now)
          (setq problem (format "%s is past" (drover-schedule-describe when now))))
         (t (setq result (list when input now (drover-schedule--read-argument when)))))))
    result))

(defun drover-schedule--read-argument (when)
  "Return what the event WHEN concerns, read by its :read, or nil.
Nil for a time, the end of a turn, or an event taking no argument;
signal a `user-error' when what is read is empty."
  (when-let* (((and (symbolp when) (not (eq when 'turn-end))))
              (read (drover-schedule--event-get when :read))
              ((functionp read)))
    (let ((argument (funcall read)))
      (unless (and (stringp argument) (not (string-blank-p argument)))
        (user-error "The %s needs what it concerns" (drover-schedule--event-label when)))
      argument)))

;;;; Scheduling

(defun drover-schedule-read-prompt (&optional default)
  "Read the prompt to schedule, nothing being written where it was asked for.
DEFAULT, a string or nil, is what an empty prompt stands for, shown
in the question."
  (let ((text (read-string (if default
                               (format "Prompt to send (empty for %S): "
                                       (drover-bound-line (drover-schedule--prompt-line default) 60))
                             "Prompt to send: "))))
    (cond ((not (string-blank-p text)) (string-trim text))
          (default default)
          (t (user-error "Prompt is empty")))))

(defun drover-schedule-target (&optional buffer)
  "Return where a prompt scheduled from BUFFER goes, the current buffer by default.
BUFFER is the buffer of a session, in any front end.  The value is a
plist: :link, an agent-session link to its conversation (see
`drover-links'); :backend, the front end showing it, which delivers
the prompt; :directory, BUFFER's; :title, BUFFER's name.  Signal a
`user-error' when BUFFER shows no session, or one whose conversation's
identifier is not known yet."
  (with-current-buffer (or buffer (current-buffer))
    (let ((session (drover-session-at-point t)))
      (unless (and session (not (drover-session-list-p))
                   (eq (drover-session-buffer session) (current-buffer)))
        (user-error "Run this command in the buffer of an agent session"))
      (let ((conversation (or (drover-links-conversation session)
                              (user-error "%s does not know its conversation's identifier yet"
                                          (drover-session-display-title session)))))
        (list :link (drover-links-link conversation)
              :backend (drover-session-backend session)
              :directory default-directory
              :title (buffer-name))))))

(defmacro drover-schedule--reading-for (target &rest body)
  "Run BODY, which reads when a prompt goes to TARGET, and schedules it.
For a TARGET of another host, the events offered and read are that
host's (see `drover-schedule--events-of')."
  (declare (indent 1) (debug t))
  `(let ((drover-schedule--events (drover-schedule--events-of ,target)))
     ,@body))

(defun drover-schedule--events-of (target)
  "Return the events reading when a prompt goes to TARGET offers, or nil.
Nil for a session of this host, whose events are this host's; for one
of another host, as `drover-schedule--events' holds them: the events
that host tells (see `drover-remote-schedule-events'), then this host's
taking an argument, which a host does not tell its peers, read here and
named to that host, which refuses one it does not define."
  (when-let* ((host (plist-get target :host)))
    (require 'drover-remote-schedule)
    (let ((told (drover-remote-schedule-events host)))
      (cons host (append told (seq-filter (lambda (entry)
                                            (and (plist-get (cdr entry) :read) (not (assq (car entry) told))))
                                          drover-schedule--triggers))))))

(defun drover-schedule--schedule-for (target turn &optional text)
  "Schedule TEXT for TARGET, when read; return the prompt scheduled.
TURN non-nil offers the end of the running turn first.  Without TEXT,
the prompt is read once the time is, an empty one standing for the
event's own (see `drover-schedule-default-prompt')."
  (drover-schedule--reading-for target
    (let ((chosen (drover-schedule-read-when turn)))
      (drover-schedule-enqueue target chosen
                               (or text (drover-schedule-read-prompt (drover-schedule-default-prompt chosen)))))))

(defun drover-schedule--from-session ()
  "Schedule a prompt, read, for the session of the current buffer.
While its turn runs, its end is offered first.  A buffer showing a
session of another host schedules there."
  (let ((session (drover-session-at-point t)))
    (drover-schedule--schedule-for (drover-schedule-buffer-target)
                                   (and session (drover-session-turn-open-p session) t))))

(defun drover-schedule-buffer-target (&optional buffer)
  "Return where a prompt scheduled from BUFFER goes, the current buffer by default.
As `drover-schedule-target' returns it for a session of this host; a
buffer showing a session of another host, such as a mirror of its
terminal or its OpenCode session relayed here, schedules there (see
`drover-schedule-session-target')."
  (with-current-buffer (or buffer (current-buffer))
    (let ((session (drover-session-at-point t)))
      (if (and session (drover-session-host session) (not (drover-session-list-p)))
          (drover-schedule-session-target session)
        (drover-schedule-target)))))

(defun drover-schedule-with-events-of (target function)
  "Call FUNCTION, which reads when a prompt goes to TARGET, and schedules it.
For a front end's own command scheduling its input: for a TARGET of
another host, the events read and offered are that host's, as for
drover's own commands (see `drover-schedule-enqueue').  Return what
FUNCTION returns."
  (drover-schedule--reading-for target
    (funcall function)))

(defun drover-schedule-session-target (session)
  "Return where a prompt scheduled for SESSION goes, as `drover-schedule-target'.
SESSION's live buffer tells, when it has one; otherwise its record, for
a session archived, which delivery restores, through a backend taking
prompts.  For a session of another host, whose host keeps its prompts,
a plist of :host, :session and :title (see
`drover-remote-schedule-target').  Signal a `user-error' for one no
front end here takes prompts for, one whose host cannot schedule it
now, or one whose conversation's identifier is not known yet."
  (let ((buffer (drover-session-buffer session))
        (title (drover-session-display-title session)))
    (cond
     ((drover-session-host session)
      (require 'drover-remote-schedule)
      (drover-remote-schedule-target session))
     ((buffer-live-p buffer) (drover-schedule-target buffer))
     ((not (drover-supports-p session :submit))
      (user-error "%s has no front end here taking prompts: open it first" title))
     (t
      (let ((conversation (or (drover-links-conversation session)
                              (user-error "%s does not know its conversation's identifier yet" title)))
            (directory (or (drover-session-directory session)
                           (user-error "%s tells no directory" title))))
        (list :link (drover-links-link conversation)
              :backend (drover-session-backend session)
              :directory (file-name-as-directory (expand-file-name directory))
              :title (drover-bound-line (format "%s" title))))))))

(defun drover-schedule--from-prompt ()
  "Schedule drover's prompt for an existing session.
The session is chosen first, then the time, which offers the end of
the session's turn while one runs, whatever its front end.  Its text,
or its active region, goes with the agent, model and effort chosen in
it, and leaves the prompt as a send does, its lines /handoff replaced
as a send replaces them (see `drover-handoff-expand-sent'); an empty
prompt is read instead.  The sessions it quotes are asked about as a
send asks, and those the user said yes for are told where their pieces
went once the prompt went (see `drover-handoff-scheduled-sources').  A
prompt with attachments is refused: the
queue keeps text.  A session of another host has its host keep the
prompt, the prompt left only once that host took it (see
`drover-schedule-enqueue')."
  (let* ((prompt (current-buffer))
         (content (drover-prompt-content prompt))
         ;; The queue keeps text, which a label alone is.
         (_ (when (plist-get content :attachments)
              (user-error "A prompt with attachments cannot be scheduled: send it, or delete their labels")))
         (session (drover-prompt-read-target "Schedule for session: " :existing-only t :options-menu t))
         (_ (unless (or (drover-session-buffer session) (drover-session-host session))
              (user-error "%s has no live buffer" (drover-session-display-title session))))
         (target (drover-schedule-session-target session))
         (options (drover-prompt-explicit-options prompt))
         ;; Asked as a send asks, told once it went.
         (sources (and content
                       (drover-handoff-scheduled-sources
                        (drover-prompt--handed content session
                                               (drover-bound-line (format "%s" (drover-session-display-title session))
                                                                  60)))))
         (scheduled nil))
    (drover-prompt-options-for session options t)
    (setq scheduled
          (drover-schedule--schedule-for
           (append target (list :options (and (seq-some (lambda (key) (plist-get options key))
                                                        '(:agent :model :provider :variant))
                                              options))
                   (and sources (not (plist-get target :host)) (list :handoff sources)))
           (and (drover-session-turn-open-p session) t)
           ;; Its lines /handoff, as a send replaces them.
           (and content (drover-handoff-expand-sent (plist-get content :text)))))
    (when (and sources (plist-get target :host))
      (drover-handoff-scheduled-there scheduled sources session))
    ;; A blank region read instead leaves the rest of the prompt alone.
    (when (or content (string-blank-p (with-current-buffer prompt (buffer-string))))
      (drover-prompt-consume content prompt))))

;;;###autoload
(defun drover-schedule-prompt ()
  "Schedule the prompt being written for a later turn of its session.
In drover's prompt, the prompt's text, or its region, goes to an
existing session the picker chooses, with the agent, model and effort
chosen in the prompt, and leaves the prompt as a send does; a buffer
defining its own prompt action `schedule', as OpenCode's do, schedules
its input that way; in another session's buffer, the prompt is read.
When it goes is read then (see `drover-schedule-read-when')."
  (interactive)
  (drover-schedule--start)
  (let ((action (alist-get 'schedule drover-prompt-actions)))
    (cond
     ((bound-and-true-p drover-prompt-mode) (drover-schedule--from-prompt))
     ((and action (not (eq action 'drover-schedule-prompt)) (commandp action))
      (call-interactively action))
     (t (drover-schedule--from-session)))))

;;;; Scheduling for callers nobody watches

(defun drover-schedule-when (text &optional now)
  "Return when TEXT asks a prompt to go, as `drover-schedule-read-when' does.
That is (WHEN TEXT NOW nil), read at NOW, by default the current time,
without asking: WHEN is `turn-end' for \"when turn ends\", an event, a
recurrence or a future time (see `drover-schedule-parse-time').  TEXT
may be a time itself, a number or a Lisp timestamp, such as one read
from ISO 8601.  Signal a `user-error' telling why TEXT reads as none of
them, or is past."
  (let* ((now (or now (current-time)))
         (time (and (or (numberp text) (consp text)) text))
         (input (cond (time (format-time-string "%FT%T%z" time))
                      ((stringp text) (string-trim text))
                      (t "")))
         (when (cond (time time)
                     ((equal (drover-schedule--normalize input) "when turn ends") 'turn-end)
                     (t (drover-schedule-parse-time input now)))))
    (cond
     ((string-empty-p input) (user-error "No time given"))
     ((null when) (user-error "%s" (drover-schedule--unreadable input)))
     ((drover-schedule--past-p when now)
      (user-error "%s is past" (drover-schedule-describe when now)))
     (t (list when input now nil)))))

(defun drover-schedule-session-named (name)
  "Return the session of this host NAME names, for a caller with no buffer.
NAME is an agent-session link to its conversation, such as
agent-session:opencode/ses_123, or its key, BACKEND/ID.  A conversation
two front ends show is the one taking prompts, a live buffer first.
Signal a `user-error' when no session here is named so."
  (drover-start)
  (let ((prefix (concat drover-links-type ":")))
    (or (cond
         ((not (and (stringp name) (length< name 512))) nil)
         ((string-prefix-p prefix name)
          (map-let (:engine :id :host) (drover-links-parse (string-remove-prefix prefix name))
            (when (and host (not (drover-host-local-p host)))
              (user-error "%s runs on %s: schedule its prompts there" name host))
            (let ((sessions (seq-filter (lambda (session)
                                          (and (null (drover-session-host session))
                                               (equal (drover-session-engine-key session) (cons engine id))))
                                        (drover-schedule--sessions))))
              (or (seq-find (lambda (session) (buffer-live-p (drover-session-buffer session))) sessions)
                  (seq-find (lambda (session) (drover-supports-p session :submit)) sessions)
                  (car sessions)))))
         ((string-match "\\`\\([^/]+\\)/\\(.+\\)\\'" name)
          (let ((backend (intern-soft (match-string 1 name)))
                (id (match-string 2 name)))
            (and backend (memq backend (drover-backends))
                 (not (drover-backend-property backend :remote))
                 (or (drover-find backend id)
                     (seq-find (lambda (session) (and (eq (drover-session-backend session) backend)
                                                      (equal (drover-session-id session) id)))
                               (drover-schedule--sessions)))))))
        (user-error "No session here is named %s" (drover-bound-line (format "%s" name) 200)))))

(defun drover-schedule-for-session (session text prompt &optional properties argument)
  "Schedule PROMPT for SESSION when TEXT tells, asking nobody; return the prompt.
TEXT is read as `drover-schedule-when' reads it.  PROPERTIES is a plist
the prompt keeps, such as :hidden t, delivering it out of every window,
and :by, naming who scheduled it.  ARGUMENT is what an event taking one
concerns.  Nothing shows a window, and a question signals.  Signal a
`user-error' when TEXT reads as no time, or SESSION takes no prompt
here."
  (unless (and (stringp prompt) (not (string-blank-p prompt)))
    (user-error "The prompt is empty"))
  (drover-quietly
    (drover-schedule--start)
    (let ((chosen (drover-schedule-when text))
          (target (append (drover-schedule-session-target session) properties)))
      (drover-schedule-enqueue target (append (seq-take chosen 3) (list argument)) prompt))))

(defun drover-schedule-trigger-named (name)
  "Return the event NAME names, a symbol, or nil.
Nil unless the event is defined, or a prompt waits for it."
  (and (stringp name)
       (or (car (seq-find (lambda (entry) (equal (symbol-name (car entry)) name)) drover-schedule--triggers))
           (seq-some (lambda (job)
                       (let ((trigger (plist-get job :trigger)))
                         (and trigger (symbolp trigger) (equal (symbol-name trigger) name) trigger)))
                     (drover-schedule--jobs)))))

(defun drover-schedule-fire-event (trigger &optional cancelled text argument)
  "Release the prompts waiting for the event TRIGGER, a symbol, which happened.
As `drover-schedule-fire' does for each key they wait for, with
CANCELLED and TEXT; ARGUMENT, when non-nil, releases only the prompts
waiting for the event on it.  For callers knowing the event by its name
rather than the key its request returned.  An event shared between
hosts is told once to the hosts whose prompts wait for it.  Return how
many prompts were released, those of other hosts waiting for it here
counted."
  (drover-schedule-load)
  (let* ((keys (delete-dups
                (append (seq-keep (lambda (job)
                                    (and (drover-schedule--waiting-p job)
                                         (eq (plist-get job :trigger) trigger)
                                         (or (null argument) (equal (plist-get job :argument) argument))
                                         (plist-get job :after)))
                                  (drover-schedule--jobs))
                        (seq-filter (lambda (key)
                                      (pcase-let ((`(,held-trigger ,held-argument) (gethash key drover-schedule--held)))
                                        (and (eq held-trigger trigger)
                                             (or (null argument) (equal held-argument argument)))))
                                    (hash-table-keys drover-schedule--held)))))
         (count (let ((drover-schedule--relayed t))
                  (apply #'+ (mapcar (lambda (key) (drover-schedule-fire key cancelled text)) keys)))))
    (drover-schedule--relay trigger argument cancelled text)
    count))

(defun drover-schedule-fire-relayed (trigger &optional cancelled text argument)
  "Release the prompts waiting for TRIGGER, an event another host told of.
As `drover-schedule-fire-event' does with CANCELLED, TEXT and ARGUMENT,
the event going no further: the other hosts are not told of it from
here.  Return how many prompts were released."
  (let ((drover-schedule--relayed t))
    (drover-schedule-fire-event trigger cancelled text argument)))

;;;; Offering to wait for what a prompt names

(defconst drover-schedule--offers-version 1
  "Version of the file of offers made.")

(defconst drover-schedule-offers-limit 2000
  "Offers the file of offers keeps, the newest.")

(defvar drover-schedule--offers nil
  "Offers made, each (LINK TRIGGER ARGUMENT TIME), the newest first.
LINK names the conversation, TRIGGER the event and ARGUMENT what it
concerns, offered at TIME, whatever the answer.")

(defvar drover-schedule--offers-file nil
  "The file `drover-schedule--offers' was read from, or nil before.")

(defun drover-schedule-offers-file ()
  "Return the file keeping the offers made."
  (expand-file-name "schedule-offers.eld" drover-state-directory))

(defun drover-schedule--offer-valid-p (offer)
  "Return non-nil when OFFER is an offer as the file of offers holds them."
  (and (proper-list-p offer) (length= offer 4)
       (stringp (nth 0 offer)) (nth 1 offer) (symbolp (nth 1 offer))
       (stringp (nth 2 offer)) (numberp (nth 3 offer))))

(defun drover-schedule--offers ()
  "Return the offers made, read once from their file.
A file that does not read is told of, and offers start afresh."
  (let ((file (drover-schedule-offers-file)))
    (unless (equal file drover-schedule--offers-file)
      (setq drover-schedule--offers
            (condition-case err
                (seq-filter #'drover-schedule--offer-valid-p
                            (drover-read-data file drover-schedule--offers-version :offers))
              (error (drover-warn "Offers to wait for events read anew: %s: %s"
                                  (abbreviate-file-name file) (drover-error-message err))
                     nil))
            drover-schedule--offers-file file))
    drover-schedule--offers))

(defun drover-schedule--offered-p (link trigger argument)
  "Return non-nil when waiting for TRIGGER on ARGUMENT was offered for LINK."
  (seq-some (lambda (offer)
              (and (equal (nth 0 offer) link) (eq (nth 1 offer) trigger) (equal (nth 2 offer) argument)))
            (drover-schedule--offers)))

(defun drover-schedule--note-offer (link trigger argument)
  "Note that waiting for TRIGGER on ARGUMENT was offered for LINK, and save it."
  (setq drover-schedule--offers
        (seq-take (cons (list link trigger argument (float-time)) (drover-schedule--offers))
                  drover-schedule-offers-limit))
  (drover-write-data (drover-schedule-offers-file) "Offers to wait for events"
                     drover-schedule--offers-version :offers drover-schedule--offers))

(defun drover-schedule--recognized (trigger text)
  "Return the arguments of event TRIGGER that TEXT names, without repeats."
  (let ((recognize (drover-schedule--trigger-get trigger :recognize)))
    (when (functionp recognize)
      (seq-uniq (seq-filter (lambda (argument) (and (stringp argument) (not (string-blank-p argument))))
                            (funcall recognize text))))))

(defun drover-schedule--earlier-text (buffer start text)
  "Return what BUFFER held before TEXT, sent from or to it, began at START.
Without START, before the last place TEXT's first line shows, else the
whole buffer; nil without a live BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (without-restriction
        (let* ((line (string-trim (car (split-string text "\n" t "[ \t]+"))))
               (probe (string-limit line 80))
               (end (cond ((and (natnump start) (<= start (point-max))) start)
                          ((and (not (string-empty-p probe))
                                (save-excursion (goto-char (point-max))
                                                (search-backward probe nil t))))
                          (t (point-max)))))
          (buffer-substring-no-properties (point-min) end))))))

(defun drover-schedule--watching-p (session link trigger argument)
  "Return non-nil when a prompt of SESSION waits for TRIGGER on ARGUMENT.
LINK is SESSION's conversation's.  A session of another host waits as
its host told (see `drover-schedule-views')."
  (if (drover-session-host session)
      (seq-some (lambda (view)
                  (and (equal (plist-get view :key) (drover-session-key session))
                       (equal (plist-get view :trigger) (symbol-name trigger))
                       (equal (plist-get view :value) argument)
                       (memq (drover-schedule-view-kind view) '(event watch))))
                (drover-schedule--peer-views))
    (seq-some (lambda (job)
                (and (equal (plist-get job :link) link) (eq (plist-get job :trigger) trigger)
                     (equal (plist-get job :argument) argument) (drover-schedule--waiting-p job)))
              (drover-schedule--jobs))))

(defun drover-schedule--offer-candidates (session text buffer start)
  "Return the events TEXT, sent to SESSION, names, as (TRIGGER . ARGUMENT).
Those to offer waiting for: for a SESSION known, those it waits for
already, was offered, is told of otherwise (:followed), or mentioned in
BUFFER before START are left out (see `drover-schedule--earlier-text').
A session of another host is offered the events this host recognizes,
which its host waits for when it defines them too, as its host told
what it waits for already."
  (let ((found (mapcan (lambda (entry)
                         (mapcar (lambda (argument) (cons (car entry) argument))
                                 (drover-schedule--recognized (car entry) text)))
                       drover-schedule--triggers)))
    (if (or (null found) (null session))
        found
      (when-let* ((conversation (drover-links-conversation session))
                  (link (drover-links-link conversation)))
        (drover-schedule-load)
        (let ((earlier (make-hash-table :test #'eq))
              (buffer (or buffer (drover-session-buffer session))))
          (seq-filter
           (pcase-lambda (`(,trigger . ,argument))
             (and (not (drover-schedule--watching-p session link trigger argument))
                  (not (drover-schedule--offered-p link trigger argument))
                  (not (when-let* ((followed (drover-schedule--trigger-get trigger :followed))
                                   ((functionp followed)))
                         (funcall followed session argument)))
                  (not (member argument
                               (with-memoization (gethash trigger earlier)
                                 (when-let* ((before (drover-schedule--earlier-text buffer start text)))
                                   (drover-schedule--recognized trigger before)))))))
           found))))))

(defun drover-schedule--offer-question (title trigger argument)
  "Ask whether to have the session TITLE told of event TRIGGER on ARGUMENT."
  (y-or-n-p (format "Tell %s %s%s? "
                    (drover-bound-line (format "%s" title) 60)
                    (if (drover-schedule--trigger-get trigger :repeat) "of each " "after the next ")
                    (concat (drover-schedule--trigger-label trigger)
                            (when-let* ((described (drover-schedule--describe-argument trigger argument)))
                              (concat ": " described))))))

(defun drover-schedule--accept (session trigger argument &optional then)
  "Have SESSION wait for event TRIGGER on ARGUMENT, with the event's prompt.
A session of another host waits there, its host keeping the prompt:
waited for, unless THEN, called once that host answered (see
`drover-schedule--enqueue-there')."
  (let ((target (drover-schedule-session-target session))
        (chosen (list trigger "offered as a prompt named it" nil argument))
        (prompt (or (drover-schedule--trigger-prompt trigger argument)
                    (format "The %s you were told of happened: %s"
                            (drover-schedule--trigger-label trigger) argument))))
    (if (and then (plist-get target :host))
        (drover-schedule--enqueue-there target chosen prompt then)
      (drover-schedule-enqueue target chosen prompt))))

(defconst drover-schedule--accept-wait 120
  "Seconds a session a prompt started may take to tell its conversation.")

(defun drover-schedule--accept-started (session accepted &optional deadline)
  "Have SESSION, which a prompt started, wait for the events ACCEPTED.
ACCEPTED are (TRIGGER . ARGUMENT).  A session not knowing its
conversation yet is looked at again every two seconds, until DEADLINE,
by default `drover-schedule--accept-wait' seconds from now."
  (let* ((deadline (or deadline (+ (float-time) drover-schedule--accept-wait)))
         (record (or (drover-find (drover-session-backend session) (drover-session-id session)) session)))
    (cond
     ((drover-links-conversation record)
      (pcase-dolist (`(,trigger . ,argument) accepted)
        (drover-with-reporting "scheduled prompt offered"
          ;; Out of the command: another host's answer is not waited for.
          (drover-schedule--accept record trigger argument
                                   (lambda (_view error)
                                     (when error
                                       (drover-warn "%s does not wait for the %s: %s"
                                                    (drover-session-display-title record)
                                                    (drover-schedule--trigger-label trigger) error))))
          (drover-schedule--note-offer (drover-links-link (drover-links-conversation record))
                                       trigger argument))))
     ((< (float-time) deadline)
      (run-at-time 2 nil (lambda ()
                           (drover-with-reporting "scheduled prompt offered"
                             (drover-schedule--accept-started record accepted deadline)))))
     (t (drover-warn "%s told no conversation: wait for its events from the list of scheduled prompts (+)"
                     (drover-session-display-title record))))))

(defun drover-schedule-offer (session text &optional buffer start)
  "Offer to have SESSION told of the events TEXT, sent to it, names.
TEXT is a prompt the user sends; for `drover-sent-text-functions', in
the command sending it.  An event
whose :recognize finds arguments in TEXT is offered for each, once per
conversation, unless SESSION waits for it already, is told of it
otherwise (:followed), or BUFFER mentioned it before START (see
`drover-schedule-define-trigger').  A yes schedules the event's
:prompt, a watch for an event that repeats.  For SESSION nil, one TEXT
starts, the question is asked now, and the function returned schedules
what was accepted once the session started."
  (when-let* ((candidates (drover-schedule--offer-candidates session text buffer start)))
    (if session
        (pcase-dolist (`(,trigger . ,argument) candidates)
          (let ((link (drover-links-link (drover-links-conversation session)))
                (yes (drover-schedule--offer-question (drover-session-display-title session) trigger argument)))
            (drover-schedule--note-offer link trigger argument)
            (when yes
              (drover-schedule--accept session trigger argument))))
      (let ((accepted (seq-filter (pcase-lambda (`(,trigger . ,argument))
                                    (drover-schedule--offer-question "the new session" trigger argument))
                                  candidates)))
        (when accepted
          (lambda (started)
            (drover-schedule--accept-started started accepted)))))))

(add-hook 'drover-sent-text-functions #'drover-schedule-offer)

;;;; Delivering

(defun drover-schedule-graphic-terminal ()
  "Return a graphical terminal of this Emacs, the selected frame's first, or nil.
Nil when no terminal is graphical, as on a daemon whose clients, if
any, run in text terminals."
  (if (display-graphic-p)
      (frame-terminal)
    (seq-find #'display-graphic-p (terminal-list))))

(defun drover-schedule-display-frame (buffer title)
  "Return the window of a new frame showing the session of a scheduled prompt.
The frame is named after TITLE, and shows BUFFER when non-nil.  It is
made on a graphical terminal, the selected frame's when it is one;
when no terminal is graphical, no frame is made, and the symbol
`hidden' returned, for the prompt to be delivered out of every window."
  (if-let* ((terminal (drover-schedule-graphic-terminal)))
      (let ((frame (make-frame `((name . ,(format "Scheduled: %s" (drover-bound-line title)))
                                 ,@(unless (eq terminal (frame-terminal)) `((terminal . ,terminal)))))))
        (when buffer
          (set-window-buffer (frame-selected-window frame) buffer))
        (make-frame-visible frame)
        (frame-selected-window frame))
    'hidden))

(defun drover-schedule-display-default (buffer title)
  "Show the session of a scheduled prompt, or have it delivered hidden.
The default `drover-schedule-display-function': a new frame showing
BUFFER, named after TITLE, when a terminal of this Emacs is graphical
\(see `drover-schedule-display-frame'), else the symbol `hidden', such
as on a daemon of a host nobody sits at."
  (if (drover-schedule-graphic-terminal)
      (drover-schedule-display-frame buffer title)
    'hidden))

(defun drover-schedule--current-run-p (job run)
  "Return non-nil when RUN is the delivery of JOB in progress."
  (eq run (gethash (plist-get job :id) (drover-schedule--active))))

(defun drover-schedule--buffer (job)
  "Return the live buffer of JOB's backend showing its conversation, or nil.
Found by the conversation and backend, never by directory; its process
must run."
  (let ((key (drover-schedule--key job))
        (backend (plist-get job :backend)))
    (seq-some (lambda (session)
                (when-let* (((eq (drover-session-backend session) backend))
                            ((equal (drover-session-engine-key session) key))
                            (buffer (drover-session-buffer session))
                            ((process-live-p (get-buffer-process buffer))))
                  buffer))
              (drover-schedule--sessions))))

(defun drover-schedule--restore (job &optional session)
  "Restore the conversation of JOB from drover's own archive, if it is there.
SESSION is the session JOB's buffer shows, once the conversation was
resumed: signal a `user-error' when it cannot be restored (see
`drover-unarchive-to-send'), so that nothing is sent.  Without SESSION,
before the conversation is resumed, it is restored when a backend
follows it, keeping a buffer archiving was to close; one no backend
follows yet is left archived, for the resumed session to be restored."
  (if session
      (drover-unarchive-to-send session)
    (when-let* ((archived (drover-archived-conversation (drover-schedule--key job))))
      (condition-case nil
          (drover-unarchive-to-send archived)
        (user-error nil)))))

(defun drover-schedule--blocker (job buffer)
  "Say why BUFFER cannot take JOB's prompt now, or nil.
Another session shows in it, or none yet; its process does not run; its
user has a request to answer; or its backend tells why it would touch a
draft (its :blocker)."
  (let ((session (drover-buffer-session buffer)))
    (cond
     ((not (and session (equal (drover-session-engine-key session) (drover-schedule--key job))))
      (drover-schedule--shown-line session))
     ((not (process-live-p (get-buffer-process buffer))) "its process is not running")
     ((drover-schedule--asking-line session))
     ((functionp (drover-backend-property session :blocker))
      (funcall (drover-backend-property session :blocker) session)))))

(defun drover-schedule--shown-line (session)
  "Say that a buffer shows SESSION, nil for none, where a prompt's was awaited."
  (cond ((null session) "its buffer shows no session yet")
        ((not (drover-session-engine-id session))
         "its buffer shows a session whose conversation is not known yet")
        (t (format "its buffer shows another session, %s (%s/%s)"
                   (drover-bound-line (format "%s" (drover-session-display-title session)) 60)
                   (drover-session-engine session) (drover-session-engine-id session)))))

(defun drover-schedule--asking-line (session)
  "Say that SESSION waits for its user to answer, or nil when it does not."
  (when (drover-pending-p session)
    (let ((requests (drover-session-requests session)))
      (format "its session waits for your answer to %s"
              (cond ((cdr requests) (format "%d requests" (length requests)))
                    ((null requests) "a request")
                    ((eq (plist-get (car requests) :kind) 'permission) "a permission request")
                    (t "a question"))))))

(defun drover-schedule--there (job)
  "Return the session of another host JOB goes to, once that host takes prompts.
Nil while it is not connected, or the session takes none."
  (let ((key (drover-schedule--key job)))
    (seq-find (lambda (session)
                (and (equal (drover-session-engine-key session) key)
                     (not (drover-session-stale session))
                     (drover-supports-p session :submit)))
              (drover-schedule--sessions))))

(defun drover-schedule--away-line (job)
  "Say why the session of another host JOB goes to takes no prompt now."
  (let ((session (drover-schedule--session-of job (drover-schedule--sessions)))
        (label (drover-host-label (drover-schedule--host job))))
    (or (and session (drover-unsupported-reason session :submit))
        (if (and session (not (drover-session-stale session)))
            (format "%s takes no prompt for its session" label)
          (format "%s is not connected, or does not list its session" label)))))

(defun drover-schedule--obstacle (job run)
  "Say why the session JOB goes to in RUN cannot take its prompt now, or nil."
  (if (plist-get run :there)
      (if-let* ((session (drover-schedule--there job)))
          (drover-schedule--asking-line session)
        (drover-schedule--away-line job))
    (let ((buffer (plist-get run :buffer)))
      (if (buffer-live-p buffer)
          (drover-schedule--blocker job buffer)
        "its buffer was closed"))))

;;;;; What becomes of a prompt

;; A delivery goes by steps, each from the timer of its run: finding the
;; buffer of the conversation, opening one, handing the prompt over,
;; looking for it in the conversation.  What a step comes to, its
;; outcome, is decided on in one place, `drover-schedule--settle',
;; whether the prompt goes to a session here or on another host, and
;; whoever scheduled it.

(defun drover-schedule--settle (job run outcome &optional detail)
  "Decide what becomes of JOB after OUTCOME, what a step of its RUN came to.
DETAIL is a line telling why, but as said.  OUTCOME is one of:

 `sent'        The front end took the prompt.  It is sent.
 `received'    Its conversation holds it, since DETAIL, a time or nil.
               It is sent.
 `refused'     The front end, its engine or its host does not take it,
               which does not pass by itself.  It failed.
 `gone'        Its conversation no longer exists.  It failed, or, when
               it may have gone, is interrupted.
 `untold'      It may have gone, and nothing can ever tell.  It is
               interrupted.
 `blocked'     Its session cannot take it now.  It waits, however long,
               and is looked at again.
 `unsent'      It did not go, for a cause that may pass.  It is tried
               again, later each time.
 `unknown'     It may have gone.  It is looked for in its conversation.
 `unreadable'  Its conversation cannot be read now.  It is looked for
               again, later each time, and never sent meanwhile.
 `absent'      Its conversation, read from DETAIL, a time, on, does not
               hold it.  It goes again.

A RUN finished or cancelled already is left alone."
  (when (drover-schedule--current-run-p job run)
    (let ((uncertain (plist-get job :uncertain))
          (line (if (and (stringp detail) (not (string-blank-p detail))) detail "no reason told")))
      (when (memq outcome '(blocked unsent unknown unreadable))
        (plist-put run :stuck (and (drover-schedule--stuck-p job run outcome)
                                   (or (plist-get run :stuck) (cons (float-time) 0)))))
      (pcase-exhaustive outcome
        ('sent (drover-schedule--finish job run 'sent))
        ('received (drover-schedule--finish job run 'sent nil detail))
        ('refused (drover-schedule--finish job run 'failed line))
        ('gone
         (if uncertain
             (drover-schedule--finish job run 'interrupted
                                      "Its conversation no longer exists, so nothing tells whether it went")
           (drover-schedule--finish job run 'failed "Its conversation no longer exists")))
        ;; Read only to learn whether the conversation is gone, a prompt that did not go is tried again.
        ((and (or 'untold 'unreadable 'absent) (guard (not uncertain)))
         (drover-schedule--later job run 0))
        ('untold (drover-schedule--finish job run 'interrupted line))
        ('blocked (drover-schedule--wait job run line (drover-schedule--pace run)))
        ('unsent
         (plist-put run :opening nil)
         (plist-put run :doubt t)
         ;; What arrives before the next try is not this prompt.
         (plist-put job :run-at nil)
         (drover-schedule--wait job run line (drover-schedule--backoff run t)))
        ('unknown
         (if (not (drover-schedule--reader job))
             (drover-schedule--finish job run 'interrupted line)
           (plist-put job :uncertain (float-time))
           (drover-schedule--backoff run t)
           (drover-schedule--wait job run (format "it may have gone, and is looked for in its conversation: %s" line)
                                  2)))
        ('unreadable
         (drover-schedule--wait job run (format "it may have gone, and its conversation cannot be read: %s" line)
                                (drover-schedule--backoff run t)))
        ('absent
         (let ((settled (+ uncertain drover-schedule--settle-seconds)))
           (if (< detail settled)
               (drover-schedule--later job run (max 0.5 (- settled (float-time))))
             (plist-put job :uncertain nil)
             (drover-schedule--wait job run "it did not go, and goes again"
                                    (drover-schedule--backoff run)))))))))

(defun drover-schedule--stuck-p (job run outcome)
  "Return non-nil when OUTCOME, that of a step of JOB's RUN, may never pass.
It does, in time, while JOB waits for its user, to answer a question or
to send a draft, or for another host to connect."
  (if (plist-get run :there)
      (and (not (eq outcome 'blocked)) (drover-schedule--there job) t)
    (not (and (eq outcome 'blocked)
              (when-let* ((buffer (plist-get run :buffer))
                          (session (drover-buffer-session buffer)))
                (and (equal (drover-session-engine-key session) (drover-schedule--key job))
                     (process-live-p (get-buffer-process buffer))))))))

(defun drover-schedule-stuck (job)
  "Return since when JOB, being delivered, is stuck, or nil when it is not.
A cons: that time, and the seconds tried since, those the machine slept
not counted.  JOB is stuck while it is tried again and again, or waits
for something other than its user or a host to connect, as for a
terminal that shows another session: its :error tells which."
  (and (memq (plist-get job :status) '(opening waiting sending))
       (plist-get (gethash (plist-get job :id) (drover-schedule--active)) :stuck)))

(defun drover-schedule--backoff (run &optional failed)
  "Return in how many seconds RUN is to try again, more after each failure.
FAILED counts one more.  At most `drover-schedule-retry-seconds'."
  (when failed
    (plist-put run :tries (1+ (or (plist-get run :tries) 0))))
  (min drover-schedule-retry-seconds (expt 2 (min 20 (or (plist-get run :tries) 0)))))

(defun drover-schedule--pace (run)
  "Return in how many seconds RUN is to look again, more after each look.
At most `drover-schedule--look-seconds'."
  (let ((looks (or (plist-get run :looks) 0)))
    (plist-put run :looks (1+ looks))
    (min drover-schedule--look-seconds (* 0.5 (expt 1.3 (min 40 looks))))))

(defun drover-schedule--later (job run seconds)
  "Take the next step of JOB's RUN in SECONDS, instead of when it was to be."
  (when-let* ((timer (plist-get run :timer)))
    (cancel-timer timer))
  (plist-put run :delay seconds)
  (plist-put run :timer (run-at-time seconds nil #'drover-schedule--poll job run)))

(defun drover-schedule--wait (job run reason seconds)
  "Have JOB wait for REASON, a line, its RUN looked at again in SECONDS.
The queue is saved and drawn again only when that changed."
  (drover-schedule--later job run seconds)
  (unless (and (eq (plist-get job :status) 'waiting)
               (equal (plist-get job :error) (drover-bound-line reason)))
    (drover-schedule--status job 'waiting reason)))

(defun drover-schedule--finish (job run status &optional error time)
  "Finish JOB's RUN with STATUS and ERROR, a message or nil, once.
TIME is when a prompt sent went, by default now.  The next prompt due
for the conversation goes.  A RUN finished or cancelled already is left
alone."
  (when (drover-schedule--current-run-p job run)
    (when-let* ((timer (plist-get run :timer)))
      (cancel-timer timer))
    (remhash (plist-get job :id) (drover-schedule--active))
    (drover-schedule--release-next job)
    ;; Cancelled while looked for, it is looked for first when retried.
    (unless (eq status 'cancelled)
      (plist-put job :uncertain nil))
    (when (eq status 'sent)
      (setf (plist-get job :sent-at) (or time (float-time))))
    (drover-schedule--status job status error)
    (drover-message "Scheduled prompt %s — %s%s" status (plist-get job :title)
                    (if error (concat ": " error) ""))))

(defun drover-schedule--release-next (job)
  "Arm the prompts due for the conversation of JOB, which left it, at once.
The first due goes, and the others wait for it in turn."
  (let ((now (float-time)))
    (dolist (other (sort (seq-filter (lambda (other)
                                       (and (not (eq other job))
                                            (eq (plist-get other :status) 'pending)
                                            (null (plist-get other :every))
                                            (numberp (plist-get other :due))
                                            (<= (plist-get other :due) now)
                                            (equal (plist-get other :link) (plist-get job :link))))
                                     (drover-schedule--jobs))
                         :key (lambda (other) (plist-get other :due))))
      (drover-schedule--arm other 0))))

(defun drover-schedule--signaled (job run err)
  "Settle JOB's RUN after ERR, the error a step of it signaled.
A `user-error' refuses the prompt; another error may pass."
  (drover-schedule--settle
   job run
   (cond ((plist-get job :uncertain) 'unreadable)
         ((and (eq (plist-get job :status) 'sending) (plist-get run :submitted)) 'unknown)
         ((eq (car-safe err) 'user-error) 'refused)
         (t 'unsent))
   (drover-error-message err)))

(defmacro drover-schedule--guard (job run &rest body)
  "Run BODY for JOB's RUN out of a command, settling the RUN if it signals.
BODY runs only while RUN is JOB's delivery in progress."
  (declare (indent 2) (debug t))
  (let ((err (make-symbol "err")))
    `(drover-with-reporting "scheduled prompt"
       (when (drover-schedule--current-run-p ,job ,run)
         (condition-case ,err
             (progn ,@body)
           (error (drover-schedule--signaled ,job ,run ,err)))))))

;;;;; How long a step takes

(defun drover-schedule--begin (run)
  "Note that a step of RUN begins, which `drover-schedule-wait-seconds' bounds."
  (plist-put run :spent 0)
  (plist-put run :looked (float-time)))

(defun drover-schedule--spend (run)
  "Count the seconds since RUN was looked at as spent on its step.
They are those its timer was to wait, and a few more at most: the
machine slept the others."
  (let* ((now (float-time))
         (since (max 0 (- now (or (plist-get run :looked) now))))
         (awake (min since (+ (or (plist-get run :delay) 0) 5))))
    (plist-put run :spent (+ (or (plist-get run :spent) 0) awake))
    (when-let* ((stuck (plist-get run :stuck)))
      (plist-put run :stuck (cons (car stuck) (+ (cdr stuck) awake))))
    (plist-put run :looked now)))

;;;;; Looking for a prompt in its conversation

(defun drover-schedule--reader (job)
  "Return the function telling whether the conversation of JOB got it, or nil.
Its engine's :received (see `drover-register-engine'), or, for a
conversation of another host, one asking that host, which cannot be
while drover follows none, as when Emacs starts."
  (if-let* ((host (drover-schedule--host job)))
      (if (not (featurep 'drover-remote))
          (lambda (_query callback)
            (funcall callback nil (format "%s is not connected" (drover-host-label host))))
        (require 'drover-remote-schedule)
        (apply-partially #'drover-remote-schedule-received host))
    (drover-with-reporting "scheduled prompt"
      (drover-links-load-front-end (plist-get job :backend)))
    (let ((received (drover-engine-property (plist-get (drover-schedule-conversation job) :engine) :received)))
      (and (functionp received) received))))

(defun drover-schedule--query (job)
  "Return what tells the prompt of JOB among those of its conversation.
As :received of `drover-register-engine' takes it.  Only what arrived
since this run of JOB began to be sent counts, not an earlier run of a
prompt that recurs."
  (list :id (plist-get (drover-schedule-conversation job) :id)
        :engine (plist-get (drover-schedule-conversation job) :engine)
        :backend (plist-get job :backend)
        :directory (plist-get job :directory)
        :text (drover-schedule--going job)
        :run (plist-get job :run)
        :since (or (plist-get job :run-at) (float-time))))

(defun drover-schedule--look-for (job run)
  "Look for JOB in its conversation, which may hold it, then settle its RUN.
For a prompt that may have gone, and before opening again a
conversation that did not open, which may no longer exist.  One a
running front end shows exists, though its engine recorded nothing of it
yet, as Claude Code before its first prompt."
  (let ((reading (list t))
        (begun (float-time)))
    (plist-put run :reading reading)
    (drover-schedule--begin run)
    (cl-flet ((answer (found &optional detail)
                (drover-with-reporting "scheduled prompt"
                  (when (eq reading (plist-get run :reading))
                    (plist-put run :reading nil)
                    (plist-put run :doubt nil)
                    (let ((found (cond ((not (memq found '(received absent gone untold))) 'unreadable)
                                       ((and (eq found 'gone) (drover-schedule--buffer job)) 'absent)
                                       (t found))))
                      (drover-schedule--settle job run found (if (eq found 'absent) begun detail)))))))
      (condition-case err
          (if-let* ((reader (drover-schedule--reader job)))
              (funcall reader (drover-schedule--query job) #'answer)
            (answer 'untold "drover cannot read its conversation"))
        (error (answer nil (drover-error-message err)))))))

;;;;; Finding and opening its session

(defun drover-schedule--load-front-end (job)
  "Load the front end of JOB, and return nil.
Signal a `user-error' when it is not installed."
  (condition-case nil
      (progn (drover-links-load-front-end (plist-get job :backend)) nil)
    (file-missing
     (user-error "%s is not installed here" (drover-backend-label (plist-get job :backend))))))

(defun drover-schedule--find (job run)
  "Return the buffer JOB goes to in RUN, found anew, or nil when none does.
The one showing its conversation; else the one RUN had, while it may
still come to show it: it shows no conversation yet, or RUN opened it
for this one."
  (or (drover-schedule--buffer job)
      (when-let* ((buffer (plist-get run :buffer))
                  ((buffer-live-p buffer)))
        (let* ((session (drover-buffer-session buffer))
               (key (and session (drover-session-engine-id session) (drover-session-engine-key session))))
          (and (or (null key)
                   (equal key (drover-schedule--key job))
                   (eq buffer (plist-get run :opened)))
               ;; One just opened may start its process a moment later.
               (or (process-live-p (get-buffer-process buffer))
                   (<= (or (plist-get run :spent) 0) drover-schedule--look-seconds))
               buffer)))))

(defun drover-schedule--lost-line (buffer)
  "Say why BUFFER no longer is the one a prompt goes to."
  (cond ((not (buffer-live-p buffer)) "its buffer was closed")
        ((not (process-live-p (get-buffer-process buffer))) "its process ended")
        (t (drover-schedule--shown-line (drover-buffer-session buffer)))))

(defun drover-schedule--show (job run buffer)
  "Have `drover-schedule-display-function' give the window of JOB, once a RUN.
BUFFER shows its session, or is nil before it opens."
  (unless (or (plist-get job :hidden) (plist-get run :shown))
    (plist-put run :shown t)
    (let ((window (funcall drover-schedule-display-function buffer (plist-get job :title))))
      (if (eq window 'hidden)
          (plist-put run :hidden t)
        (plist-put run :window window)))))

(defun drover-schedule--attached (job run buffer)
  "Attach BUFFER, showing its session, to JOB's RUN, if it is in progress."
  (when (drover-schedule--current-run-p job run)
    (unless (buffer-live-p buffer)
      (error "The session did not return a live buffer"))
    (plist-put run :buffer buffer)
    (plist-put run :opening nil)
    (plist-put run :looks 0)
    (drover-schedule--begin run)
    (when-let* ((window (plist-get run :window))
                ((window-live-p window)))
      (set-window-buffer window buffer))
    (drover-schedule--later job run 0.25)
    (drover-schedule--status job 'waiting)))

(defun drover-schedule--open (job run)
  "Resume the conversation of JOB in its backend, in RUN's window.
Out of every window when that one closed since.  What the resume calls
back with stays scoped to RUN."
  (map-let (:engine :id) (drover-schedule-conversation job)
    (let ((directory (plist-get job :directory))
          (opening (list t)))
      (unless (file-directory-p directory)
        (error "Session directory is unavailable: %s" directory))
      (drover-schedule--show job run nil)
      (plist-put run :opening opening)
      (drover-schedule--begin run)
      (drover-schedule--status job 'opening)
      (let* ((window (plist-get run :window))
             (hidden (or (plist-get job :hidden) (plist-get run :hidden)
                         (and window (not (window-live-p window))))))
        (cl-flet ((resume ()
                    (let ((default-directory directory)
                          (current-prefix-arg nil)
                          (enable-local-variables :safe)
                          (enable-local-eval nil)
                          (display-buffer-overriding-action
                           (if hidden
                               '(display-buffer-no-window (allow-no-window . t))
                             '(display-buffer-same-window)))
                          (display-buffer-alist nil))
                      (drover-resume-with
                       (plist-get job :backend) engine id directory
                       (lambda (buffer)
                         (drover-schedule--guard job run
                           ;; Late, it still is the conversation's, unless another buffer was found.
                           (when (or (eq opening (plist-get run :opening))
                                     (not (buffer-live-p (plist-get run :buffer))))
                             (plist-put run :opened buffer)
                             (drover-schedule--attached job run buffer))))
                       (lambda (message)
                         (drover-schedule--guard job run
                           (when (eq opening (plist-get run :opening))
                             (drover-schedule--settle job run 'unsent message))))))))
          (if hidden
              ;; Scheduled by another host, or a goal, or no terminal is
              ;; graphical: resumed out of every window, asking nobody.
              (save-window-excursion (drover-quietly (resume)))
            (with-selected-window (if (window-live-p window) window (selected-window))
              (resume))))))))

;;;;; Handing it over

(defun drover-schedule--submit (job run &optional session)
  "Hand JOB's prompt to RUN's buffer through its backend's :submit.
To SESSION instead, when given, a session of another host.  The prompt
carries the identifier of this run of JOB as its text property
`drover-run', for a backend able to record it with the prompt.  What a
failure tells is its second argument: nil when the prompt may have gone,
`refused' when it did not and never will, as the front end answered so,
and t when it did not, for a cause that may pass."
  (let* ((session (or session
                      (drover-buffer-session (plist-get run :buffer))
                      (error "The buffer tells no session")))
         (attempt (plist-get run :attempt))
         (prompt (propertize (drover-schedule--going job) 'drover-run (plist-get job :run))))
    (plist-put run :submitted t)
    (funcall (drover-backend-property session :submit) session prompt
             (lambda (&optional _queued)
               (drover-schedule--guard job run
                 (drover-schedule--settle job run 'sent)))
             (lambda (message &optional fact)
               (drover-schedule--guard job run
                 ;; One given up since was settled already.
                 (when (and (eql attempt (plist-get run :attempt)) (eq (plist-get job :status) 'sending))
                   (drover-schedule--settle job run
                                            (pcase fact ('nil 'unknown) ('refused 'refused) (_ 'unsent))
                                            message)))))))

(defun drover-schedule--switch-outcome (job run reason began)
  "Return what REASON, why JOB's options did not apply, comes to in RUN.
They were being applied since BEGAN.  `unsent' when the request was
lost, as REASON's text property `drover-failure' tells (`unsent' or
`lost'), when it took as long as such a step may, or when the session
can take no prompt any more; else `refused'."
  (let ((failure (and (stringp reason) (not (string-empty-p reason))
                      (get-text-property 0 'drover-failure reason))))
    (cond ((eq failure 'refused) 'refused)
          ((or failure
               (>= (- (float-time) began) drover-step-timeout)
               (drover-schedule--obstacle job run))
           'unsent)
          (t 'refused))))

(defun drover-schedule--send (job run &optional session)
  "Submit JOB to RUN's buffer, noting the handoff first.
To SESSION instead, when given, a session of another host, whose host
submits it as it does a prompt sent there.  A conversation drover
archived is restored first: when it cannot be, this signals, nothing
sent.  The agent, model and effort JOB was scheduled with are applied
first, as a send applies them; a RUN cancelled or timed out meanwhile
sends nothing.  This run of JOB has one identifier, saved before the
prompt goes and kept however often it is tried, by which it is found
once recorded."
  (let* ((buffer (plist-get run :buffer))
         (session (or session (drover-buffer-session buffer)))
         (attempt (1+ (or (plist-get run :attempt) 0)))
         (began (float-time)))
    (unless (functionp (drover-backend-property session :submit))
      (user-error "%s takes no scheduled prompt" (drover-backend-label session)))
    (drover-schedule--restore job session)
    (unless (plist-get job :run)
      (plist-put job :run (drover-schedule--uuid)))
    (unless (plist-get job :run-at)
      (plist-put job :run-at began))
    (plist-put run :attempt attempt)
    (plist-put run :submitted nil)
    (drover-schedule--begin run)
    (drover-schedule--status job 'sending)
    (if-let* ((options (plist-get job :options)))
        (cl-flet ((current-p ()
                    (and (eql attempt (plist-get run :attempt)) (eq (plist-get job :status) 'sending))))
          (drover-prompt-apply-options
           session options
           (lambda ()
             (drover-schedule--guard job run
               (when (current-p)
                 (if (and buffer (not (buffer-live-p buffer)))
                     (drover-schedule--settle job run 'unsent "its buffer was closed")
                   (drover-schedule--submit job run session)))))
           (lambda (reason)
             (drover-schedule--guard job run
               (when (current-p)
                 (drover-schedule--settle job run (drover-schedule--switch-outcome job run reason began)
                                          reason))))))
      (drover-schedule--submit job run session))))

;;;;; The steps

(defun drover-schedule--standing (job)
  "Return what tells how the session JOB goes to stands, compared by `equal'."
  (when-let* ((session (drover-schedule--session-of job (drover-schedule--sessions))))
    (list (drover-session-status session) (and (drover-session-stale session) t)
          (drover-session-buffer session) (and (drover-supports-p session :submit) t))))

(defun drover-schedule--wake ()
  "Look at once at the prompts waiting whose sessions stand otherwise now.
On `drover-changed-hook': a question answered, a host connected or a
conversation opened lets a prompt go at once, however rarely it was
looked at."
  (drover-with-reporting "scheduled prompts waiting"
    (when (and (drover-layout-current-p drover-schedule--queue 'drover-schedule--queue)
               (> (hash-table-count (drover-schedule--active)) 0))
      (maphash (lambda (id run)
                 (when-let* ((job (drover-schedule--job id))
                             ((memq (plist-get job :status) '(opening waiting)))
                             ((not (plist-get run :reading)))
                             ((not (equal (drover-schedule--standing job) (plist-get run :standing)))))
                   (plist-put run :looks 0)
                   (drover-schedule--later job run 0)))
               (copy-hash-table (drover-schedule--active))))))

(defun drover-schedule--step (job run)
  "Take one step of delivering JOB in RUN, as things stand now."
  (let ((late (> (or (plist-get run :spent) 0) drover-schedule-wait-seconds)))
    (cond
     ((eq (plist-get job :status) 'sending)
      (when late
        (drover-schedule--settle job run (if (plist-get run :submitted) 'unknown 'unsent)
                                 "its front end did not tell whether it took it")))
     ((plist-get run :reading)
      (when late
        (plist-put run :reading nil)
        (drover-schedule--settle job run 'unreadable "reading it did not end")))
     ((or (plist-get job :uncertain) (plist-get run :doubt))
      (drover-schedule--look-for job run))
     ((plist-get run :there)
      (if-let* ((why (drover-schedule--obstacle job run)))
          (drover-schedule--settle job run 'blocked why)
        (drover-schedule--send job run (drover-schedule--there job))))
     (t
      (let* ((had (or (plist-get run :buffer) (drover-schedule--load-front-end job)))
             (buffer (drover-schedule--find job run)))
        (cond
         ((and buffer (eq buffer had))
          (if-let* ((why (drover-schedule--blocker job buffer)))
              (drover-schedule--settle job run 'blocked why)
            (drover-schedule--send job run)))
         (buffer
          (drover-schedule--restore job)
          (drover-schedule--show job run buffer)
          (drover-schedule--attached job run buffer))
         (had
          (plist-put run :buffer nil)
          (drover-schedule--settle job run 'unsent (drover-schedule--lost-line had)))
         ((plist-get run :opening)
          (when late
            (drover-schedule--settle job run 'unsent "its session never opened")))
         (t
          (drover-schedule--restore job)
          (drover-schedule--open job run))))))))

(defun drover-schedule--poll (job run)
  "Take the next step of delivering JOB in RUN, then arm the one after.
From RUN's timer.  A RUN no longer in progress stops there."
  (drover-with-reporting "scheduled prompt"
    (when-let* ((timer (plist-get run :timer)))
      (cancel-timer timer)
      (plist-put run :timer nil))
    (when (drover-schedule--current-run-p job run)
      (drover-schedule--spend run)
      (unwind-protect
          (condition-case err
              (progn
                (plist-put run :standing (drover-schedule--standing job))
                (drover-schedule--step job run))
            (error (drover-schedule--signaled job run err)))
        (when (and (drover-schedule--current-run-p job run) (null (plist-get run :timer)))
          (drover-schedule--later job run (drover-schedule--pace run)))))))

(defun drover-schedule--run (id)
  "Deliver the pending prompt ID, one at a time to a conversation.
From the prompt's timer.  Another being delivered there, however long
it waits, goes first (see `drover-schedule--release-next')."
  (drover-with-reporting "scheduled prompt"
    (let ((timers (drover-schedule--timers))
          (active (drover-schedule--active)))
      (when-let* ((timer (gethash id timers)))
        (cancel-timer timer))
      (remhash id timers)
      (when-let* ((job (drover-schedule--job id))
                  ((eq (plist-get job :status) 'pending)))
        (cond
         ;; A recurring prompt sends a copy, which waits its turn as any prompt.
         ((plist-get job :every) (drover-schedule--recur job))
         ((seq-some (lambda (other)
                      (and (equal (plist-get job :link) (plist-get other :link))
                           (gethash (plist-get other :id) active)))
                    (drover-schedule--jobs))
          (drover-schedule--arm job drover-schedule--look-seconds))
         (t
          (let ((run (list :there (and (drover-schedule--host job) t))))
            (puthash id run active)
            (drover-schedule--poll job run))))))))

;;;; Prompts as lists show them, this host's and other hosts'

(defun drover-schedule-view (job)
  "Return JOB, a prompt of this host's queue, as lists show prompts.
A plist of :host, nil for this host, else the host whose queue holds
it, and :stale, when that host was last heard from while it is not
connected; :id; :key, its session's key, when known; :link, its
conversation; :title; :prompt, and its full :length; :status, one of
`drover-schedule--statuses'; :error; :by, who scheduled it; :created
and :sent, when it went; :next, when it goes, or next runs; :every,
how it recurs, described; :turn, non-nil when it goes after its
session's turn; :follows, the prompt before it, on a line, when that
turn is the one that prompt starts; :after, the label of the event it
waits for, :trigger, the event's name, :argument, what the event
concerns, described, and :value, as the event takes it; :each, non-nil
for a watch; :fired and :skipped, the copies a watch or a recurring
prompt sent and the runs it skipped; :expires, when a watch ends;
:options, the agent, model and effort it applies, described.  The
prompts of other hosts are told in this shape (see
`drover-remote-schedule-views'), for the list to show and act on both
alike."
  (let* ((trigger (plist-get job :trigger))
         (trigger (and trigger (symbolp trigger) trigger))
         (every (plist-get job :every))
         (prompt (or (plist-get job :prompt) ""))
         (options (and (plist-get job :options) (drover-schedule--describe-options (plist-get job :options)))))
    (list :host nil :id (plist-get job :id) :key nil :link (plist-get job :link)
          :title (or (plist-get job :title) "") :prompt prompt :length (length prompt)
          :status (plist-get job :status) :error (plist-get job :error) :by (plist-get job :by)
          :created (plist-get job :created) :sent (plist-get job :sent-at)
          :next (plist-get job :due)
          :every (and every (drover-schedule-describe-recurrence every))
          :turn (eq (plist-get job :turn) t)
          :follows (drover-schedule--follows-line job)
          :after (and trigger (drover-schedule--trigger-label trigger))
          :trigger (and trigger (symbol-name trigger))
          :argument (and trigger (drover-schedule--describe-argument trigger (plist-get job :argument)))
          :value (plist-get job :argument)
          :each (eq (plist-get job :repeat) t)
          :fired (or (plist-get job :fired) 0) :skipped (or (plist-get job :skipped) 0)
          :expires (plist-get job :expires)
          :options (and options (not (string-empty-p options)) options))))

(defun drover-schedule--peer-views ()
  "Return the prompts of other hosts' queues, as they told them last."
  (and (featurep 'drover-remote-schedule) (drover-remote-schedule-views)))

(defun drover-schedule--views ()
  "Return what the list shows: the prompts, then the automations.
This host's prompts, then other hosts', as `drover-schedule-view'
describes them; then the automations agent services run, of this host
and the others, as `drover-automations-view' describes them."
  (append (mapcar #'drover-schedule-view (drover-schedule--jobs)) (drover-schedule--peer-views)
          (drover-automations-views)))

(defun drover-schedule-view-kind (view)
  "Return what VIEW, a prompt as `drover-schedule-view' describes it, waits for.
For a prompt pending: `recurring', its next run; `watch', each of its
events; `event', the next one; `turn', the end of its session's turn;
nil for a time, or a prompt not pending."
  (when (eq (plist-get view :status) 'pending)
    (cond ((plist-get view :every) 'recurring)
          ((plist-get view :next) nil)
          ((and (plist-get view :after) (plist-get view :each)) 'watch)
          ((plist-get view :after) 'event)
          ((plist-get view :turn) 'turn))))

(defun drover-schedule--time-text (time &optional format)
  "Return TIME, a float time, as the list tells it, or with FORMAT."
  (format-time-string (or format "%F %R %Z") (seconds-to-time time)))

(defun drover-schedule--event-line (view)
  "Return when VIEW, waiting for an event, goes, as lists and messages tell it."
  (concat (if (plist-get view :each) "on each " "after the next ")
          (plist-get view :after)
          (when-let* ((argument (plist-get view :argument)))
            (concat ": " argument))))

(defun drover-schedule-view-when (view)
  "Return when VIEW, a prompt as `drover-schedule-view' describes it, goes.
For an automation, when it runs."
  (let ((next (plist-get view :next))
        (every (plist-get view :every)))
    (cond ((drover-automations-view-p view) (drover-automations-view-when view))
          ((and every next (eq (plist-get view :status) 'pending))
           (format "%s, next %s" every (drover-schedule--time-text next)))
          (every)
          (next (drover-schedule--time-text next))
          ((plist-get view :turn) (drover-schedule--turn-line view))
          ((plist-get view :after) (drover-schedule--event-line view))
          (t ""))))

(defun drover-schedule--follows-line (job)
  "Return the prompt JOB follows, on a line, or nil when it follows none.
\"the prompt before\" when that one left the queue."
  (when (plist-get job :follows)
    (if-let* ((leader (drover-schedule--leader job)))
        (drover-schedule--prompt-line (plist-get leader :prompt))
      "the prompt before")))

(defun drover-schedule--turn-line (view)
  "Return which turn VIEW, a prompt waiting for one, waits for, as a line.
That of its session, or the one the prompt before it starts."
  (if-let* ((follows (plist-get view :follows)))
      (format "after the turn %s starts" follows)
    (format "after the turn of %s" (plist-get view :title))))

(defun drover-schedule-view-status (view)
  "Return the status of VIEW, as the list shows it.
A watch waiting is watching, a recurring prompt pending recurring; one
waiting for its session tells what for; an automation has its own (see
`drover-automations-view-status')."
  (let ((fired (or (plist-get view :fired) 0))
        (skipped (or (plist-get view :skipped) 0)))
    (pcase (if (drover-automations-view-p view) 'automation (drover-schedule-view-kind view))
      ('automation (drover-automations-view-status view))
      ('watch (if (> fired 0) (format "watching, %d sent" fired) "watching"))
      ('recurring (concat "recurring"
                          (and (> fired 0) (format ", %d sent" fired))
                          (and (> skipped 0) (format ", %d skipped" skipped))))
      (_ (let ((status (symbol-name (plist-get view :status)))
               (why (plist-get view :error)))
           (if (and why (eq (plist-get view :status) 'waiting)) (concat status ": " why) status))))))

(defun drover-schedule--when (job)
  "Return when JOB, a prompt of this host's queue, goes, as the list shows it."
  (drover-schedule-view-when (drover-schedule-view job)))

(defun drover-schedule--status-text (job)
  "Return the status of JOB, a prompt of this host's queue, as the list shows it."
  (drover-schedule-view-status (drover-schedule-view job)))

;;;; The list of scheduled prompts

(defun drover-schedule--host-text (view)
  "Return the host of VIEW as the list shows it.
This host's label in `drover-host-local', another's dimmed, then, while
it is not connected, how long ago it was last heard from, the tooltip
telling how it stands."
  (let* ((host (plist-get view :host))
         (stale (plist-get view :stale))
         (text (drover-face (concat (drover-host-label host)
                                    (and stale (concat " " (opencode-format-age stale))))
                            (if host 'drover-dim 'drover-host-local))))
    (if-let* ((state (and stale (drover-host-state host))))
        (propertize text 'help-echo (concat "Not connected: " state))
      text)))

(defun drover-schedule--row-id (view)
  "Return the identifier of VIEW's row.
A prompt's own, with its host's name, (HOST . ID), for another host's;
an automation's as (automation HOST ID), HOST nil for this host's, as a
service names its automations whatever drover names its prompts."
  (cond ((drover-automations-view-p view)
         (list 'automation (plist-get view :host) (plist-get view :id)))
        ((plist-get view :host)
         (cons (plist-get view :host) (plist-get view :id)))
        (t (plist-get view :id))))

(defun drover-schedule-redraw ()
  "Draw the list of scheduled prompts again, if it exists, without displaying it.
This host's prompts and those other hosts told, a Host column telling
whose while other hosts are known; then the automations of each, a Kind
column telling a prompt from an automation while some are listed, and
the mode line that some were not read.  `drover-schedule-changed-hook'
does not run, as for what another host told of its queue."
  (when-let* ((buffer (get-buffer drover-schedule--list-buffer)))
    (with-current-buffer buffer
      (let* ((views (sort (drover-schedule--views) :key (lambda (view) (or (plist-get view :next) 1.0e+INF))))
             (hosts (or (drover-hosts) (seq-some (lambda (view) (plist-get view :host)) views)))
             (kinds (seq-some #'drover-automations-view-p views))
             (failures (drover-automations-failures)))
        (setq tabulated-list-format
              (vconcat (and hosts [("Host" 12 t)])
                       [("Time" 40 t) ("Status" 30 t)]
                       (and kinds [("Kind" 10 t)])
                       [("Session" 48 t) ("Prompt" 0 t)])
              tabulated-list-entries
              (mapcar (lambda (view)
                        (let ((automation (drover-automations-view-p view)))
                          (list (drover-schedule--row-id view)
                                (vconcat (and hosts (vector (drover-schedule--host-text view)))
                                         (vector (drover-schedule-view-when view)
                                                 (drover-schedule-view-status view))
                                         (and kinds (vector (if automation "automation" "prompt")))
                                         (vector (or (drover-bound-line
                                                      (if automation
                                                          (drover-automations-view-session view)
                                                        (plist-get view :title)))
                                                     "")
                                                 (or (if automation
                                                         (drover-automations-view-line view)
                                                       (drover-schedule--prompt-line (plist-get view :prompt)))
                                                     ""))))))
                      views)
              mode-line-process
              (and failures (propertize " automations not read" 'face 'warning
                                        'help-echo (string-join failures "\n"))))
        (tabulated-list-init-header)
        (tabulated-list-print t)))))

(defun drover-schedule--refresh ()
  "Draw the list of scheduled prompts again, if it exists, without displaying it.
`drover-schedule-changed-hook' runs too: this host's queue changed."
  (drover-run-hook-reporting 'drover-schedule-changed-hook)
  (drover-schedule-redraw))

(defun drover-schedule--revert ()
  "Ask the queues of other hosts again, and every host's automations.
Then draw the list anew.  For `tabulated-list-revert-hook': what the
hosts tell draws it again."
  (when (featurep 'drover-remote)
    (require 'drover-remote-schedule)
    (drover-remote-schedule-follow-all t))
  (drover-automations-refresh t)
  (drover-schedule-redraw))

(defun drover-schedule--shown (window)
  "Read the automations again while WINDOW shows the list of scheduled prompts.
For `window-buffer-change-functions' of the list: a service tells no
change of an automation (see `drover-automations-watch')."
  (drover-with-reporting "scheduled prompts"
    (when (window-live-p window)
      (drover-automations-watch (window-buffer window)))))

(defun drover-schedule--at-point ()
  "Return the prompt of the row at point, as `drover-schedule-view' describes it.
Or its automation, as `drover-automations-view' does.  Signal a
`user-error' when the row shows none."
  (let ((id (tabulated-list-get-id)))
    (or (pcase id
          (`(automation . ,_)
           (seq-find (lambda (view) (equal (drover-schedule--row-id view) id))
                     (drover-automations-views)))
          ((pred consp)
           (seq-find (lambda (view) (and (equal (plist-get view :host) (car id))
                                         (equal (plist-get view :id) (cdr id))))
                     (drover-schedule--peer-views)))
          (_ (when-let* ((job (and id (drover-schedule--job id))))
               (drover-schedule-view job))))
        (user-error "No scheduled prompt on this row"))))

(defun drover-schedule--act (view action &optional now)
  "Cancel or retry VIEW, ACTION `cancel' or `retry', where its queue is.
VIEW is a prompt as `drover-schedule-view' describes it; NOW sends one
waiting for an event, a turn or its next run now.  Another host's
prompt is acted on there, waited for (see `drover-remote-schedule-act')."
  (if-let* ((host (plist-get view :host)))
      (progn
        (require 'drover-remote-schedule)
        (drover-remote-schedule-act view action now)
        (drover-message "%s on %s — %s" (if (eq action 'cancel) "Cancelled" "Retried")
                        (drover-host-label host) (plist-get view :title)))
    (let ((job (or (drover-schedule--job (plist-get view :id))
                   (user-error "No such scheduled prompt here"))))
      (if (eq action 'cancel)
          (drover-schedule--cancel-job job)
        (drover-schedule-retry-job job now)))))

(defun drover-schedule--cancel-job (job)
  "Cancel JOB, a prompt of this host's queue, before it goes.
The request of an event it waited for is withdrawn with the last prompt
waiting for it."
  (let* ((id (plist-get job :id))
         (run (gethash id (drover-schedule--active)))
         (waiting (drover-schedule--waiting-p job)))
    (unless (memq (plist-get job :status) '(pending opening waiting))
      (user-error "This prompt is already %s" (plist-get job :status)))
    (when-let* ((timer (gethash id (drover-schedule--timers))))
      (cancel-timer timer))
    (remhash id (drover-schedule--timers))
    (if run
        (drover-schedule--finish job run 'cancelled
                                 (and (plist-get job :uncertain) "It may have gone before: nothing told yet"))
      (drover-schedule--status job 'cancelled))
    (when waiting
      (drover-schedule--release job))))

(defun drover-schedule-cancel (&optional job)
  "Cancel the scheduled prompt JOB, by default the one at point, before it goes.
The request of an event it waited for is withdrawn with the last prompt
waiting for it.  A row of another host's prompt has that host cancel
it.  On the row of an automation, delete it for good, after asking,
since nothing brings one back (see `drover-automations-delete')."
  (interactive)
  (if job
      (drover-schedule--cancel-job job)
    (let ((view (drover-schedule--at-point)))
      (if (drover-automations-view-p view)
          (drover-automations-delete view)
        (unless (memq (plist-get view :status) '(pending opening waiting))
          (user-error "This prompt is already %s" (plist-get view :status)))
        (drover-schedule--act view 'cancel)))))

(defun drover-schedule-retry-job (job &optional now)
  "Retry JOB, a failed, interrupted or cancelled scheduled prompt, at once.
One still waiting for an event or for the end of a turn is sent now
instead, and one waiting for its session looked at now, with NOW only.
A watch waiting is sent a copy now and goes on waiting; one cancelled,
ended or failed waits for its event again.  A recurring prompt is sent
a copy now, with NOW only, and goes on recurring; one cancelled or
failed recurs again from its next run.  One interrupted goes again; one
cancelled while it was looked for in its conversation is looked for
first.  Signal an error when JOB can be neither."
  (cond
   ((and (plist-get job :every) (eq (plist-get job :status) 'pending))
    (unless now (error "This prompt recurs %s" (drover-schedule-describe-recurrence (plist-get job :every))))
    (if (drover-schedule--copy-pending job)
        (error "Its copy before has not gone yet")
      (drover-schedule--send-copy job))
    (drover-schedule--refresh))
   ((and (plist-get job :every) (memq (plist-get job :status) '(failed interrupted cancelled)))
    ;; From now on: the runs missed meanwhile are not caught up.
    (setf (plist-get job :due) (or (drover-schedule--next-of job (float-time))
                                   (error "It has no run in the next two weeks")))
    (drover-schedule--status job 'pending)
    (drover-schedule--arm job))
   ((and (plist-get job :repeat) (drover-schedule--waiting-p job))
    (unless now (error "This prompt waits for each %s" (drover-schedule--trigger-label (plist-get job :trigger))))
    (drover-schedule--notify job nil)
    (drover-schedule--refresh))
   ((and (plist-get job :repeat) (memq (plist-get job :status) '(failed interrupted cancelled)))
    (drover-schedule--rewatch job))
   ((drover-schedule--waiting-p job)
    (unless now (error "This prompt waits for the %s" (drover-schedule--trigger-label (plist-get job :trigger))))
    (setf (plist-get job :due) (float-time))
    (drover-schedule--status job 'pending)
    (drover-schedule--arm job 0)
    (drover-schedule--release job))
   ((drover-schedule--turn-waiting-p job)
    (unless now (error "This prompt waits for the end of a turn"))
    (setf (plist-get job :due) (float-time))
    (drover-schedule--status job 'pending)
    (drover-schedule--arm job 0))
   ((and (memq (plist-get job :status) '(opening waiting))
         (gethash (plist-get job :id) (drover-schedule--active)))
    (unless now (error "This prompt waits: %s" (or (plist-get job :error) "its session opens")))
    (let ((run (gethash (plist-get job :id) (drover-schedule--active))))
      (plist-put run :looks 0)
      (plist-put run :tries 0)
      (drover-schedule--later job run 0)))
   ((not (memq (plist-get job :status) '(failed interrupted cancelled)))
    (error "This prompt cannot be retried"))
   (t
    (unless (plist-get job :due)
      (setf (plist-get job :due) (float-time)))
    ;; A new run, unless the one cancelled may have gone.
    (unless (and (eq (plist-get job :status) 'cancelled) (plist-get job :uncertain))
      (plist-put job :run nil)
      (plist-put job :run-at nil)
      (plist-put job :uncertain nil))
    (drover-schedule--status job 'pending)
    (drover-schedule--arm job 0))))

(defun drover-schedule--retry-question (view)
  "Return how retrying VIEW goes, (QUESTION . NOW).
VIEW is a prompt as `drover-schedule-view' describes it.  QUESTION is
what to ask first, nil for nothing; NOW non-nil sends one still waiting
now.  Signal a `user-error' when VIEW cannot be retried."
  (pcase (drover-schedule-view-kind view)
    ('recurring (cons (format "Send a copy now, still recurring %s? " (plist-get view :every)) t))
    ('watch (cons (format "Send a copy now, still waiting for each %s? " (plist-get view :after)) t))
    ('event (cons (format "Send now instead of after the %s? " (plist-get view :after)) t))
    ('turn (cons (format "Send now instead of %s? " (drover-schedule--turn-line view)) t))
    (_ (pcase (plist-get view :status)
         ('interrupted (cons "Delivery was uncertain.  Send the prompt again? " nil))
         ((or 'opening 'waiting) (cons nil t))
         ((or 'failed 'cancelled) (cons nil nil))
         (_ (user-error "This prompt cannot be retried"))))))

(defun drover-schedule-retry ()
  "Retry the failed, interrupted or cancelled prompt at point now.
A prompt still waiting for an event, or for the end of a turn, is sent
now instead; one waiting for its session is looked at now.  A watch
waiting is sent a copy, and goes on waiting; one cancelled or ended
waits for its event again.  A recurring prompt is sent a copy, and goes
on recurring; one cancelled recurs again.  A row of another host's
prompt has that host retry it.  On the row of an automation, run it
once now, after asking, its next runs as they are (see
`drover-automations-run')."
  (interactive)
  (let ((view (drover-schedule--at-point)))
    (if (drover-automations-view-p view)
        (drover-automations-run view)
      (let ((plan (drover-schedule--retry-question view)))
        (when (or (null (car plan)) (y-or-n-p (car plan)))
          (drover-schedule--act view 'retry (cdr plan)))))))

(defun drover-schedule-pause ()
  "Pause the automation at point, or resume it when it is paused.
A scheduled prompt is not paused: k cancels it, and r retries it."
  (interactive)
  (let ((view (drover-schedule--at-point)))
    (unless (drover-automations-view-p view)
      (user-error "Only an automation is paused: k cancels a prompt, r retries it"))
    (drover-automations-toggle view)))

(defun drover-schedule-edit ()
  "Edit the automation at point: its name, when it runs and what it runs.
Its service updates none, so the automation edited replaces it (see
`drover-automations-edit').  A scheduled prompt is not edited: k
cancels it, and + schedules another."
  (interactive)
  (let ((view (drover-schedule--at-point)))
    (unless (drover-automations-view-p view)
      (user-error "Only an automation is edited: k cancels a prompt, + schedules another"))
    (drover-automations-edit view)))

(defun drover-schedule--describe-options (options)
  "Describe OPTIONS, the agent, model and effort of a scheduled prompt."
  (string-join (delq nil (list (when-let* ((agent (plist-get options :agent)))
                                 (format "agent %s" agent))
                               (when-let* ((model (plist-get options :model)))
                                 (format "model %s" (drover-model-label model)))
                               (when-let* ((variant (plist-get options :variant)))
                                 (format "effort %s" variant))))
               ", "))

(defun drover-schedule-inspect ()
  "Show the whole prompt at point, and how its delivery went.
On the row of an automation, show it whole: when it runs, what it runs,
and how its last run went (see `drover-automations-inspect')."
  (interactive)
  (let ((view (drover-schedule--at-point)))
    (if (drover-automations-view-p view)
        (drover-automations-inspect view)
      (drover-schedule--inspect view))))

(defun drover-schedule--inspect (view)
  "Show VIEW, a prompt as `drover-schedule-view' describes it, whole."
  (let* ((host (plist-get view :host))
         (prompt (plist-get view :prompt))
         (next (plist-get view :next)))
    (with-current-buffer (get-buffer-create "*drover scheduled prompt*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "%s\n%s\n%s\nScheduled: %s\nStatus: %s\n%s%s\nPrompt:\n%s\n%s"
                        (plist-get view :title) (or (plist-get view :link) "")
                        (if host
                            (format "Host: %s%s\n" (drover-host-label host)
                                    (if-let* ((state (and (plist-get view :stale) (drover-host-state host))))
                                        (concat ", not connected: " state)
                                      ""))
                          "")
                        (string-join
                         (delq nil (list (plist-get view :every)
                                         (and next (drover-schedule--time-text
                                                    next (if (plist-get view :every) "next %F %T %Z" "%F %T %Z")))
                                         (and (plist-get view :after) (drover-schedule--event-line view))
                                         (and (plist-get view :turn) (drover-schedule--turn-line view))))
                         ", ")
                        (concat (drover-schedule-view-status view)
                                (drover-schedule--watch-facts view))
                        (if-let* ((options (plist-get view :options)))
                            (format "Options: %s\n" options)
                          "")
                        (or (plist-get view :error) "") prompt
                        (if (and (numberp (plist-get view :length)) (length< prompt (plist-get view :length)))
                            (format "[the first %d of its %d characters]\n" (length prompt) (plist-get view :length))
                          ""))))
      (special-mode)
      (pop-to-buffer (current-buffer)))))

(defun drover-schedule--watch-facts (view)
  "Return what the list's details tell of VIEW, a watch, after its status, or \"\".
For a recurring prompt, when it last sent a copy.  VIEW is as
`drover-schedule-view' describes it."
  (cond
   ((plist-get view :every)
    (or (when-let* ((sent (plist-get view :sent)))
          (format "; last sent %s" (drover-schedule--time-text sent)))
        ""))
   ((not (plist-get view :each))
    "")
   (t
    (concat
     (when-let* ((sent (plist-get view :sent)))
       (format "; last sent %s" (drover-schedule--time-text sent)))
     (when-let* (((eq (drover-schedule-view-kind view) 'watch))
                 (expires (plist-get view :expires)))
       (format "; ends %s unless sent before" (drover-schedule--time-text expires)))
     (when-let* ((argument (plist-get view :value)))
       (format "\nEvent: %s" argument))))))

(defun drover-schedule-new ()
  "Schedule a prompt for a session chosen, then when, then the prompt.
The sessions with a live buffer are offered, and the archived ones, which
delivery restores (see `drover-prompt-read-target'), and those of other
hosts, whose hosts keep the prompt.  When it goes is read as for any
prompt (see `drover-schedule-read-when'), an event's argument then, such
as the thread a watch waits for replies in; an empty prompt stands for
the event's own (see `drover-schedule-define-trigger')."
  (interactive)
  (drover-schedule--start)
  (let* ((session (drover-prompt-read-target "Schedule for session: " :existing-only t :archived t))
         (_ (unless (drover-session-p session)
              (user-error "Choose a session"))))
    (drover-schedule--schedule-for (drover-schedule-session-target session)
                                   (and (drover-session-turn-open-p session) t))))

(defvar-keymap drover-schedule-list-mode-map
  :doc "Keymap of `drover-schedule-list-mode'."
  :parent tabulated-list-mode-map
  "k" #'drover-schedule-cancel
  "r" #'drover-schedule-retry
  "p" #'drover-schedule-pause
  "e" #'drover-schedule-edit
  "+" #'drover-schedule-new
  "RET" #'drover-schedule-inspect)

(define-derived-mode drover-schedule-list-mode tabulated-list-mode "Scheduled prompts"
  "The scheduled prompts, and the automations agent services run.
+ schedules a prompt, k cancels one, r retries it, RET shows one, g
refreshes.  On an automation, p pauses or resumes it, r runs it now, k
deletes it, e edits it, RET shows it whole."
  (setq tabulated-list-format [("Time" 40 t) ("Status" 30 t) ("Session" 48 t) ("Prompt" 0 t)])
  (add-hook 'tabulated-list-revert-hook #'drover-schedule--revert nil t)
  (add-hook 'window-buffer-change-functions #'drover-schedule--shown nil t)
  (tabulated-list-init-header))

;;;###autoload
(defun drover-schedule-list ()
  "List the scheduled prompts and how their delivery went.
This host's, and those of the queues of other hosts, as each told them
last: k and r act on a prompt where its queue is.  Beside them, the
automations agent services run, of this host and the others, read anew
now and while a window shows the list (see `drover-automations'): p, r,
k and e act on one where it is kept."
  (interactive)
  (drover-schedule--start)
  (with-current-buffer (get-buffer-create drover-schedule--list-buffer)
    (drover-schedule-list-mode))
  ;; The hosts' queues, followed from now on, each drawn as it is told.
  (when (featurep 'drover-remote)
    (require 'drover-remote-schedule)
    (drover-remote-schedule-follow-all))
  ;; The automations, drawn as they are read.
  (drover-automations-refresh t)
  (drover-schedule-redraw)
  (pop-to-buffer drover-schedule--list-buffer)
  (drover-automations-watch (get-buffer drover-schedule--list-buffer)))

(add-hook 'drover-automations-changed-hook #'drover-schedule-redraw)

(defun drover-schedule-unload-function ()
  "Stop the timers of scheduled prompts, which stay in their file."
  (remove-hook 'drover-automations-changed-hook #'drover-schedule-redraw)
  (remove-hook 'drover-changed-hook #'drover-schedule--turn-check)
  (remove-hook 'drover-changed-hook #'drover-schedule--wake)
  (remove-hook 'drover-sent-text-functions #'drover-schedule-offer)
  (when (drover-schedule--queue-p drover-schedule--queue)
    (ignore-errors
      (maphash (lambda (_ timer) (cancel-timer timer)) (drover-schedule--queue-timers drover-schedule--queue))))
  (drover-schedule--stray-timers)
  nil)

(provide 'drover-schedule)
;;; drover-schedule.el ends here
