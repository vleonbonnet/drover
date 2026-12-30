;;; drover-routines.el --- The work that wakes agents again and again, and its cost  -*- lexical-binding: t; -*-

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

;; A routine is work that comes back by itself: an automation of
;; OpenCode's service, which runs a prompt, a program or a command at
;; times or on events, or a prompt of drover's queue that recurs, that
;; watches an event, or that a session scheduled once, maybe for itself
;; again and again.  `drover-routines-collect' tells this host's
;; routines over a period, each with its runs there: when it ran, how
;; the run went, the session it woke, if any, and what the turn it
;; started there cost and replied (`drover-turns-read').  OpenCode's
;; automations and their runs are read from its database, read only, as
;; its service records them (table automation_run); drover's prompts
;; from its queue and its ledger (`drover-schedule-ledger').  Each host
;; tells its own, as for the prompts the user sent
;; (`drover-prompts-gather-hosts'); agents read them through
;; `drover-anvil''s tool drover-routines, such as the weekly review of
;; how the user works with agents, which proposes fewer or cheaper
;; ones.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)
(require 'drover-links)
(require 'drover-usage)
(require 'drover-turns)
(require 'drover-prompts)

(defvar drover-opencode-database)
(declare-function drover-schedule-load "drover-schedule" ())
(declare-function drover-schedule--jobs "drover-schedule" ())
(declare-function drover-schedule-ledger "drover-schedule" (since until))
(declare-function drover-schedule-stuck "drover-schedule" (job))
(declare-function drover-schedule-job-kind "drover-schedule" (job))
(declare-function drover-schedule--ledger-when "drover-schedule" (job))
(declare-function drover-remote-hosts "drover-remote" ())
(declare-function drover-remote-ask "drover-remote" (name op request callback seconds))

(defconst drover-routines-reply-limit 1000
  "Characters of a run's reply a host tells at most, its end.")

(defconst drover-routines-text-limit 1000
  "Characters of what a routine runs a host tells at most.")

(defconst drover-routines-runs-limit 2000
  "Runs of a routine a host tells at most, the newest.")

(defconst drover-routines-remote-bytes (* 2 1024 1024)
  "Bytes at most of the routines a host sends its peer.
Past them, the replies of the runs are left out, then the routines
that cost least.")

;;;; OpenCode's automations

(defun drover-routines--name (value &optional limit)
  "Return VALUE, a string not empty, as a line of LIMIT characters, or nil."
  (and (stringp value) (not (string-empty-p value)) (drover-bound-line value (or limit 300))))

(defun drover-routines--json (text)
  "Return TEXT, JSON a database holds, read, or nil."
  (and (stringp text)
       (ignore-errors (json-parse-string text :object-type 'alist :array-type 'list
                                         :null-object nil :false-object nil))))

(defun drover-routines--trigger-text (trigger)
  "Return TRIGGER, an automation's as OpenCode keeps it, as a line, or nil."
  (when (drover-json-object-p trigger)
    (let ((zone (drover-routines--name (alist-get 'tz trigger) 60))
          (value (lambda (key) (format "%s" (or (alist-get key trigger) "")))))
      (drover-bound-line
       (concat (pcase (alist-get 'type trigger)
                 ("at" (concat "at " (funcall value 'at)))
                 ("every" (concat "every " (funcall value 'every)))
                 ("cron" (concat "cron " (funcall value 'cron)))
                 ("event" (format "on each %s of %s" (funcall value 'event) (funcall value 'server)))
                 (_ "unknown"))
               (and zone (concat " " zone)))
       200))))

(defun drover-routines--oc-link (session)
  "Return the link of OpenCode's SESSION of this host, or nil."
  (and (stringp session) (not (string-empty-p session))
       (drover-links-link (list :engine 'opencode :id session :host nil))))

(defun drover-routines--seconds (milliseconds)
  "Return MILLISECONDS, as a database keeps a time, in seconds, or nil."
  (and (numberp milliseconds) (/ milliseconds 1000.0)))

(defun drover-routines--oc-run (row)
  "Return the run ROW of automation_run tells, as a plist."
  (pcase-let ((`(,_automation ,run ,_name ,_type ,_trigger ,due ,started ,ended ,manual ,outcome ,output
                              ,session ,message ,changed)
               row))
    (list :time (drover-routines--seconds started) :due (drover-routines--seconds due)
          :ended (drover-routines--seconds ended) :manual (and (eql manual 1) t) :run run
          :outcome (drover-routines--name outcome 30)
          :output (and (stringp output) (drover-bound-text output 40 drover-routines-text-limit))
          :session (drover-routines--name session 200) :message (drover-routines--name message 200)
          :woke (drover-routines--oc-link session)
          :state-changed (pcase changed (1 t) (0 :false) (_ nil)))))

(defun drover-routines--oc-wakes (type)
  "Return whether a run of an automation whose action is of TYPE wakes a model."
  (pcase type
    ("prompt" "always")
    ("code" "when it sends")
    (_ "never")))

(defun drover-routines--oc-titles (db sessions)
  "Return the titles of OpenCode's SESSIONS in DB, by identifier, an alist."
  (seq-keep (lambda (session)
              (when-let* ((title (caar (sqlite-select db "SELECT title FROM session_v2 WHERE id = ?1"
                                                      (list session)))))
                (cons session (drover-routines--name title 200))))
            (delete-dups (delq nil (copy-sequence sessions)))))

(defun drover-routines--oc-owner (db session)
  "Return the session of DB to tell of an automation SESSION created, or nil.
SESSION, or the one at the top of its tree when it is a subagent, as
\(:id ID :title TITLE :directory DIRECTORY :archived FLAG); nil when it
is gone."
  (let ((found nil)
        (depth 0))
    (while (and (stringp session) (< depth 20))
      (pcase (car (sqlite-select db "SELECT parent_id, title, directory, time_archived FROM session_v2 WHERE id = ?1"
                                 (list session)))
        (`(,parent ,title ,directory ,archived)
         (setq found (list :id session :title (drover-routines--name title 200)
                           :directory (drover-routines--name directory 1024)
                           :archived (and archived t))
               session parent
               depth (1+ depth)))
        (_ (setq session nil))))
    found))

(defun drover-routines--oc-read (since until)
  "Return OpenCode's automations of SINCE..UNTIL with their runs.
As (ROUTINES . FAILURE).  An automation counts when it ran then, or
was active or ended in the period; one deleted since counts by its
runs alone, as they tell it."
  (let ((file (and (boundp 'drover-opencode-database) (stringp drover-opencode-database)
                   (file-readable-p drover-opencode-database) drover-opencode-database)))
    (if (not (and file (fboundp 'sqlite-available-p) (sqlite-available-p)))
        (cons nil nil)
      (let ((db (sqlite-open file t)))
        (unwind-protect
            (let* ((tables (mapcar #'car (sqlite-select
                                          db "SELECT name FROM sqlite_master WHERE type = 'table' AND name IN ('automation', 'automation_run')")))
                   (recorded (member "automation_run" tables))
                   (automations (and (member "automation" tables)
                                     (sqlite-select
                                      db (concat "SELECT id, name, session_id, directory, \"trigger\", action, status, "
                                                 "next_due_at, expires_at, run_count, time_created, time_updated "
                                                 "FROM automation WHERE time_created < ?2 AND "
                                                 "(status IN ('active', 'paused') OR time_updated >= ?1)")
                                      (list (round (* 1000 since)) (round (* 1000 until))))))
                   (runs (and recorded
                              (sqlite-select
                               db (concat "SELECT automation_id, run, name, action_type, \"trigger\", due_at, "
                                          "time_started, time_ended, manual, outcome, output, session_id, "
                                          "message_id, state_changed FROM automation_run "
                                          "WHERE time_started >= ?1 AND time_started < ?2 ORDER BY time_started, id")
                               (list (round (* 1000 since)) (round (* 1000 until))))))
                   (by-automation (make-hash-table :test #'equal))
                   (routines nil))
              (dolist (row runs)
                (push row (gethash (car row) by-automation)))
              (dolist (row automations)
                (pcase-let* ((`(,id ,name ,creator ,directory ,trigger ,action ,status ,next ,expires ,count
                                    ,created ,updated)
                              row)
                             (trigger (drover-routines--json trigger))
                             (action (drover-routines--json action))
                             (type (format "%s" (alist-get 'type action)))
                             (to (alist-get 'to action))
                             (target (or (and (drover-json-object-p to) (drover-routines--name (alist-get 'session to) 200))
                                         creator))
                             (rows (nreverse (gethash id by-automation))))
                  (remhash id by-automation)
                  (push (list :source "automation" :id id :name (drover-routines--name name 200)
                              :kind type :wakes (drover-routines--oc-wakes type)
                              :trigger (drover-routines--trigger-text trigger)
                              :status (drover-routines--name status 30)
                              :created (drover-routines--seconds created)
                              :expires (drover-routines--seconds expires)
                              :next (drover-routines--seconds next)
                              :ended (and (equal status "done") (drover-routines--seconds updated))
                              :updated (drover-routines--seconds updated)
                              :owner (drover-routines--oc-owner db creator)
                              :runs-ever count
                              :text (drover-bound-text
                                     (format "%s" (or (alist-get 'prompt action) (alist-get 'code action)
                                                      (alist-get 'command action) ""))
                                     40 drover-routines-text-limit)
                              :subagent (and (drover-json-object-p to) (drover-routines--name (alist-get 'subagent to) 100))
                              :engine "opencode" :session target :link (drover-routines--oc-link target)
                              :by-link (drover-routines--oc-link creator)
                              :self (and target (equal target creator))
                              :directory (drover-routines--name directory 1024)
                              :runs (mapcar #'drover-routines--oc-run rows))
                        routines)))
              ;; Deleted since: what their runs kept.
              (maphash (lambda (id rows)
                         (pcase-let ((`(,_ ,_ ,name ,type ,trigger . ,_) (car (last rows))))
                           (push (list :source "automation" :id id :name (drover-routines--name name 200)
                                       :kind type :wakes (drover-routines--oc-wakes type)
                                       :trigger (drover-routines--trigger-text (drover-routines--json trigger))
                                       :status "deleted" :engine "opencode"
                                       :runs (mapcar #'drover-routines--oc-run (reverse rows)))
                                 routines)))
                       by-automation)
              (let ((titles (drover-routines--oc-titles
                             db (mapcar (lambda (routine) (plist-get routine :session)) routines))))
                (dolist (routine routines)
                  (when-let* ((title (alist-get (plist-get routine :session) titles nil nil #'equal)))
                    (plist-put routine :title title))))
              (cons (nreverse routines)
                    (and automations (not recorded)
                         "this OpenCode records no runs of its automations: update it")))
          (sqlite-close db))))))

;;;; drover's prompts

(defun drover-routines--conversation (link)
  "Return the conversation LINK, of this host, names, as (ENGINE . ID), or nil."
  (when-let* (((stringp link))
              (prefix (concat drover-links-type ":"))
              ((string-prefix-p prefix link))
              (conversation (drover-links-parse (substring link (length prefix))))
              ((null (plist-get conversation :host))))
    (cons (plist-get conversation :engine) (plist-get conversation :id))))

(defun drover-routines--self-p (link by by-link)
  "Return non-nil when the session of LINK scheduled its prompt itself.
BY-LINK names the conversation that scheduled it; without one, BY, as
\"agent KEY\", names it by the key it had, which its session may still
have."
  (if by-link
      (equal by-link link)
    (when-let* ((conversation (drover-routines--conversation link))
                (session (drover-find-engine-session (car conversation) (cdr conversation)))
                ((stringp (drover-session-id session))))
      (equal by (format "agent %s/%s" (drover-session-backend session) (drover-session-id session))))))

(defun drover-routines--series (job)
  "Return the routine JOB, a prompt of the queue or a ledger's entry, begins.
Either is a plist: a job's keys are the queue's, an entry's those of
`drover-schedule-ledger'."
  (let* ((entry (plist-member job :series))
         (kind (if entry
                   (pcase (plist-get job :kind)
                     ("copy" (if (equal (plist-get job :when) "an event of a watch") "watch" "recurring"))
                     (kind kind))
                 (symbol-name (drover-schedule-job-kind job))))
         (link (plist-get job :link))
         (conversation (drover-routines--conversation link))
         (by (plist-get job :by))
         (by-link (plist-get job :by-link)))
    (list :source kind
          :id (if entry (plist-get job :series) (plist-get job :id))
          :name (drover-routines--name (replace-regexp-in-string "[\n\r]+" " " (or (plist-get job :prompt) "")) 80)
          :kind "prompt" :wakes "always"
          :trigger (if entry (plist-get job :when) (drover-schedule--ledger-when job))
          :status (and (not entry) (symbol-name (plist-get job :status)))
          :created (plist-get job :created)
          :expires (and (not entry) (plist-get job :expires))
          :next (and (not entry) (eq (plist-get job :status) 'pending) (plist-get job :due))
          :runs-ever (and (not entry) (plist-get job :fired))
          :skipped 0
          :text (drover-bound-text (plist-get job :prompt) 40 drover-routines-text-limit)
          :engine (and conversation (symbol-name (car conversation)))
          :session (cdr conversation) :link link
          :title (drover-routines--name (plist-get job :title) 200)
          :by (drover-routines--name by 200) :by-link by-link
          :self (and (drover-routines--self-p link by by-link) t)
          :directory (drover-routines--name (plist-get job :directory) 1024)
          :runs nil)))

(defun drover-routines--scheduled-run (job)
  "Return the run of JOB, a delivery of the queue or of the ledger, as a plist."
  (let* ((entry (plist-member job :series))
         (status (if entry (plist-get job :status) (symbol-name (plist-get job :status))))
         (time (or (if entry (plist-get job :sent) (plist-get job :sent-at))
                   (if entry (plist-get job :t) (plist-get job :due)))))
    (list :time time :due (plist-get job :due) :id (plist-get job :id) :outcome status
          :output (and (stringp (plist-get job :error)) (drover-bound-line (plist-get job :error) 300))
          :woke (and (equal status "sent") (plist-get job :link))
          :text (drover-bound-text (plist-get job :prompt) 6 300))))

(defun drover-routines--scheduled-read (since until)
  "Return the prompts of drover's queue that made routines in SINCE..UNTIL.
A prompt that recurs or watches, with its copies sent; one scheduled
once, delivered then, or waiting since scheduled then.  Prompts the
queue delivers for other purposes, as goals and prompts sent while a
session was busy (:origin), are no routines."
  (require 'drover-schedule)
  (drover-schedule-load)
  (let ((series (make-hash-table :test #'equal))
        (order nil)
        (seen (make-hash-table :test #'equal))
        (jobs (drover-schedule--jobs)))
    (cl-labels ((routine-of (id job)
                  (or (gethash id series)
                      (let ((routine (drover-routines--series job)))
                        (push id order)
                        (puthash id routine series))))
                (other-p (job)
                  (let ((origin (plist-get job :origin)))
                    (and origin (not (member origin '("recurring" "watch"))))))
                (add-run (routine job)
                  (unless (gethash (plist-get job :id) seen)
                    (puthash (plist-get job :id) t seen)
                    (plist-put routine :runs (cons (drover-routines--scheduled-run job) (plist-get routine :runs))))))
      (dolist (job jobs)
        (unless (or (other-p job) (eq (drover-schedule-job-kind job) 'copy))
          (routine-of (plist-get job :id) job)))
      (dolist (entry (drover-schedule-ledger since until))
        (unless (other-p entry)
          (let ((routine (routine-of (plist-get entry :series) entry))
                (status (plist-get entry :status)))
            (pcase (plist-get entry :kind)
              ((or "once" "copy")
               (if (member status '("sent" "failed" "interrupted"))
                   (add-run routine entry)
                 (plist-put routine :ended (plist-get entry :t))
                 (plist-put routine :status (or (plist-get routine :status) status))))
              (_ (if (equal status "skipped")
                     (plist-put routine :skipped (+ (plist-get routine :skipped) (or (plist-get entry :count) 0)))
                   (plist-put routine :ended (plist-get entry :t))
                   (plist-put routine :status (or (plist-get routine :status) status))))))))
      ;; What the queue still holds of the period, the ledger begun since.
      (dolist (job jobs)
        (when (and (not (other-p job))
                   (memq (plist-get job :status) '(sent failed interrupted))
                   (memq (drover-schedule-job-kind job) '(copy once)))
          (let ((time (or (plist-get job :sent-at) (plist-get job :due))))
            (when (and (numberp time) (<= since time) (< time until))
              (add-run (routine-of (or (plist-get job :recurrence) (plist-get job :watch) (plist-get job :id)) job)
                       job)))))
      (dolist (job jobs)
        (when-let* (((not (other-p job)))
                    (stuck (drover-schedule-stuck job)))
          (plist-put (routine-of (or (plist-get job :recurrence) (plist-get job :watch) (plist-get job :id)) job)
                     :stuck (list :since (car stuck) :seconds (cdr stuck)
                                  :id (plist-get job :id) :output (plist-get job :error)))))
      (seq-keep (lambda (id)
                  (let* ((routine (gethash id series))
                         (pending (member (plist-get routine :status) '("pending" "opening" "waiting" "sending"))))
                    (when (or (plist-get routine :runs)
                              (plist-get routine :ended)
                              (and pending (member (plist-get routine :source) '("recurring" "watch")))
                              (and pending (numberp (plist-get routine :created))
                                   (<= since (plist-get routine :created))))
                      (plist-put routine :runs (sort (plist-get routine :runs)
                                                     :key (lambda (run) (or (plist-get run :time) 0)))))))
                (nreverse order)))))

;;;; The turns runs started

(defun drover-routines--turn-data (turn)
  "Return TURN, as `drover-turns-read' tells it, as a run keeps it."
  (if (not (plist-get turn :found))
      (list :found :false :failure (plist-get turn :failure))
    (let ((sum (plist-get turn :sum))
          (work (plist-get turn :work)))
      (append
       (list :found t :steps (plist-get turn :steps) :model (plist-get turn :model)
             :seconds (and (plist-get turn :end) (max 0 (- (plist-get turn :end) (plist-get turn :time))))
             :joined (and (plist-get turn :joined) t) :open (and (plist-get turn :open) t)
             :reply (and (plist-get turn :reply)
                         (drover-bound-text (plist-get turn :reply) 200 drover-routines-reply-limit t))
             :files (plist-get turn :files)
             :tools (vconcat (mapcar (lambda (tool) (list :name (car tool) :count (cdr tool)))
                                     (seq-take (plist-get turn :tools) 20)))
             :subagents (plist-get turn :subagents))
       (and sum (list :cost (drover-usage-sum-cost sum) :included (drover-usage-sum-value sum)
                      :unpriced (and (drover-usage-sum-unpriced sum) t)
                      :input (drover-usage-sum-input sum) :output (drover-usage-sum-output sum)
                      :read (drover-usage-sum-read sum) :write (drover-usage-sum-write sum)))
       (and work (list :work-cost (drover-usage-sum-cost work) :work-included (drover-usage-sum-value work)))))))

(defun drover-routines--turns (routines callback)
  "Read the turns the runs of ROUTINES started, then call CALLBACK.
Each run that woke a session of this host gets its :turn; the
conversations are read one after another.  Return a function stopping
the reading."
  (let ((wanted (make-hash-table :test #'equal))
        (order nil)
        (stop nil)
        (stopped nil))
    (dolist (routine routines)
      (dolist (run (plist-get routine :runs))
        (when-let* ((conversation (drover-routines--conversation (plist-get run :woke))))
          (unless (gethash conversation wanted)
            (push conversation order))
          (push run (gethash conversation wanted)))))
    (cl-labels ((next ()
                  (unless stopped
                    (if (null order)
                        (progn (setq stopped t) (funcall callback))
                      (let* ((conversation (pop order))
                             (runs (reverse (gethash conversation wanted))))
                        (setq stop (drover-turns-read
                                    (car conversation) (cdr conversation)
                                    (mapcar (lambda (run)
                                              (append (list :time (plist-get run :time))
                                                      (and (plist-get run :message)
                                                           (list :message (plist-get run :message)))
                                                      (and (plist-get run :text) (list :text (plist-get run :text)))))
                                            runs)
                                    (lambda (turns)
                                      (unless stopped
                                        (cl-mapc (lambda (run turn)
                                                   (plist-put run :turn (drover-routines--turn-data turn)))
                                                 runs turns)
                                        (run-at-time drover-slice-delay nil
                                                     (lambda () (drover-with-reporting "routines" (next)))))))))))))
      (next)
      (lambda ()
        (setq stopped t)
        (when stop (funcall stop))))))

;;;; This host's

(defun drover-routines-collect (since until callback)
  "Read this host's routines from SINCE to UNTIL, float times, for CALLBACK.
CALLBACK gets, once, a plist: :routines, those of OpenCode's service
and of drover's queue, each a plist as `drover-routines--series' and
`drover-routines--oc-read' make them, its runs of the period with what
the turn each started cost (:turn); :cut, 0; :failures, a list of
\(ENGINE . MESSAGE) for what could not be read.  Return a function
stopping the reading."
  (drover-prompts--check-period since until)
  (let* ((failures nil)
         (oc (condition-case err
                 (drover-routines--oc-read since until)
               (error (cons nil (drover-error-message err)))))
         (scheduled (condition-case err
                        (drover-routines--scheduled-read since until)
                      (error (push (cons 'drover (drover-error-message err)) failures)
                             nil)))
         (routines (append (car oc) scheduled)))
    (when (cdr oc)
      (push (cons 'opencode (cdr oc)) failures))
    (drover-routines--turns
     routines
     (lambda ()
       (dolist (routine routines)
         (plist-put routine :time (or (plist-get (car (plist-get routine :runs)) :time)
                                      (plist-get routine :created) since)))
       (funcall callback (list :routines routines :cut 0 :failures (nreverse failures)))))))

;;;; Recent runs alone

(defun drover-routines-recent (since until)
  "Return this host's routines from SINCE to UNTIL, float times, with their runs.
As `drover-routines-collect' gives them, without the turns the runs
started, so at once, in some hundredths of a second for a month.  An
automation of OpenCode has besides :updated, when it last changed, and
:owner, the session that created it, as `drover-routines--oc-owner'
tells it; and a prompt of the queue that is stuck, or whose copy is,
:stuck: :since when, for how many :seconds, the :id of that prompt, and
:output, why (see `drover-schedule-stuck').  Signal an error when they
do not read."
  (append (car (drover-routines--oc-read since until))
          (drover-routines--scheduled-read since until)))

;;;; Between hosts

(defun drover-routines--compact (plist)
  "Return PLIST without its keys whose value is nil, as it travels."
  (cl-loop for (key value) on plist by #'cddr
           unless (null value) append (list key value)))

(defun drover-routines--wire (routine &optional bare)
  "Return ROUTINE as it travels to a peer; with BARE, its runs without replies."
  (drover-routines--compact
   (append (cl-loop for (key value) on routine by #'cddr
                    unless (memq key '(:runs :time :owner :updated :stuck)) append (list key value))
           (list :runs (vconcat (mapcar (lambda (run)
                                          (let ((run (drover-routines--compact (copy-sequence run))))
                                            (when-let* ((turn (plist-get run :turn)))
                                              (setq run (plist-put run :turn
                                                                   (drover-routines--compact
                                                                    (if bare (plist-put (copy-sequence turn) :reply nil)
                                                                      turn)))))
                                            (drover-routines--compact (plist-put run :text nil))))
                                        (last (plist-get routine :runs) drover-routines-runs-limit)))
                 :time (plist-get routine :time)))))

(defun drover-routines--cost (routine)
  "Return what the runs of ROUTINE cost, paid and included, in dollars."
  (apply #'+ (mapcar (lambda (run)
                       (let ((turn (plist-get run :turn)))
                         (+ (or (plist-get turn :cost) 0) (or (plist-get turn :included) 0))))
                     (plist-get routine :runs))))

(defun drover-routines--encode (result)
  "Return RESULT, as `drover-routines-collect' gives it, as it travels.
Within `drover-routines-remote-bytes': the runs' replies left out
first, then the routines that cost least, counted as cut."
  (let* ((routines (sort (copy-sequence (plist-get result :routines)) :key #'drover-routines--cost :reverse t))
         (size (lambda (wires) (apply #'+ (mapcar (lambda (wire) (+ 2 (string-bytes (json-serialize wire)))) wires))))
         (wires (mapcar #'drover-routines--wire routines))
         (cut 0))
    (when (> (funcall size wires) drover-routines-remote-bytes)
      (setq wires (mapcar (lambda (routine) (drover-routines--wire routine t)) routines)))
    (while (and wires (> (funcall size wires) drover-routines-remote-bytes))
      (setq wires (butlast wires) cut (1+ cut)))
    (list :r (vconcat wires) :cut cut
          :f (vconcat (mapcar (lambda (failure)
                                (list :g (symbol-name (car failure)) :m (drover-bound-line (cdr failure) 300)))
                              (plist-get result :failures))))))

(defun drover-routines--number (value)
  "Return VALUE when a finite number, else nil."
  (and (numberp value) (or (integerp value) (not (isnan value))) (< (abs value) 1e13) value))

(defun drover-routines--flag (value)
  "Return t when VALUE, as a peer sent it, is true, :false when false, or nil."
  (cond ((eq value t) t)
        ((eq value :false) :false)))

(defun drover-routines--decode-turn (turn)
  "Return TURN, as a peer sent it, checked and bounded, or nil."
  (when (and (consp turn) (keywordp (car turn)))
    (let ((found (drover-routines--flag (plist-get turn :found))))
      (drover-routines--compact
       (append
        (list :found (or found :false)
              :failure (drover-routines--name (plist-get turn :failure) 300))
        (cl-loop for key in '(:steps :seconds :files :subagents :cost :included :input :output :read :write
                                     :work-cost :work-included)
                 append (list key (drover-routines--number (plist-get turn key))))
        (list :model (drover-routines--name (plist-get turn :model) 200)
              :joined (drover-routines--flag (plist-get turn :joined))
              :open (drover-routines--flag (plist-get turn :open))
              :unpriced (drover-routines--flag (plist-get turn :unpriced))
              :reply (and (stringp (plist-get turn :reply))
                          (drover-bound-text (plist-get turn :reply) 200 drover-routines-reply-limit t))
              :tools (let ((tools (plist-get turn :tools)))
                       (and (vectorp tools)
                            (vconcat (seq-keep (lambda (tool)
                                                 (and (consp tool)
                                                      (drover-routines--name (plist-get tool :name) 100)
                                                      (natnump (plist-get tool :count))
                                                      (list :name (drover-routines--name (plist-get tool :name) 100)
                                                            :count (plist-get tool :count))))
                                               (seq-take tools 20)))))))))))

(defun drover-routines--decode-run (run)
  "Return RUN, as a peer sent it, checked and bounded, or nil."
  (when (and (consp run) (keywordp (car run)) (drover-routines--number (plist-get run :time)))
    (drover-routines--compact
     (list :time (plist-get run :time)
           :due (drover-routines--number (plist-get run :due))
           :ended (drover-routines--number (plist-get run :ended))
           :run (and (natnump (plist-get run :run)) (plist-get run :run))
           :manual (drover-routines--flag (plist-get run :manual))
           :id (drover-routines--name (plist-get run :id) 200)
           :outcome (drover-routines--name (plist-get run :outcome) 30)
           :output (and (stringp (plist-get run :output))
                        (drover-bound-text (plist-get run :output) 40 drover-routines-text-limit))
           :session (drover-routines--name (plist-get run :session) 200)
           :message (drover-routines--name (plist-get run :message) 200)
           :woke (drover-routines--name (plist-get run :woke) 500)
           :state-changed (drover-routines--flag (plist-get run :state-changed))
           :turn (drover-routines--decode-turn (plist-get run :turn))))))

(defun drover-routines--decode-routine (wire host)
  "Return the routine WIRE a peer HOST sent, checked and bounded, or nil."
  (when (and (consp wire) (keywordp (car wire))
             (member (plist-get wire :source) '("automation" "recurring" "watch" "once"))
             (drover-routines--name (plist-get wire :id) 200))
    (let ((runs (plist-get wire :runs)))
      (drover-routines--compact
       (append
        (cl-loop for (key limit) on '(:source 30 :id 200 :name 200 :kind 30 :wakes 30 :trigger 300 :status 30
                                              :engine 60 :session 200 :link 500 :title 200 :by 200 :by-link 500
                                              :subagent 100 :directory 1024)
                 by #'cddr
                 append (list key (drover-routines--name (plist-get wire key) limit)))
        (cl-loop for key in '(:created :expires :next :ended :runs-ever :skipped :time)
                 append (list key (drover-routines--number (plist-get wire key))))
        (list :self (drover-routines--flag (plist-get wire :self))
              :text (and (stringp (plist-get wire :text))
                         (drover-bound-text (plist-get wire :text) 40 drover-routines-text-limit))
              :host host
              :runs (and (vectorp runs)
                         (seq-keep #'drover-routines--decode-run (seq-take runs drover-routines-runs-limit)))))))))

(defun drover-routines--decode (reply host)
  "Return REPLY, the routines a peer HOST sent, checked and bounded, as a plist.
Of :routines, :cut and :failures, as `drover-routines-collect' gives them."
  (let ((routines nil)
        (failures nil)
        (wires (plist-get reply :r))
        (told (plist-get reply :f)))
    (when (vectorp wires)
      (seq-doseq (wire (seq-take wires 1000))
        (when-let* ((routine (drover-routines--decode-routine wire host)))
          (push routine routines))))
    (when (vectorp told)
      (seq-doseq (failure (seq-take told 50))
        (when (listp failure)
          (when-let* ((engine (drover-prompts--decode-engine (plist-get failure :g))))
            (push (cons engine (or (drover-routines--name (plist-get failure :m) 300) "failed")) failures)))))
    (list :routines (nreverse routines)
          :cut (let ((cut (plist-get reply :cut))) (if (natnump cut) cut 0))
          :failures (nreverse failures))))

(defun drover-routines-remote-answer (message reply)
  "Answer a peer's MESSAGE asking this host's routines through REPLY, once read.
MESSAGE tells the period, :since and :until, float times.  Return a
function stopping the reading, after which REPLY is not called, or nil
when it answered already."
  (condition-case err
      (drover-routines-collect
       (plist-get message :since) (plist-get message :until)
       (lambda (result) (funcall reply (drover-routines--encode result))))
    (error (funcall reply nil (drover-error-message err)) nil)))

;;;; Every host's

(defun drover-routines-gather (since until callback &optional seconds)
  "Read the routines of SINCE..UNTIL of this host and its peers, for CALLBACK.
Each host reads its own; a peer has SECONDS, by default
`drover-prompts-timeout', to answer.  CALLBACK gets, once, a plist:
:routines, every host's, each with its :host, nil for this one; :hosts,
how each host answered, as `drover-prompts-gather' tells.  Return a
function stopping the reading."
  (drover-prompts--check-period since until)
  (drover-prompts-gather-hosts
   :routines #'drover-routines-collect
   (and (fboundp 'drover-remote-hosts) #'drover-remote-hosts)
   (lambda (name request callback seconds)
     (drover-remote-ask name "routines" request callback seconds))
   #'drover-routines--decode
   since until callback seconds))

(provide 'drover-routines)
;;; drover-routines.el ends here
