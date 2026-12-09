;;; drover-automations.el --- Automations agent services run, among the scheduled prompts  -*- lexical-binding: t; -*-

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

;; An agent's service may run work of its own later: OpenCode's keeps
;; automations, each a prompt, a Code Mode program or a shell command
;; run at a time, every interval, on a cron or as an MCP server sends an
;; event.  Agents create them with their tools, not through drover's
;; queue (see `drover-schedule'), so drover delivers none of them; but
;; they are what a session will do later as much as a prompt scheduled
;; is, and the list of scheduled prompts (`drover-schedule-list') shows
;; them beside the prompts, this host's and those of every connected
;; host: RET shows one whole, p pauses or resumes it, r runs it now, k
;; deletes it, e edits it.
;;
;; A backend whose service keeps automations lists them (:automations)
;; and acts on one (:automation-act, see `drover-register-backend');
;; this file takes them in, checked and bounded
;; (`drover-automations-checked'), tells them in the shape the list
;; shows prompts in (`drover-automations-view'), and acts on one where
;; it is kept (`drover-automations-ask'): through its backend here,
;; through its host for another host's (see `drover-remote-automations').
;;
;; The services tell no change of an automation, so they are read
;; again: as the list opens, on g there, after acting on one, and every
;; `drover-automations-interval' seconds while a window of a visible
;; frame shows the list (`drover-automations-watch'), never otherwise.
;;
;; A service updates no automation: editing one replaces it.  Its name,
;; when it runs, when it ends and what it runs open in a buffer
;; (`drover-automations-edit'); the host keeping it then creates the
;; automation edited and deletes the one it replaces, in that order, so
;; that a refusal leaves the automation as it was.  The new one starts
;; over, its runs counted from none and what a program kept gone, which
;; is asked about first.

;;; Code:

(require 'cl-lib)
(require 'iso8601)
(require 'seq)
(require 'subr-x)
(require 'drover-core)
(require 'drover-links)
(require 'drover-ui)

(declare-function drover-remote-automations-views "drover-remote-automations" ())
(declare-function drover-remote-automations-failures "drover-remote-automations" ())
(declare-function drover-remote-automations-refresh "drover-remote-automations" (&optional told))
(declare-function drover-remote-automations-ask "drover-remote-automations"
                  (view action arguments then else))
(declare-function drover-remote-automations-whole "drover-remote-automations" (view))
(declare-function drover-remote-automations-refusal "drover-remote-automations" (view action))

;;;; Options

(defcustom drover-automations-interval 15
  "Seconds between two readings of the automations while a window shows them.
The services tell no change of an automation, so the list of scheduled
prompts reads them again at this pace, this host's from its services
and each connected host's from that host, only while a window of a
visible frame shows it.  Nil reads them only as the list opens, on
\\`g' there and after acting on one."
  :type '(choice (const :tag "Only on demand" nil) number)
  :group 'drover)

(defconst drover-automations-statuses '(active paused done)
  "The statuses of an automation: it runs, it is paused, or it is over.")

(defconst drover-automations-trigger-types '(at every cron event)
  "What starts an automation: a time, an interval, a cron, or an event.")

(defconst drover-automations-action-types '(prompt code shell)
  "What an automation runs: a prompt, a program, or a shell command.")

(defconst drover-automations-outcomes '(fired late skipped disabled failed expired)
  "How the last run of an automation went.")

(defconst drover-automations-limit 500
  "Automations at most taken of a backend, the first it tells.")

(defconst drover-automations-text-limit 262144
  "Characters at most of what an automation runs that drover takes in.
A prompt, a program or a command longer is cut, and cannot be edited
here: a replacement would run what was cut.")

(defconst drover-automations-timeout 90
  "Seconds after which a reading of this host's automations is given up.
One a backend never answers then no longer holds the next.")

(defvar drover-automations-changed-hook nil
  "Hook run once the automations told changed.
This host's as read anew or acted on, or another host's as it told
them: what shows them draws them again.")

;;;; Automations as drover takes them in

(defun drover-automations--line (value &optional limit)
  "Return VALUE, a string from outside, as a line, or nil.
Of LIMIT characters at most, `drover-line-limit' by default."
  (and (stringp value) (drover-bound-line (substring-no-properties value) limit)))

(defun drover-automations--time (value)
  "Return VALUE when it is a time, a number of seconds, as a float, or nil."
  (and (numberp value) (not (and (floatp value) (or (isnan value) (= (abs value) 1.0e+INF))))
       (float value)))

(defun drover-automations--choice (value choices)
  "Return the symbol of CHOICES that VALUE, a symbol or its name, is, or nil."
  (let ((name (cond ((stringp value) value)
                    ((and value (symbolp value)) (symbol-name value)))))
    (and name (seq-find (lambda (choice) (string= (symbol-name choice) name)) choices))))

(defun drover-automations-checked (backend data)
  "Return DATA, an automation as BACKEND told it, checked and bounded, or nil.
DATA is a plist, as the :automations of `drover-register-backend'
describes one.  What is returned is an automation as drover keeps it, a
plist of:

 :backend    BACKEND, whose service keeps it, a symbol; nil for one
             another host told.
 :service    How that service is named, as BACKEND's label; for one
             another host told, what DATA tells.
 :id         Its identifier there, a string.
 :name       Its label, a line, maybe empty.
 :status     One of `drover-automations-statuses'.
 :trigger    What starts it, (:type TYPE :value LINE :zone ZONE): TYPE
             one of `drover-automations-trigger-types', LINE the time,
             the interval, the cron expression, or the event and the
             server sending it, ZONE the time zone it names, or nil.
 :zone       The time zone its times are read in, or nil.
 :action     What it runs, (:type TYPE :text TEXT :length N :to LINE
             :args TEXT): TYPE one of `drover-automations-action-types',
             TEXT the prompt, the program or the command, cut past
             `drover-automations-text-limit' characters, N its whole
             length, LINE whom a prompt goes to, the second TEXT what a
             program is given, as JSON.
 :session    The identifier of the session that created it, or nil.
 :engine, :conversation
             The engine and the identifier of that session's
             conversation, when the backend tells them.
 :directory  Where it runs, or nil.
 :next, :expires, :last, :created, :updated
             When it next runs, ends for good, last ran, was created and
             last changed, float times, each or nil.
 :runs       How many times it ran.
 :outcome    How its last run went, one of `drover-automations-outcomes',
             or nil.
 :output     What its last run told, a text, or nil.
 :state      What a program kept for its next run, as JSON, or nil.

Nil when DATA has no identifier, status, trigger or action that reads."
  (when (and (consp data) (keywordp (car data)))
    (let* ((trigger (plist-get data :trigger))
           (action (plist-get data :action))
           (id (drover-automations--line (plist-get data :id) 200))
           (status (drover-automations--choice (plist-get data :status) drover-automations-statuses))
           (trigger-type (and (consp trigger)
                              (drover-automations--choice (plist-get trigger :type)
                                                          drover-automations-trigger-types)))
           (action-type (and (consp action)
                             (drover-automations--choice (plist-get action :type)
                                                         drover-automations-action-types)))
           (text (and (consp action) (stringp (plist-get action :text))
                      (substring-no-properties (plist-get action :text))))
           (length (and text (max (length text)
                                  (if (natnump (plist-get action :length)) (plist-get action :length) 0))))
           (runs (plist-get data :runs))
           (engine (plist-get data :engine)))
      (when (and id status trigger-type action-type text)
        (list :backend backend
              :service (if backend
                           (drover-backend-label backend)
                         (drover-automations--line (plist-get data :service) 60))
              :id id
              :name (or (drover-automations--line (plist-get data :name)) "")
              :status status
              :trigger (list :type trigger-type
                             :value (or (drover-automations--line (plist-get trigger :value)) "")
                             :zone (drover-automations--line (plist-get trigger :zone) 100))
              :zone (drover-automations--line (plist-get data :zone) 100)
              :action (list :type action-type
                            :text (string-limit text drover-automations-text-limit)
                            :length length
                            :to (drover-automations--line (plist-get action :to))
                            :args (and (stringp (plist-get action :args))
                                       (drover-bound-text (substring-no-properties (plist-get action :args)))))
              :session (drover-automations--line (plist-get data :session) 200)
              :engine (and engine (symbolp engine) engine)
              :conversation (drover-automations--line (plist-get data :conversation) 200)
              :directory (drover-automations--line (plist-get data :directory) 1024)
              :next (drover-automations--time (plist-get data :next))
              :expires (drover-automations--time (plist-get data :expires))
              :last (drover-automations--time (plist-get data :last))
              :created (drover-automations--time (plist-get data :created))
              :updated (drover-automations--time (plist-get data :updated))
              :runs (if (natnump runs) runs 0)
              :outcome (drover-automations--choice (plist-get data :outcome) drover-automations-outcomes)
              :output (and (stringp (plist-get data :output))
                           (drover-bound-text (substring-no-properties (plist-get data :output)) 200 8000))
              :state (and (stringp (plist-get data :state))
                          (drover-bound-text (substring-no-properties (plist-get data :state)))))))))

(defun drover-automations-whole-p (automation)
  "Return non-nil when AUTOMATION holds the whole of what it runs.
Not one whose text was cut as it was taken in, nor one another host
told in its list, with the first characters of its text."
  (let ((action (plist-get automation :action)))
    (>= (length (plist-get action :text)) (or (plist-get action :length) 0))))

;;;; This host's automations

(defvar drover-automations--local nil
  "This host's automations as read last.
As `drover-automations-checked' returns them.")

(defvar drover-automations--read nil
  "When this host's automations were read last, a float time, or nil.")

(defvar drover-automations--failure nil
  "Why some of this host's automations were not read last, a line, or nil.")

(defvar drover-automations--reading nil
  "The reading of this host's automations in flight, or nil.
As (STARTED . CALLBACKS).")

(defvar drover-automations--soon nil
  "Timer reading this host's automations again a moment after acting on one.")

(defun drover-automations--backends ()
  "Return the backends whose services keep automations."
  (seq-filter (lambda (backend) (functionp (drover-backend-property backend :automations)))
              (drover-backends)))

(defun drover-automations-local ()
  "Return this host's automations as read last."
  drover-automations--local)

(defun drover-automations-failure ()
  "Return why some of this host's automations were not read last, or nil.
A line."
  drover-automations--failure)

(defun drover-automations-failures ()
  "Return why automations were not read last, a list of lines.
This host's, then those of the other hosts that told why they told
none, each named."
  (append (and drover-automations--failure (list drover-automations--failure))
          (and (featurep 'drover-remote-automations) (drover-remote-automations-failures))))

(defun drover-automations--finish (reading backends found failures)
  "End READING, of BACKENDS: keep what they told, FOUND, and why not, FAILURES.
FOUND is an alist of the automations each backend told; one that told
none, failing, keeps those it told last, so that a service not answering
once empties no list.  The callbacks of READING get the automations and
the failures on one line, or nil."
  (when (eq reading drover-automations--reading)
    (setq drover-automations--reading nil)
    (let* ((automations
            (mapcan (lambda (backend)
                      (if-let* ((told (assq backend found)))
                          (copy-sequence (cdr told))
                        (seq-filter (lambda (automation) (eq (plist-get automation :backend) backend))
                                    drover-automations--local)))
                    backends))
           (failure (and failures (drover-bound-line (string-join (reverse failures) "; "))))
           (changed (not (and (equal automations drover-automations--local)
                              (equal failure drover-automations--failure)))))
      (setq drover-automations--local automations
            drover-automations--read (float-time)
            drover-automations--failure failure)
      (when changed
        (drover-run-hook-reporting 'drover-automations-changed-hook))
      (dolist (callback (reverse (cdr reading)))
        (drover-with-reporting "automations"
          (funcall callback automations failure))))))

(defun drover-automations-read (&optional callback)
  "Read this host's automations anew from its backends; call CALLBACK once read.
CALLBACK gets the automations, as `drover-automations-checked' returns
them, and why some were not read, a line, or nil.  Nothing is waited
for.  A reading in flight is joined rather than asked again;
`drover-automations-changed-hook' runs when what was read differs from
what was held."
  (let ((reading drover-automations--reading))
    (if (and reading (< (- (float-time) (car reading)) drover-automations-timeout))
        (when callback
          (setcdr reading (cons callback (cdr reading))))
      (let* ((backends (drover-automations--backends))
             (reading (cons (float-time) (and callback (list callback))))
             (pending (length backends))
             (found nil)
             (failures nil))
        (setq drover-automations--reading reading)
        (if (null backends)
            (drover-automations--finish reading nil nil nil)
          (dolist (backend backends)
            (let ((answered nil))
              (cl-flet ((settle (told failure)
                          (unless answered
                            (setq answered t)
                            (if failure
                                (push (format "%s: %s" (drover-backend-label backend) failure) failures)
                              (push (cons backend
                                          (seq-keep (apply-partially #'drover-automations-checked backend)
                                                    (seq-take told drover-automations-limit)))
                                    found))
                            (when (zerop (cl-decf pending))
                              (drover-automations--finish reading backends found failures)))))
                (condition-case err
                    (funcall (drover-backend-property backend :automations)
                             (lambda (told)
                               (drover-with-reporting "automations"
                                 (settle told nil)))
                             (lambda (message)
                               (drover-with-reporting "automations"
                                 (settle nil (or (drover-bound-line (format "%s" message)) "failed")))))
                  (error (settle nil (drover-error-message err))))))))))))

(defun drover-automations-read-fresh (callback &optional seconds)
  "Call CALLBACK with this host's automations, read anew unless just read.
Those read within SECONDS, two by default, without a failure, are
given at once; CALLBACK gets what `drover-automations-read' gives it."
  (if (and drover-automations--read (not drover-automations--failure)
           (< (- (float-time) drover-automations--read) (or seconds 2)))
      (funcall callback drover-automations--local nil)
    (drover-automations-read callback)))

(defun drover-automations--read-soon ()
  "Read this host's automations again in a moment.
A run asked for tells how it went only once it ended."
  (when (timerp drover-automations--soon)
    (cancel-timer drover-automations--soon))
  (setq drover-automations--soon
        (run-at-time 2 nil (lambda ()
                             (drover-with-reporting "automations"
                               (setq drover-automations--soon nil)
                               (drover-automations-read))))))

(defun drover-automations--local-changed (id new)
  "Keep NEW in place of this host's automation ID, which goes when NEW is nil.
NEW of another identifier, a replacement, comes after the others."
  (let ((kept (seq-remove (lambda (automation) (equal (plist-get automation :id) id))
                          drover-automations--local)))
    (setq drover-automations--local
          (cond ((not new) kept)
                ((equal (plist-get new :id) id)
                 (mapcar (lambda (automation) (if (equal (plist-get automation :id) id) new automation))
                         drover-automations--local))
                (t (append kept (list new)))))
    (drover-run-hook-reporting 'drover-automations-changed-hook)
    (drover-automations--read-soon)))

;;;; Automations as lists show them

(defun drover-automations--link (automation record)
  "Return the link of the conversation of the session that created AUTOMATION.
RECORD is that session as drover lists it, or nil; the conversation is
then the one AUTOMATION's backend tells, of an engine links name."
  (if-let* ((conversation (and record (drover-links-conversation record))))
      (drover-links-link conversation)
    (when-let* ((engine (plist-get automation :engine))
                (id (plist-get automation :conversation))
                ((drover-links-linkable-p engine)))
      (drover-links-link (list :engine engine :id id :host nil)))))

(defun drover-automations-view (automation)
  "Return AUTOMATION, of this host, as lists show scheduled prompts.
In the shape of `drover-schedule-view', for the list to show both: a
plist of :host, nil; :id; :automation, AUTOMATION; :key, the key of the
session that created it, when drover lists it; :link, its conversation;
:title, its title, or \"\"; :prompt, what the automation runs, and its
whole :length; :status, one of `drover-automations-statuses'; :created;
:sent, when it last ran; :next, when it next runs, while it is active.
Those of other hosts are told in this shape too (see
`drover-remote-automations-views')."
  (let* ((backend (plist-get automation :backend))
         (session (plist-get automation :session))
         (record (and backend session (drover-index-session (cons backend session))))
         (action (plist-get automation :action)))
    (list :host nil
          :id (plist-get automation :id)
          :automation automation
          :key (and record (drover-session-key record))
          :link (drover-automations--link automation record)
          :title (or (and record (drover-bound-line (format "%s" (drover-session-display-title record)))) "")
          :prompt (plist-get action :text)
          :length (plist-get action :length)
          :status (plist-get automation :status)
          :created (plist-get automation :created)
          :sent (plist-get automation :last)
          :next (and (eq (plist-get automation :status) 'active) (plist-get automation :next)))))

(defun drover-automations-views ()
  "Return the automations lists show, this host's, then other hosts'.
As `drover-automations-view' describes them."
  (append (mapcar #'drover-automations-view drover-automations--local)
          (and (featurep 'drover-remote-automations) (drover-remote-automations-views))))

(defun drover-automations-view-p (view)
  "Return non-nil when VIEW, a row of the scheduled prompts, is an automation."
  (and (plist-get view :automation) t))

(defun drover-automations--time-text (time &optional format)
  "Return TIME, a float time, as lists tell it, or with FORMAT.
Rounded to what is told, the minute as lists tell it, the second with
FORMAT, rather than cut: a time of another host is moved by how far its
clock is ahead, and 9:00 there, a second or two early here, must not
read 8:59."
  (format-time-string (or format "%F %R %Z")
                      (seconds-to-time (if format
                                           (fround time)
                                         (* 60 (fround (/ time 60.0)))))))

(defun drover-automations--instant (value)
  "Return the time VALUE names when it is an instant, a float time, or nil.
An ISO 8601 time with its offset, as a service writes a time it
resolved; a time of the day, read in a zone, names none."
  (when-let* ((decoded (ignore-errors (iso8601-parse value)))
              ((decoded-time-zone decoded)))
    (ignore-errors (float-time (encode-time decoded)))))

(defun drover-automations-trigger-text (trigger)
  "Return TRIGGER, what starts an automation, as a line reads it back.
Such as \"every 15 minutes\", \"cron 0 9 * * 1-5\" or \"at
2026-10-27T09:00\": its type, then its value, which
`drover-automations-parse-trigger' reads; an event, which nothing here
creates, as \"on each EVENT of SERVER\"."
  (let ((value (plist-get trigger :value)))
    (if (eq (plist-get trigger :type) 'event)
        (concat "on each " value)
      (format "%s %s" (plist-get trigger :type) value))))

(defun drover-automations-parse-trigger (text)
  "Return the trigger TEXT tells, (:type TYPE :value LINE), or nil.
TEXT is as `drover-automations-trigger-text' writes one starting at a
time, every interval or on a cron: \"at\", \"every\" or \"cron\", then
the time, the interval or the expression, which the service reads."
  (when (string-match "\\`[ \t]*\\(at\\|every\\|cron\\)[ \t]+\\(.*[^ \t\n]\\)[ \t\n]*\\'" text)
    (list :type (intern (match-string 1 text)) :value (match-string 2 text))))

(defun drover-automations-view-when (view)
  "Return when VIEW, an automation, runs.
VIEW is as `drover-automations-view' describes it."
  (let* ((automation (plist-get view :automation))
         (trigger (plist-get automation :trigger))
         (zone (plist-get trigger :zone))
         (next (plist-get view :next)))
    (pcase (plist-get trigger :type)
      ('at (cond (next (drover-automations--time-text next))
                 ;; Over: when it ran, as its service resolved it, or as written.
                 ((when-let* ((instant (drover-automations--instant (plist-get trigger :value))))
                    (drover-automations--time-text instant)))
                 (t (concat "at " (plist-get trigger :value) (and zone (concat " " zone))))))
      (_ (concat (drover-automations-trigger-text trigger)
                 (and zone (concat " " zone))
                 (and next (format ", next %s" (drover-automations--time-text next))))))))

(defun drover-automations-view-status (view)
  "Return the status of VIEW, an automation, as the list shows it.
One the service paused as its run failed is failed, and one over as it
expired is expired, which its status alone does not tell."
  (let* ((automation (plist-get view :automation))
         (status (plist-get automation :status))
         (outcome (plist-get automation :outcome)))
    (cond ((and (eq status 'paused) (eq outcome 'failed)) "failed")
          ((and (eq status 'done) (eq outcome 'expired)) "expired")
          (t (symbol-name status)))))

(defun drover-automations-view-session (view)
  "Return what the list shows as the session of VIEW, an automation.
The title of the session that created it, when drover lists it, else
where it runs."
  (let ((automation (plist-get view :automation))
        (title (plist-get view :title)))
    (cond ((and (stringp title) (not (string-empty-p title))) title)
          ((plist-get automation :directory)
           (if (plist-get view :host)
               (plist-get automation :directory)
             (abbreviate-file-name (plist-get automation :directory))))
          (t (or (plist-get automation :session) "")))))

(defun drover-automations-view-line (view)
  "Return what the list shows as the prompt of VIEW, an automation.
Its name, then what it runs: the first line of a prompt, a program told
as code, a command after a dollar sign."
  (let* ((automation (plist-get view :automation))
         (action (plist-get automation :action))
         (name (plist-get automation :name))
         (line (or (drover-bound-line (replace-regexp-in-string "[\n\r]+" " "
                                                                (or (drover-bound-text (plist-get action :text) 4)
                                                                    "")))
                   "")))
    (drover-bound-line
     (concat (if (string-empty-p name) "" (concat name " — "))
             (pcase (plist-get action :type)
               ('code (concat "code: " line))
               ('shell (concat "$ " line))
               (_ line))))))

(defun drover-automations-name (view)
  "Return how messages and questions name VIEW, an automation.
Its name, or its identifier without one, on its host when another keeps
it."
  (let* ((automation (plist-get view :automation))
         (name (plist-get automation :name)))
    (concat (if (string-empty-p name) (plist-get automation :id) name)
            (if-let* ((host (plist-get view :host)))
                (format ", on %s" (drover-host-label host))
              ""))))

(defun drover-automations-details (view &optional note)
  "Return VIEW, an automation, told whole, as the list shows one on RET.
When it runs, what it runs, and how its last run went.  NOTE, a line,
tells what is missing, as when its host did not tell the whole of what
it runs."
  (let* ((automation (plist-get view :automation))
         (trigger (plist-get automation :trigger))
         (action (plist-get automation :action))
         (host (plist-get view :host))
         (text (or (plist-get action :text) ""))
         (zone (or (plist-get trigger :zone) (plist-get automation :zone)))
         (title (plist-get view :title))
         (fact (lambda (label value) (and value (format "%s: %s\n" label value))))
         (time (lambda (value) (and value (drover-automations--time-text value "%F %T %Z")))))
    (concat
     (plist-get automation :name) "\n"
     (format "Automation %s%s\n" (plist-get automation :id)
             (if-let* ((service (plist-get automation :service)))
                 (format ", of %s" service)
               ""))
     (and host
          (format "Host: %s%s\n" (drover-host-label host)
                  (if-let* ((state (and (plist-get view :stale) (drover-host-state host))))
                      (concat ", not connected: " state)
                    "")))
     (and (stringp title) (not (string-empty-p title)) (funcall fact "Session" title))
     (funcall fact "Conversation" (plist-get view :link))
     (funcall fact "Directory" (plist-get automation :directory))
     (format "Trigger: %s%s\n" (drover-automations-trigger-text trigger)
             (if zone (format " (%s)" zone) ""))
     (and (eq (plist-get automation :status) 'active)
          (funcall fact "Next run" (funcall time (plist-get automation :next))))
     (funcall fact "Expires" (funcall time (plist-get automation :expires)))
     (format "Status: %s, %d run%s\n" (drover-automations-view-status view)
             (plist-get automation :runs) (if (= (plist-get automation :runs) 1) "" "s"))
     (and (plist-get automation :last)
          (format "Last run: %s%s\n" (funcall time (plist-get automation :last))
                  (if-let* ((outcome (plist-get automation :outcome)))
                      (format ", %s" outcome)
                    "")))
     (funcall fact "Created" (funcall time (plist-get automation :created)))
     (funcall fact "Changed" (funcall time (plist-get automation :updated)))
     (and note (concat note "\n"))
     "\n"
     (pcase (plist-get action :type)
       ('code "Code:")
       ('shell "Command:")
       (_ (concat "Prompt" (and (plist-get action :to) (concat ", to " (plist-get action :to))) ":")))
     "\n" text (if (string-suffix-p "\n" text) "" "\n")
     (and (not (drover-automations-whole-p automation))
          (format "[the first %d of its %d characters]\n" (length text) (plist-get action :length)))
     (and (plist-get action :args) (format "\nGiven to the program:\n%s\n" (plist-get action :args)))
     (and (plist-get automation :state) (format "\nKept by the program:\n%s\n" (plist-get automation :state)))
     (if-let* ((output (plist-get automation :output)))
         (format "\nLast output:\n%s%s" output (if (string-suffix-p "\n" output) "" "\n"))
       "\nNo output of its last run.\n"))))

;;;; Acting on one

(defun drover-automations--local-ask (view action arguments then else)
  "Have the backend keeping VIEW's automation, of this host, do ACTION.
ARGUMENTS, THEN and ELSE are as `drover-automations-ask' takes them."
  (let* ((automation (plist-get view :automation))
         (backend (plist-get automation :backend))
         (id (plist-get automation :id))
         (act (drover-backend-property backend :automation-act))
         (settled nil))
    (cl-flet ((settle (function &rest values)
                (unless settled
                  (setq settled t)
                  (drover-with-reporting "automation"
                    (apply function values)))))
      (if (not (functionp act))
          (settle else (format "%s acts on no automation" (drover-backend-label backend)))
        (condition-case err
            (funcall act id action arguments
                     (lambda (new &optional note)
                       (let ((checked (and new (drover-automations-checked backend new))))
                         (if (and new (not checked))
                             (settle else "it told an automation that does not read")
                           (drover-automations--local-changed id checked)
                           (settle then (and checked (drover-automations-view checked))
                                   (drover-bound-line note)))))
                     (lambda (message)
                       (settle else (or (drover-bound-line (format "%s" message)) "failed"))))
          (error (settle else (drover-error-message err))))))))

(defun drover-automations-ask (view action arguments then else)
  "Have the host keeping the automation of VIEW do ACTION on it.
VIEW is as `drover-automations-view' describes it.  ACTION is `pause';
`resume'; `run', once now; `delete', for good; or `replace', with
ARGUMENTS, a plist of :name, :trigger, (:type TYPE :value LINE :zone
ZONE), :text, what it runs, and, to change when it ends, :expires, a
time as its service reads one, or nil for never: the automation so
changed is created, and VIEW's deleted.

Nothing is waited for.  THEN is called with the automation as it is
then, a view, or nil once deleted, and a note, a line or nil, telling
what did not follow, as a replacement created whose original stays;
ELSE with a line telling why it was not done.  At most one of them is
called, once.  The automations told are changed accordingly, and
`drover-automations-changed-hook' runs."
  (if (plist-get view :host)
      (progn
        (require 'drover-remote-automations)
        (drover-remote-automations-ask view action arguments then else))
    (drover-automations--local-ask view action arguments then else)))

(defun drover-automations--refuse (view action)
  "Signal a `user-error' when VIEW's automation takes no ACTION now.
As when another host keeps it, which is not connected, or grants this
host too little access."
  (when (plist-get view :host)
    (require 'drover-remote-automations)
    (when-let* ((why (drover-remote-automations-refusal view action)))
      (user-error "%s" why))))

(defun drover-automations--act (view action done failed)
  "Have VIEW's automation ACTION done, then tell so in the echo area.
DONE and FAILED are the words telling it, as \"Paused\" and \"was not
paused\"."
  (drover-automations--refuse view action)
  (let ((name (drover-automations-name view)))
    (drover-automations-ask
     view action nil
     (lambda (_view note)
       (drover-message "%s %s%s" done name (if note (concat "; " note) "")))
     (lambda (why)
       (drover-message "%s %s: %s" name failed why)))))

(defun drover-automations-toggle (view)
  "Pause the automation of VIEW, or resume it when it is paused."
  (pcase (plist-get view :status)
    ('active (drover-automations--act view 'pause "Paused" "was not paused"))
    ('paused (drover-automations--act view 'resume "Resumed" "was not resumed"))
    (_ (user-error "This automation is over: e edits it, to run again"))))

(defun drover-automations-run (view)
  "Run the automation of VIEW once now, after asking, its times as they are."
  (let ((automation (plist-get view :automation)))
    (cond
     ((eq (plist-get (plist-get automation :trigger) :type) 'event)
      (user-error "This automation runs only as its event comes"))
     ((eq (plist-get view :status) 'paused)
      (user-error "This automation is paused: p resumes it first"))
     ((not (eq (plist-get view :status) 'active))
      (user-error "This automation is over: e edits it, to run again")))
    (drover-automations--refuse view 'run)
    (when (y-or-n-p (format "Run %s now, its next runs as they are? " (drover-automations-name view)))
      (drover-automations--act view 'run "Ran" "did not run"))))

(defun drover-automations-delete (view)
  "Delete the automation of VIEW for good, after asking.
Nothing brings one back."
  (drover-automations--refuse view 'delete)
  (unless (yes-or-no-p (format "Delete the automation %s for good? " (drover-automations-name view)))
    (user-error "Abort"))
  (drover-automations--act view 'delete "Deleted" "was not deleted"))

(defun drover-automations--whole (view)
  "Return VIEW, an automation, holding the whole of what it runs.
Another host's is asked of its host, waited for.  Signal a `user-error'
when the whole cannot be had."
  (cond
   ((drover-automations-whole-p (plist-get view :automation)) view)
   ((plist-get view :host)
    (require 'drover-remote-automations)
    (let ((whole (drover-remote-automations-whole view)))
      (unless (drover-automations-whole-p (plist-get whole :automation))
        (user-error "%s runs more than %s can tell whole" (drover-automations-name view)
                    (drover-host-label (plist-get view :host))))
      whole))
   (t (user-error "%s runs %d characters, more than the %d read of it"
                  (drover-automations-name view) (plist-get view :length) drover-automations-text-limit))))

(defun drover-automations-inspect (view)
  "Show the automation of VIEW whole.
When it runs, what it runs, and how its last run went.  Another host's
is asked of its host for the whole of what it runs, waited for; told as
the list holds it when the host does not answer."
  (let* ((note nil)
         (whole (condition-case err
                    (drover-automations--whole view)
                  (user-error (setq note (drover-error-message err)) view))))
    (with-current-buffer (get-buffer-create "*drover scheduled prompt*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (drover-automations-details whole note))
        (goto-char (point-min)))
      (special-mode)
      (pop-to-buffer (current-buffer)))))

;;;; Editing one

(defvar-local drover-automations-edit--view nil
  "The automation the buffer edits, as `drover-automations-view' describes it.")

(defvar-local drover-automations-edit--expires nil
  "When the automation the buffer edits ends, as the buffer first showed it.")

(defvar-local drover-automations-edit--asked nil
  "Non-nil while the host is asked to replace the automation the buffer edits.")

(defun drover-automations-edit--label (field text)
  "Return TEXT, the label of FIELD in an edit buffer, which no edit changes.
What is typed after it is the field's, and takes nothing of the label."
  (let ((label (propertize text 'read-only t 'face 'drover-dim 'drover-automations-field field)))
    (put-text-property (1- (length label)) (length label) 'rear-nonsticky t label)
    label))

(defun drover-automations-edit--values ()
  "Return what the fields of the current edit buffer hold.
An alist (FIELD . TEXT): each field holds what follows its label, up to
the next label."
  (let ((position (point-min))
        (values nil))
    (while (< position (point-max))
      (let ((field (get-text-property position 'drover-automations-field))
            (end (or (next-single-property-change position 'drover-automations-field) (point-max))))
        (if (not field)
            (setq position end)
          (let ((next (or (text-property-not-all end (point-max) 'drover-automations-field nil)
                          (point-max))))
            (push (cons field (buffer-substring-no-properties end next)) values)
            (setq position next)))))
    (nreverse values)))

(defun drover-automations-edit--changes ()
  "Return the automation the current edit buffer tells.
As a replacement takes it: the ARGUMENTS of `drover-automations-ask'
for `replace'.  Signal a `user-error' naming the field that does not
read."
  (let* ((values (drover-automations-edit--values))
         (name (string-trim (or (alist-get 'name values) "")))
         (trigger (drover-automations-parse-trigger (or (alist-get 'trigger values) "")))
         (zone (string-trim (or (alist-get 'zone values) "")))
         (expires (string-trim (or (alist-get 'expires values) "")))
         (text (or (alist-get 'text values) "")))
    (when (string-empty-p name)
      (user-error "The automation needs a name"))
    (when (string-search "\n" name)
      (user-error "The name holds one line"))
    (unless trigger
      (user-error "The trigger reads as at TIME, every INTERVAL or cron EXPRESSION"))
    (when (string-blank-p text)
      (user-error "The automation runs nothing"))
    (append (list :name name
                  :trigger (append trigger (list :zone (and (not (string-empty-p zone)) zone)))
                  :text text)
            ;; As it was shown: its service keeps the time it holds.
            (unless (equal expires (or drover-automations-edit--expires ""))
              (list :expires (and (not (string-empty-p expires)) expires))))))

(defun drover-automations-edit-apply ()
  "Replace the automation this buffer edits with the one it tells.
Its host creates the automation told, then deletes the one edited; a
refusal leaves that one as it was, and this buffer open."
  (interactive)
  (unless drover-automations-edit--view
    (user-error "This buffer edits no automation"))
  (when drover-automations-edit--asked
    (user-error "Its host is being asked already"))
  (let ((changes (drover-automations-edit--changes))
        (view drover-automations-edit--view)
        (buffer (current-buffer)))
    (drover-automations--refuse view 'replace)
    (setq drover-automations-edit--asked t)
    (drover-automations-ask
     view 'replace changes
     (lambda (new note)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (set-buffer-modified-p nil))
         (if-let* ((window (get-buffer-window buffer t)))
             (quit-window t window)
           (kill-buffer buffer)))
       (drover-message "Replaced %s%s" (drover-automations-name (or new view))
                       (if note (concat "; " note) "")))
     (lambda (why)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (setq drover-automations-edit--asked nil)))
       (drover-message "%s was not replaced: %s" (drover-automations-name view) why)))))

(defun drover-automations-edit-cancel ()
  "Leave the automation this buffer edits as it is, and close the buffer."
  (interactive)
  (when (and (buffer-modified-p)
             (not (y-or-n-p "Leave the automation as it is, these changes lost? ")))
    (user-error "Abort"))
  (set-buffer-modified-p nil)
  (quit-window t))

(defvar-keymap drover-automations-edit-mode-map
  :doc "Keymap of `drover-automations-edit-mode'."
  "C-c C-c" #'drover-automations-edit-apply
  "C-c C-k" #'drover-automations-edit-cancel)

(define-derived-mode drover-automations-edit-mode text-mode "Automation"
  "Edit an automation: its name, when it runs and ends, and what it runs.
\\<drover-automations-edit-mode-map>\\[drover-automations-edit-apply] replaces \
the automation with the one told, \\[drover-automations-edit-cancel] leaves it as it is."
  (setq-local header-line-format
              (substitute-command-keys
               "\\<drover-automations-edit-mode-map>\\[drover-automations-edit-apply] replaces \
the automation, \\[drover-automations-edit-cancel] leaves it as it is")))

(defun drover-automations--expires-text (time)
  "Return TIME, when an automation ends, as its service reads it back, or \"\"."
  (if time
      (format-time-string "%FT%TZ" (seconds-to-time time) t)
    ""))

(defun drover-automations-edit--buffer (view)
  "Return a buffer editing VIEW, an automation.
VIEW holds the whole of what it runs."
  (let* ((automation (plist-get view :automation))
         (trigger (plist-get automation :trigger))
         (action (plist-get automation :action))
         (expires (drover-automations--expires-text (plist-get automation :expires)))
         (buffer (generate-new-buffer (format "*drover automation: %s*"
                                              (or (drover-bound-line (drover-automations-name view) 60) "")))))
    (with-current-buffer buffer
      (drover-automations-edit-mode)
      (insert (drover-automations-edit--label 'name "Name: ") (plist-get automation :name) "\n"
              (drover-automations-edit--label 'trigger "Trigger: ")
              (drover-automations-trigger-text trigger) "\n"
              (drover-automations-edit--label 'zone "Zone: ") (or (plist-get trigger :zone) "") "\n"
              (drover-automations-edit--label 'expires "Expires: ") expires "\n"
              (drover-automations-edit--label
               'text (format "--- %s ---\n"
                             (pcase (plist-get action :type)
                               ('code "The program, below this line")
                               ('shell "The command, below this line")
                               (_ "The prompt, below this line"))))
              (plist-get action :text))
      (setq drover-automations-edit--view view
            drover-automations-edit--expires expires)
      (setq buffer-undo-list nil)
      (set-buffer-modified-p nil)
      (goto-char (point-min))
      (goto-char (or (next-single-property-change (point) 'drover-automations-field) (point))))
    buffer))

(defun drover-automations-edit (view)
  "Edit the automation of VIEW in a buffer.
Its name, when it runs and ends, and what it runs.  A service updates
no automation, so the one edited replaces it: its runs are counted from
none, and what a program kept for its next run is gone, which is asked
about first for a program.  One waiting for an event cannot be
replaced: only an agent's tool creates one."
  (let ((automation (plist-get view :automation)))
    (when (eq (plist-get (plist-get automation :trigger) :type) 'event)
      (user-error "An automation waiting for an event is made by an agent's tool alone: it cannot be replaced"))
    (drover-automations--refuse view 'replace)
    (when (and (eq (plist-get (plist-get automation :action) :type) 'code)
               (not (y-or-n-p (format "Editing replaces %s: what its program kept and its %d run%s start over.  Edit it? "
                                      (drover-automations-name view) (plist-get automation :runs)
                                      (if (= (plist-get automation :runs) 1) "" "s")))))
      (user-error "Abort"))
    (pop-to-buffer (drover-automations-edit--buffer (drover-automations--whole view)))))

;;;; Reading them again while they show

(defvar drover-automations--timer nil
  "Timer reading the automations again while a window shows their list.")

(defvar drover-automations--watched nil
  "The buffers listing automations, read again while a window shows one.")

(defun drover-automations-refresh (&optional told)
  "Read every host's automations anew: this host's, and the connected hosts'.
Nothing is waited for; `drover-automations-changed-hook' runs as those
of a host turn out changed.  With TOLD, as a command asks, the echo
area tells why this host's were not read."
  (drover-automations-read
   (and told (lambda (_automations failure)
               (when failure
                 (drover-message "Automations not read: %s" failure)))))
  (when (featurep 'drover-remote)
    (require 'drover-remote-automations)
    (drover-remote-automations-refresh told)))

(defun drover-automations--shown-p (buffer)
  "Return non-nil when a window of a visible frame shows BUFFER."
  (and (buffer-live-p buffer) (get-buffer-window buffer 'visible) t))

(defun drover-automations--tick ()
  "Read the automations again while a window shows a buffer listing them.
The timer stops once none does, until `drover-automations-watch'."
  (drover-with-reporting "automations"
    (setq drover-automations--watched (seq-filter #'buffer-live-p drover-automations--watched))
    (if (and drover-automations-interval
             (seq-some #'drover-automations--shown-p drover-automations--watched))
        (drover-automations-refresh)
      (when (timerp drover-automations--timer)
        (cancel-timer drover-automations--timer))
      (setq drover-automations--timer nil))))

(defun drover-automations-watch (buffer)
  "Read the automations again and again while a window shows BUFFER.
BUFFER lists them.  Every `drover-automations-interval' seconds, from
when a window of a visible frame shows it; what lists them calls this
as a window comes to show it."
  (cl-pushnew buffer drover-automations--watched)
  (when (and drover-automations-interval
             (not (timerp drover-automations--timer))
             (drover-automations--shown-p buffer))
    (setq drover-automations--timer
          (run-at-time drover-automations-interval drover-automations-interval
                       #'drover-automations--tick))))

(defun drover-automations-unload-function ()
  "Stop reading the automations, before unloading."
  (dolist (timer (list drover-automations--timer drover-automations--soon))
    (when (timerp timer)
      (cancel-timer timer)))
  (setq drover-automations--timer nil
        drover-automations--soon nil
        drover-automations--reading nil)
  nil)

(provide 'drover-automations)
;;; drover-automations.el ends here
