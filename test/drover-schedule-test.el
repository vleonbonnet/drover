;;; drover-schedule-test.el --- Tests of prompts scheduled for later  -*- lexical-binding: t; -*-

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

;; The queue lives in a throwaway state directory; nothing is shown:
;; the session of a prompt is delivered in no window, and the list is
;; drawn only by the tests of it.  Prompts go to the fake backend, whose
;; buffers `drover-schedule-test-buffer' makes, with a process, and
;; whose :blocker and :submit read and record `drover-schedule-test-*'.
;; The time grammar is checked in a fixed US Eastern zone, across both
;; changes of daylight saving time.

;;; Code:

(require 'drover-test-helpers)
(require 'opencode)
(require 'drover-opencode)
(require 'drover-schedule)

(defvar drover-schedule-test-blocker nil
  "What the fake backend's :blocker says, nil when its buffers take a prompt.")

(defvar drover-schedule-test-submitted nil
  "Prompts the fake backend's :submit took, newest first, as (ID TEXT THEN ELSE).")

(defvar drover-schedule-test-buffers nil
  "Buffers of fake sessions, by session identifier, as an alist (ID . BUFFER).")

(defun drover-schedule-test--submit (session text then else)
  "Record TEXT submitted to SESSION, with THEN and ELSE, as :submit does."
  (push (list (drover-session-id session) text then else) drover-schedule-test-submitted))

(defun drover-schedule-test--register ()
  "Register the fake backend with buffers, :blocker and :submit."
  (drover-test-register)
  (setf (alist-get 'fake drover--backends)
        (append (list :buffer (lambda (session)
                                (let ((buffer (alist-get (drover-session-id session) drover-schedule-test-buffers
                                                         nil nil #'equal)))
                                  (and (buffer-live-p buffer) buffer)))
                      :blocker (lambda (_session) drover-schedule-test-blocker)
                      :submit #'drover-schedule-test--submit)
                (alist-get 'fake drover--backends))))

(defun drover-schedule-test--stop ()
  "Cancel the timers of the queue and of its deliveries."
  (when (drover-schedule--queue-p drover-schedule--queue)
    (maphash (lambda (_ timer) (cancel-timer timer)) (drover-schedule--queue-timers drover-schedule--queue))
    (maphash (lambda (_ run)
               (when-let* ((timer (plist-get run :timer)))
                 (cancel-timer timer)))
             (drover-schedule--queue-active drover-schedule--queue))))

(defmacro drover-schedule-test-state (&rest body)
  "Run BODY with an empty queue, read, in a fresh state directory.
The fake backend serves `drover-test-sessions' with buffers, no event
is defined, no former file read, nothing displayed, nor the list
drawn.  Buffers of sessions BODY makes are killed."
  (declare (indent 0) (debug t))
  `(drover-test-with-backend nil
                             (drover-test-with-engines
                              (drover-test-register-engine 'claude-code :directory #'ignore)
                              (drover-test-register-engine 'opencode :directory #'ignore)
                              (drover-test-with-state
                               (let ((drover-schedule--queue (drover-schedule--queue-make :loaded t))
                                     (drover-schedule--triggers nil)
                                     (drover-schedule--held (make-hash-table :test #'equal))
                                     (drover-schedule-former-files nil)
                                     (drover-schedule-display-function #'ignore)
                                     (drover-schedule-test-blocker nil)
                                     (drover-schedule-test-submitted nil)
                                     (drover-schedule-test-buffers nil))
                                 (drover-schedule-test--register)
                                 (unwind-protect
                                     (cl-letf (((symbol-function 'drover-schedule--refresh) #'ignore))
                                       ,@body)
                                   (drover-schedule-test--stop)
                                   (dolist (entry drover-schedule-test-buffers)
                                     (when (buffer-live-p (cdr entry))
                                       (kill-buffer (cdr entry))))))))))

(defun drover-schedule-test-reload ()
  "Forget the queue, then read it again from its file and arm its timers."
  (drover-schedule-test--stop)
  (setq drover-schedule--queue (drover-schedule--queue-make))
  (drover-schedule--start))

(defun drover-schedule-test-target (&optional engine-id)
  "Return a target in the fake backend, of conversation ENGINE-ID."
  (list :link (concat "agent-session:claude-code/" (or engine-id "fixture-session"))
        :backend 'fake :directory temporary-file-directory :title "Scheduler fixture"))

(defun drover-schedule-test-job ()
  "Schedule a prompt an hour ahead for the fixture's target."
  (drover-schedule-add (drover-schedule-test-target) (time-add (current-time) 3600) "check"))

(defun drover-schedule-test-session (&rest properties)
  "Serve the fixture's session, of `claude-code', with PROPERTIES, and return it."
  (let ((session (apply #'drover-test-session "fixture"
                        (append properties (list :engine 'claude-code :engine-id "fixture-session")))))
    (drover-test-serve (cons session (seq-remove (lambda (other) (equal (drover-session-id other) "fixture"))
                                                 drover-test-sessions)))
    session))

(defun drover-schedule-test-buffer (&optional id)
  "Return a buffer of fake session ID, \"fixture\" by default, with a process.
The process, a pipe, holds four file descriptors until the buffer is
killed."
  (let* ((id (or id "fixture"))
         (buffer (generate-new-buffer (concat " *schedule " id "*"))))
    (setf (alist-get id drover-schedule-test-buffers nil nil #'equal) buffer)
    (with-current-buffer buffer
      (make-pipe-process :name (concat "schedule-" id) :buffer buffer :noquery t)
      (setq-local drover-session-at-point-function (lambda () (drover-find 'fake id))))
    buffer))

;;;; The time grammar

(defconst drover-schedule-test-zone "EST5EDT,M3.2.0,M11.1.0"
  "US Eastern rules, so the time tests do not depend on the machine's zone.")

(defun drover-schedule-test-now (&optional hour day month year)
  "Return HOUR:00 on DAY MONTH YEAR in the test zone, Saturday 31 October 2026 14:00 by default."
  (encode-time (list 0 0 (or hour 14) (or day 31) (or month 10) (or year 2026) nil -1
                     drover-schedule-test-zone)))

(defun drover-schedule-test-parse (text &optional now)
  "Return TEXT parsed at NOW as \"YYYY-MM-DD HH:MM\" in the test zone, or the event or nil."
  (let ((when (drover-schedule-parse-time text (or now (drover-schedule-test-now))
                                          drover-schedule-test-zone)))
    (if (and when (not (symbolp when)))
        (format-time-string "%F %R" when drover-schedule-test-zone)
      when)))

(defmacro drover-schedule-test-with-restarts (&rest body)
  "Run BODY with the events of restarts defined, as a configuration does."
  (declare (indent 0) (debug t))
  `(let ((drover-schedule--triggers nil))
     (drover-schedule-define-trigger 'opencode-restart "OpenCode restart")
     (drover-schedule-define-trigger 'emacs-restart "Emacs restart")
     ,@body))

(ert-deftest drover-schedule-test-parse-delays ()
  "Minutes and hours elapse; days and weeks keep the clock time across the DST change of 1 November."
  (dolist (case '(("in 90m" "2026-10-31 15:30") ("in 55m" "2026-10-31 14:55")
                  ("in 2 hours" "2026-10-31 16:00") ("in 8h" "2026-10-31 22:00")
                  ("in 24h" "2026-11-01 13:00") ("in an hour" "2026-10-31 15:00")
                  ("in 3d" "2026-11-03 14:00") ("in 7 days" "2026-11-07 14:00")
                  ("in 1 week" "2026-11-07 14:00") ("in 2wks" "2026-11-14 14:00")
                  ("  IN   3D " "2026-11-03 14:00") ("in 5 mins" "2026-10-31 14:05")))
    (should (equal (drover-schedule-test-parse (car case)) (cadr case)))))

(ert-deftest drover-schedule-test-parse-days ()
  "Days default to 9:00; weekdays and dates are their next occurrence, today included while ahead."
  (dolist (case '(("tomorrow" "2026-11-01 09:00") ("tomorrow 9am" "2026-11-01 09:00")
                  ("tomorrow evening" "2026-11-01 18:00") ("tomorrow at noon" "2026-11-01 12:00")
                  ("tomorrow night" "2026-11-01 21:00") ("Tomorrow at 5:30PM" "2026-11-01 17:30")
                  ("on monday morning" "2026-11-02 09:00") ("monday 9am" "2026-11-02 09:00")
                  ("mon at 17:30" "2026-11-02 17:30") ("thurs afternoon" "2026-11-05 14:00")
                  ("saturday 3pm" "2026-10-31 15:00") ("saturday 1pm" "2026-11-07 13:00")
                  ("saturday" "2026-11-07 09:00") ("9am tomorrow" "2026-11-01 09:00")
                  ("5pm on friday" "2026-11-06 17:00") ("on 11/4 2pm" "2026-11-04 14:00")
                  ("11/4" "2026-11-04 09:00") ("10/31 3pm" "2026-10-31 15:00")
                  ("on 10/31 1pm" "2027-10-31 13:00") ("2/29" "2028-02-29 09:00")
                  ("11/4/2027 2pm" "2027-11-04 14:00") ("12/31 11:59pm" "2026-12-31 23:59")))
    (should (equal (drover-schedule-test-parse (car case)) (cadr case)))))

(ert-deftest drover-schedule-test-parse-times ()
  "A time alone is today, or tomorrow once past; tonight is today at 21:00."
  (dolist (case '(("at 17:30" "2026-10-31 17:30") ("at 5pm" "2026-10-31 17:00")
                  ("5pm" "2026-10-31 17:00") ("at 1pm" "2026-11-01 13:00")
                  ("at 12am" "2026-11-01 00:00") ("at 12pm" "2026-11-01 12:00")
                  ("at 0:30" "2026-11-01 00:30") ("evening" "2026-10-31 18:00")
                  ("morning" "2026-11-01 09:00") ("at 2 pm" "2026-11-01 14:00")
                  ("tonight" "2026-10-31 21:00")))
    (should (equal (drover-schedule-test-parse (car case)) (cadr case))))
  ;; An explicit day can be past; the reader refuses it.
  (let ((now (drover-schedule-test-now 22)))
    (dolist (text '("tonight" "today" "today 9am" "11/4/2025"))
      (should-not (time-less-p now (drover-schedule-parse-time text now drover-schedule-test-zone)))))
  (should (equal (drover-schedule-test-parse "today 3pm") "2026-10-31 15:00")))

(ert-deftest drover-schedule-test-parse-events-and-refusals ()
  "Events defined are read by their label; anything ambiguous or malformed is nil rather than a guess."
  (should-not (drover-schedule-test-parse "after OpenCode restart"))
  (drover-schedule-test-with-restarts
    (should (eq (drover-schedule-test-parse "after OpenCode restart") 'opencode-restart))
    (should (eq (drover-schedule-test-parse "after the next emacs restart") 'emacs-restart))
    (should (eq (drover-schedule-test-parse "AFTER the  Emacs   Restart") 'emacs-restart))
    (dolist (text '("" "someday" "next monday" "9" "tomorrow 9" "in 3" "in three days" "in 3 fortnights"
                    "13:60" "25:00" "0am" "13pm" "2/30" "13/1" "2/29/2027" "after reboot" "tonight 11pm"
                    "monday 9am please" "at" "on" "in 2h30m" "11/4 2pm 2027" "noon tomorrow tomorrow"
                    "after the" "after"))
      (should-not (drover-schedule-test-parse text)))))

(ert-deftest drover-schedule-test-parse-nonexistent-local-time ()
  "A clock time the spring DST change skips is refused; elapsed and calendar delays still resolve."
  (let ((now (drover-schedule-test-now 12 13 3 2027)))
    (should-not (drover-schedule-test-parse "tomorrow 2:30am" now))
    (should (equal (drover-schedule-test-parse "tomorrow 3:30am" now) "2027-03-14 03:30"))
    (should (equal (drover-schedule-test-parse "in 1d" now) "2027-03-14 12:00"))
    (should (equal (drover-schedule-test-parse "in 24h" now) "2027-03-14 13:00"))))

(ert-deftest drover-schedule-test-parse-utc ()
  "The zone argument decides the calendar; nil means the local zone."
  (let ((now (encode-time (list 0 0 23 31 10 2026 nil nil t))))
    (should (equal (format-time-string "%F %R" (drover-schedule-parse-time "at 17:30" now t) t)
                   "2026-11-01 17:30"))
    (should (equal (format-time-string "%F %R" (drover-schedule-parse-time "tomorrow" now t) t)
                   "2026-11-01 09:00")))
  (let ((now (current-time)))
    (should (time-equal-p (drover-schedule-parse-time "in 90m" now) (time-add now 5400)))))

(ert-deftest drover-schedule-test-describe ()
  "Times show the weekday and date, with the year only when it differs."
  (drover-schedule-test-with-restarts
    (let ((now (drover-schedule-test-now)))
      (should (equal (drover-schedule-describe
                      (drover-schedule-parse-time "monday morning" now drover-schedule-test-zone)
                      now drover-schedule-test-zone)
                     "Mon 2 Nov 09:00"))
      (should (equal (drover-schedule-describe
                      (drover-schedule-parse-time "10/31 1pm" now drover-schedule-test-zone)
                      now drover-schedule-test-zone)
                     "Sun 31 Oct 2027 13:00"))
      (should (equal (drover-schedule-describe 'opencode-restart now) "after the next OpenCode restart"))
      (should (equal (drover-schedule-describe 'undefined now) "after the next undefined"))
      (should (equal (drover-schedule-describe 'turn-end now) "after the running turn")))))

(ert-deftest drover-schedule-test-read-when-asks-again ()
  "Unreadable and past input is refused with the reason, and read again."
  (let ((inputs '("in 3x" "11/4/2020" "when turn ends" "in 2h")) prompts defaults)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt _table _pred _require _initial _history default &optional _inherit)
                 (push prompt prompts) (push default defaults) (pop inputs))))
      (let ((chosen (drover-schedule-read-when)))
        (should (equal (nth 1 chosen) "in 2h"))
        (should (time-less-p (nth 2 chosen) (car chosen)))
        (should (time-equal-p (car chosen) (time-add (nth 2 chosen) 7200)))))
    (setq prompts (nreverse prompts))
    (should (equal (car prompts) "Send when: "))
    (should (string-match-p "cannot read “in 3x” as a time" (nth 1 prompts)))
    (should (string-match-p "Wed 4 Nov 2020 09:00 is past" (nth 2 prompts)))
    (should (string-match-p "no turn is running" (nth 3 prompts)))
    (should (equal (delete-dups defaults) '("in 24h")))))

(ert-deftest drover-schedule-test-read-when-defaults ()
  "Empty input takes the default: the running turn's end when there is one, else a day."
  (drover-schedule-test-with-restarts
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "")))
      (should (eq (car (drover-schedule-read-when t)) 'turn-end))
      (let ((chosen (drover-schedule-read-when)))
        (should (equal (nth 1 chosen) "in 24h"))
        (should (time-equal-p (car chosen) (time-add (nth 2 chosen) 86400)))))
    (let (table)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _) (setq table collection) "after Emacs restart")))
        (should (eq (car (drover-schedule-read-when t)) 'emacs-restart)))
      (should (equal (all-completions "" table)
                     '("when turn ends" "in 24h" "in 55m" "in 8h" "in 7 days"
                       "after OpenCode restart" "after Emacs restart")))
      (should (eq (completion-metadata-get (completion-metadata "" table nil) 'annotation-function)
                  'drover-schedule--annotate)))))

(ert-deftest drover-schedule-test-preview ()
  "The minibuffer shows what the input, or the default when empty, resolves to."
  (drover-schedule-test-with-restarts
    (should (string-match-p "\\`  → [A-Z][a-z][a-z] " (drover-schedule--annotate "in 24h")))
    (should (equal (drover-schedule--annotate "after Emacs restart") "  → after the next Emacs restart"))
    (let ((drover-schedule--turn t))
      (should (equal (drover-schedule--preview-text "when turn ends") "→ after the running turn")))
    (should (equal (drover-schedule--preview-text "when turn ends") "not a time"))
    (with-temp-buffer
      (cl-letf (((symbol-function 'minibuffer-contents-no-properties) #'buffer-string)
                ((symbol-function 'minibuffer-prompt-end) #'point-min))
        (let ((drover-schedule--default "after OpenCode restart"))
          (drover-schedule--preview)
          (should (string-match-p "after the next OpenCode restart"
                                  (overlay-get drover-schedule--preview-overlay 'after-string)))
          (insert "in 3x")
          (drover-schedule--preview)
          (should (string-match-p "not a time" (overlay-get drover-schedule--preview-overlay 'after-string)))
          (erase-buffer)
          (insert "11/4/2020")
          (drover-schedule--preview)
          (should (string-match-p "is past" (overlay-get drover-schedule--preview-overlay 'after-string))))))))

;;;; Where a prompt goes

(ert-deftest drover-schedule-test-target ()
  "A session's buffer names its conversation; a list, another buffer or an unknown conversation cannot."
  (drover-schedule-test-state
    (drover-schedule-test-session)
    (let ((buffer (drover-schedule-test-buffer)))
      (with-current-buffer buffer
        (should (equal (drover-schedule-target)
                       (list :link "agent-session:claude-code/fixture-session" :backend 'fake
                             :directory default-directory :title (buffer-name)))))
      (should (equal (plist-get (drover-schedule-target buffer) :title) (buffer-name buffer)))
      ;; Not from a list, nor a buffer showing a session it is not.
      (with-temp-buffer
        (setq-local drover-session-at-point-function (lambda () (drover-find 'fake "fixture")))
        (should-error (drover-schedule-target) :type 'user-error)
        (setq-local drover-view-p t)
        (should-error (drover-schedule-target) :type 'user-error))
      ;; A conversation whose identifier is not known yet cannot be scheduled for.
      (drover-schedule-test-session :engine-id nil)
      (setf (drover-session-engine-id (car drover-test-sessions)) nil)
      (should-error (drover-schedule-target buffer) :type 'user-error))))

;;;; Scheduling from a session's buffer

(defun drover-schedule-test-chosen (&optional when)
  "Return a `drover-schedule-read-when' result for WHEN, an hour ahead by default."
  (let ((now (current-time)))
    (list (or when (time-add now 3600)) (if (and when (symbolp when)) "after Emacs restart" "in 1h") now)))

(defmacro drover-schedule-test-opencode (input &rest body)
  "Run BODY in a fake OpenCode session buffer whose prompt holds INPUT after a transcript."
  (declare (indent 1))
  `(with-temp-buffer
     (setq major-mode 'opencode-session-mode)
     (setq-local opencode-session-status 'idle)
     (setq-local opencode--attachments nil)
     (drover-prompt-define 'schedule #'drover-opencode-schedule-input)
     (insert "transcript\n> ")
     (let ((pmark (point)))
       (insert ,input)
       (cl-letf (((symbol-function 'opencode-pmark) (lambda () pmark))
                 ((symbol-function 'get-buffer-process) (lambda (_) 'process))
                 ((symbol-function 'drover-schedule-target)
                  (lambda (&optional _) (drover-schedule-test-target))))
         ,@body))))

(ert-deftest drover-schedule-test-session-input ()
  "An OpenCode session's input is scheduled, then cleared; one outcome is told."
  (drover-schedule-test-state
    (drover-schedule-test-opencode "  check the build\n"
      (let (logged)
        (cl-letf (((symbol-function 'drover-schedule-read-when)
                   (lambda (&optional _) (drover-schedule-test-chosen)))
                  ((symbol-function 'read-string) (lambda (&rest _) (ert-fail "The input is the prompt")))
                  ((symbol-function 'message)
                   (lambda (format &rest args)
                     (when (and format message-log-max) (push (apply #'format-message format args) logged)))))
          (call-interactively #'drover-schedule-prompt))
        (should (equal (buffer-string) "transcript\n> "))
        (let ((job (car (drover-schedule--jobs))))
          (should (equal (plist-get job :prompt) "check the build"))
          (should (equal (plist-get job :instruction) "in 1h"))
          (should (eq (plist-get job :backend) 'fake))
          (should-not (plist-get job :options)))
        (should (= 1 (length logged)))
        (should (string-prefix-p "Scheduled \"check the build\" for " (car logged)))))))

(ert-deftest drover-schedule-test-session-reads-empty-prompt ()
  "Without input, or in another front end, the prompt is read; a blank one is refused."
  (drover-schedule-test-state
    (drover-schedule-test-opencode "   "
      (cl-letf (((symbol-function 'drover-schedule-read-when)
                 (lambda (&optional _) (drover-schedule-test-chosen)))
                ((symbol-function 'read-string) (lambda (&rest _) " from the minibuffer ")))
        (drover-schedule-prompt))
      (should (equal (plist-get (car (drover-schedule--jobs)) :prompt) "from the minibuffer"))
      (should (equal (buffer-string) "transcript\n>    ")))
    (drover-schedule-test-session)
    (with-current-buffer (drover-schedule-test-buffer)
      (cl-letf (((symbol-function 'drover-schedule-read-when)
                 (lambda (&optional turn) (should-not turn) (drover-schedule-test-chosen)))
                ((symbol-function 'read-string) (lambda (&rest _) "terminal prompt")))
        (drover-schedule-prompt))
      (should (equal (plist-get (car (drover-schedule--jobs)) :prompt) "terminal prompt"))
      (cl-letf (((symbol-function 'drover-schedule-read-when) (lambda (&optional _) (drover-schedule-test-chosen)))
                ((symbol-function 'read-string) (lambda (&rest _) "  ")))
        (should-error (drover-schedule-prompt) :type 'user-error))
      (should (= 2 (length (drover-schedule--jobs)))))))

(ert-deftest drover-schedule-test-session-turn-end ()
  "While an OpenCode turn runs, its end is offered and queues the input through opencode.el, outside the queue."
  (drover-schedule-test-state
    (dolist (input '("follow up" ""))
      (drover-schedule-test-opencode input
        (setq-local opencode-session-status 'busy)
        (let (queued offered)
          (cl-letf (((symbol-function 'drover-schedule-read-when)
                     (lambda (&optional turn) (setq offered turn) (drover-schedule-test-chosen 'turn-end)))
                    ((symbol-function 'read-string) (lambda (&rest _) "typed later"))
                    ((symbol-function 'opencode-queue-input)
                     (lambda () (setq queued (list (point) nil (buffer-string))))))
            (goto-char (point-min))
            (drover-schedule-prompt))
          (should offered)
          (should (= (car queued) (point-max)))
          (should (equal (nth 2 queued) (concat "transcript\n> " (if (equal input "") "typed later" input))))
          (should-not (drover-schedule--jobs)))))))

(ert-deftest drover-schedule-test-session-attachments ()
  "Input attaching files is refused and kept, since a scheduled prompt carries text only."
  (drover-schedule-test-state
    (drover-schedule-test-opencode "with a file"
      (setq-local opencode--attachments '((:file "/tmp/x")))
      (cl-letf (((symbol-function 'drover-schedule-read-when) (lambda (&optional _) (drover-schedule-test-chosen))))
        (should-error (drover-schedule-prompt) :type 'user-error))
      (should (equal (buffer-string) "transcript\n> with a file"))
      (should-not (drover-schedule--jobs)))))

(ert-deftest drover-schedule-test-session-event ()
  "An event chosen as the time is waited for, asked for, and the input cleared."
  (drover-schedule-test-state
    (let ((requested 0))
      (drover-schedule-define-trigger 'emacs-restart "Emacs restart"
                                      :request (lambda () (cl-incf requested) "agent:emacs-restart"))
      (drover-schedule-test-opencode "verify"
        (cl-letf (((symbol-function 'drover-schedule-read-when)
                   (lambda (&optional _) (drover-schedule-test-chosen 'emacs-restart))))
          (drover-schedule-prompt))
        (let ((job (car (drover-schedule--jobs))))
          (should (drover-schedule--waiting-p job "agent:emacs-restart"))
          (should (equal (plist-get job :prompt) "verify"))
          (should (equal (plist-get job :instruction) "after Emacs restart")))
        (should (= requested 1))
        (should (= (drover-schedule-waiting-count "agent:emacs-restart") 1))
        (should (equal (buffer-string) "transcript\n> "))))))

;;;; Scheduling drover's prompt

(defun drover-schedule-test-model (&rest engines)
  "Return a fixture model ENGINES run."
  (drover-model-create :provider-id "openai" :provider-name "OpenAI" :id "gpt-5.5" :name "GPT-5.5"
                       :variants '((low) (high)) :variants-known t :engines engines))

(defmacro drover-schedule-test-prompt (model &rest body)
  "Run BODY in drover's prompt holding an Org prompt with explicit options and MODEL."
  (declare (indent 1))
  `(let* ((drover-prompt-buffer-name " *drover schedule test*")
          (prompt-buf (drover-prompt-buffer t))
          (session (drover-schedule-test-session :title "Scheduler fixture"))
          (target-buf (drover-schedule-test-buffer))
          picked)
     (unwind-protect
         (with-current-buffer prompt-buf
           (insert "Look:\n#+begin_src sh\nls\n#+end_src\n")
           (setq drover-prompt-picked-agent "plan"
                 drover-prompt-picked-model ,model
                 drover-prompt-picked-variant 'high)
           (cl-letf (((symbol-function 'drover-schedule-read-when)
                      (lambda (&optional turn) (should-not turn) (drover-schedule-test-chosen)))
                     ((symbol-function 'drover-prompt-read-target)
                      (lambda (_prompt &rest keys) (setq picked keys) session)))
             ,@body))
       (ignore target-buf)
       (when (buffer-live-p prompt-buf) (kill-buffer prompt-buf)))))

(ert-deftest drover-schedule-test-prompt-action ()
  "drover's prompt schedules through `drover-schedule-prompt', OpenCode buffers their input."
  (let ((drover-prompt-buffer-name " *drover schedule action*"))
    (unwind-protect
        (let ((buffer (drover-prompt-buffer t)))
          (should (eq (alist-get 'schedule (buffer-local-value 'drover-prompt-actions buffer))
                      #'drover-schedule-prompt))
          (dolist (action '(send clear attach agent model effort directory copy-block open-link))
            (should (drover-prompt-defines-p buffer action))))
      (when-let* ((buffer (get-buffer " *drover schedule action*")))
        (kill-buffer buffer))))
  (should (eq (alist-get 'schedule drover-opencode--prompt-actions) #'drover-opencode-schedule-input)))

(ert-deftest drover-schedule-test-prompt-buffer ()
  "The prompt's Markdown goes to an existing session with its explicit options, then the prompt closes."
  (drover-schedule-test-state
    (let ((model (drover-schedule-test-model 'claude-code)))
      (drover-schedule-test-prompt model
        (drover-schedule-prompt)
        (should (equal picked '(:existing-only t :options-menu t)))
        (should-not (buffer-live-p prompt-buf))
        (let ((job (car (drover-schedule--jobs))))
          (should (equal (plist-get job :prompt) "Look:\n```sh\nls\n```"))
          (should (equal (plist-get job :link) "agent-session:claude-code/fixture-session"))
          (should (equal (plist-get job :options) (list :agent "plan" :model model :variant 'high))))
        ;; The model survives the file, as the data it is made of.
        (with-temp-buffer
          (insert-file-contents (drover-schedule-file))
          (should-not (search-forward "#s(drover-model" nil t)))
        (drover-schedule-test-reload)
        (let ((options (plist-get (car (drover-schedule--jobs)) :options)))
          (should (drover-model-p (plist-get options :model)))
          (should (equal (drover-model-label (plist-get options :model)) (drover-model-label model))))))))

(ert-deftest drover-schedule-test-prompt-attachments ()
  "A prompt with attachments is refused and kept, since a scheduled prompt carries text only."
  (drover-schedule-test-state
    (drover-schedule-test-prompt nil
      (goto-char (point-max))
      (insert (drover-prompt-attachment-label "`notes.txt`" 'opencode '(:file ((uri . "file:///tmp/notes.txt")))))
      (let ((text (buffer-string)))
        (should-error (drover-schedule-prompt) :type 'user-error)
        (should (equal (buffer-string) text))
        (should-not picked)
        (should-not (drover-schedule--jobs))))))

(ert-deftest drover-schedule-test-prompt-region ()
  "With an active region, only the region is scheduled, and the rest of the prompt stays."
  (drover-schedule-test-state
    (drover-schedule-test-prompt nil
      (erase-buffer)
      (insert "first part\nsecond part\n")
      (let ((transient-mark-mode t))
        (goto-char (point-min))
        (set-mark (point))
        (forward-line 1)
        (activate-mark)
        (drover-schedule-prompt))
      (should (buffer-live-p prompt-buf))
      (should (equal (buffer-string) "second part\n"))
      (should-not mark-active)
      (should (equal (plist-get (car (drover-schedule--jobs)) :prompt) "first part")))))

(ert-deftest drover-schedule-test-prompt-buffer-incompatible-model ()
  "An incompatible choice is refused, preserving the prompt and its choices."
  (drover-schedule-test-state
    (drover-schedule-test-prompt (drover-schedule-test-model 'opencode)
      (should-error (drover-schedule-prompt) :type 'user-error)
      (should (buffer-live-p prompt-buf))
      (should drover-prompt-picked-model)
      (should-not (drover-schedule--jobs)))))

(ert-deftest drover-schedule-test-prompt-buffer-empty ()
  "An empty prompt reads the text to send; no explicit option stores none."
  (drover-schedule-test-state
    (drover-schedule-test-prompt nil
      (erase-buffer)
      (setq drover-prompt-picked-agent nil drover-prompt-picked-variant nil)
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "read instead")))
        (drover-schedule-prompt))
      (should-not (buffer-live-p prompt-buf))
      (let ((job (car (drover-schedule--jobs))))
        (should (equal (plist-get job :prompt) "read instead"))
        (should-not (plist-get job :options))))))

;;;; Records and the file

(ert-deftest drover-schedule-test-options-validity ()
  "Stored options must be choices the delivery can apply; a host may be named."
  (let ((job (append (list :id "x" :due 1.0 :prompt "p" :status 'pending)
                     (drover-schedule-test-target))))
    (should (drover-schedule-job-valid-p job))
    (should (drover-schedule-job-valid-p
             (append job (list :options (list :agent "plan" :model (drover-schedule-test-model 'opencode)
                                              :variant 'high)))))
    (should-not (drover-schedule-job-valid-p (append job '(:options (:model "gpt-5.5")))))
    (should-not (drover-schedule-job-valid-p (append job '(:options (:agent plan)))))
    (should-not (drover-schedule-job-valid-p (append job '(:options (:variant "high")))))
    (should (drover-schedule-job-valid-p (plist-put (copy-sequence job) :link "agent-session://aiur/codex/r1")))
    (should-not (drover-schedule-job-valid-p (plist-put (copy-sequence job) :link "agent-session:nothing")))
    (should-not (drover-schedule-job-valid-p (plist-put (copy-sequence job) :backend nil)))
    ;; An event not defined still names one: the prompt waits for it.
    (should (drover-schedule-job-valid-p
             (append (list :id "y" :due nil :after "key" :trigger 'later :prompt "p" :status 'pending)
                     (drover-schedule-test-target))))))

(defconst drover-schedule-test-former
  "(:version 1 :jobs ((:id \"BEE7A6B2-E54B-4478-83A5-E0128333FD57\" :due 1793408400.0 :prompt \"Scheduled prompt: check\" :instruction \"in 2h\" :created 1793029983.533437 :status sent :error nil :sent-at 1793408401.473811 :link \"agent-session:opencode/ses_e8733d22bffetaOlm1T2B2Q5o5\" :frontend opencode :directory \"/Users/val/\" :title \"*opencode: one*\") (:id \"pending-ide\" :due 4102444800.0 :prompt \"later\" :instruction \"in 7 days\" :created 1793029983.0 :status pending :link \"agent-session:claude-code/48d12bd1-15e6-44a6-a7a3-271cda186c41\" :frontend ide :directory \"/work/\" :title \"*claude* two\") (:id \"waiting\" :due nil :after \"opencode:server\" :trigger opencode-restart :prompt \"after\" :instruction \"after OpenCode restart\" :created 1793029983.0 :status pending :error nil :sent-at nil :link \"agent-session:opencode/ses_eba979e63ffeBx0KYpNaHT1YON\" :frontend opencode :directory \"/Users/val/\" :title \"*opencode: three*\") (:id \"modelled\" :due 4102444800.0 :prompt \"p\" :instruction \"x\" :created 1.0 :status sending :error nil :sent-at nil :options (:agent nil :model #s(drover-model \"stale\") :variant max) :link \"agent-session:codex/r1\" :frontend agent-shell :directory \"/work/\" :title \"shell\")))"
  "A queue as an earlier configuration wrote it, its first prompt the user's own.")

(ert-deftest drover-schedule-test-former-file ()
  "A queue of an earlier configuration joins drover's once, nothing lost, and its file is moved aside."
  (drover-schedule-test-state
    (let ((former (expand-file-name "agent/scheduled-prompts.eld" drover-state-directory)))
      (drover-test-write former drover-schedule-test-former)
      (let ((drover-schedule-former-files (list former)))
        ;; drover's queue has one of its prompts already, as it saved it last.
        (setf (drover-schedule--queue-jobs drover-schedule--queue)
              (list (append (list :id "pending-ide" :due 4102444800.0 :prompt "kept as drover saved it"
                                  :status 'cancelled :error nil :sent-at nil)
                            (drover-schedule-test-target))))
        (drover-schedule--save)
        (drover-schedule-test-reload)
        (let ((jobs (drover-schedule--jobs)))
          (should (equal (mapcar (lambda (job) (plist-get job :id)) jobs)
                         '("pending-ide" "BEE7A6B2-E54B-4478-83A5-E0128333FD57" "waiting" "modelled")))
          (should (equal (plist-get (car jobs) :prompt) "kept as drover saved it"))
          (let ((sent (nth 1 jobs)) (waiting (nth 2 jobs)) (modelled (nth 3 jobs)))
            (should (eq (plist-get sent :backend) 'opencode))
            (should-not (plist-member sent :frontend))
            (should (eq (plist-get sent :status) 'sent))
            (should (drover-schedule--waiting-p waiting "opencode:server"))
            (should (eq (plist-get waiting :trigger) 'opencode-restart))
            (should (eq (plist-get modelled :backend) 'agent-shell))
            ;; A model that does not read goes with its variant; the job stays.
            (should (equal (plist-get modelled :options) '(:agent nil :model nil :variant nil)))
            ;; It may have gone: it is looked for before it goes again.
            (should (eq (plist-get modelled :status) 'pending))
            (should (numberp (plist-get modelled :uncertain)))))
        (should-not (file-exists-p former))
        (should (file-exists-p (concat former ".migrated")))
        ;; Saved in drover's file, of its version, read alone next time.
        (drover-schedule-test-reload)
        (should (= 4 (length (drover-schedule--jobs))))
        (with-temp-buffer
          (insert-file-contents (drover-schedule-file))
          (should (search-forward "(:version 2" nil t)))))))

(ert-deftest drover-schedule-test-former-file-unreadable ()
  "A former queue that does not read stays where it is, told of, and drover's queue goes on."
  (drover-schedule-test-state
    (let ((former (expand-file-name "agent/scheduled-prompts.eld" drover-state-directory))
          (warned nil))
      (drover-test-write former "(:version 1 :jobs ((:id \"bad\")))")
      (let ((drover-schedule-former-files (list former)))
        (cl-letf (((symbol-function 'drover-warn) (lambda (&rest args) (push args warned))))
          (drover-schedule-test-reload))
        (should warned)
        (should-not (drover-schedule--jobs))
        (should (file-exists-p former))))))

(ert-deftest drover-schedule-test-roundtrip-and-recovery ()
  "Prompts Emacs stopped while opening their session go again; one it stopped while submitting may have gone."
  (drover-schedule-test-state
    (let ((job (drover-schedule-test-job)))
      (setf (plist-get job :due) (- (float-time) 60) (plist-get job :status) 'waiting)
      (drover-schedule--save)
      (drover-schedule-test-reload)
      (should (eq (plist-get (car (drover-schedule--jobs)) :status) 'pending))
      (should-not (plist-get (car (drover-schedule--jobs)) :uncertain))
      (should (= 1 (hash-table-count (drover-schedule--timers))))
      (drover-schedule--start)
      (should (= 1 (hash-table-count (drover-schedule--timers))))
      (setf (plist-get (car (drover-schedule--jobs)) :status) 'sending)
      (drover-schedule--save)
      (drover-schedule-test-reload)
      (let ((job (car (drover-schedule--jobs))))
        (should (eq (plist-get job :status) 'pending))
        (should (numberp (plist-get job :uncertain)))
        ;; Saved by a drover keeping no time: it began to be sent once due, at the earliest.
        (should (= (plist-get job :run-at) (plist-get job :due)))
        (should (gethash (plist-get job :id) (drover-schedule--timers)))))))

(ert-deftest drover-schedule-test-corrupt-file ()
  "A queue that does not read is neither replaced nor added to; restoring tells it on one line."
  (drover-schedule-test-state
    (let ((content "(:version 2 :jobs ((:id \"bad\")))")
          (reported nil))
      (drover-test-write (drover-schedule-file) content)
      (setq drover-schedule--queue (drover-schedule--queue-make))
      (should-error (drover-schedule-load))
      (should-not (drover-schedule--queue-loaded drover-schedule--queue))
      (should-error (drover-schedule--save))
      (should-error (drover-schedule-test-job))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args) (push (apply #'format format args) reported))))
        (should-not (drover-schedule-restore)))
      (should (= 1 (length reported)))
      (should (string-prefix-p "Drover scheduled prompts: error: Invalid queue" (car reported)))
      (with-temp-buffer
        (insert-file-contents (drover-schedule-file))
        (should (equal (buffer-string) content))))))

(ert-deftest drover-schedule-test-stale-queue ()
  "A queue another version of drover made is made anew, from the file."
  (drover-schedule-test-state
    (drover-schedule-test-job)
    (let ((messages nil))
      (setq drover-schedule--queue (record 'drover-schedule--queue 'old-layout nil t nil nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args) (push (apply #'format format args) messages))))
        (should (= 1 (length (drover-schedule--jobs))))
        (drover-schedule--start))
      (should (equal (plist-get (car (drover-schedule--jobs)) :prompt) "check"))
      (should (member "Drover: the queue of scheduled prompts made by another version of drover, made anew"
                      messages)))))

(ert-deftest drover-schedule-test-latency-catch-up ()
  "A prompt for a time that passed while it was read goes at once."
  (drover-schedule-test-state
    (let ((job (drover-schedule-add (drover-schedule-test-target)
                                    (time-subtract (current-time) 10) "check" "in ten seconds"
                                    (time-subtract (current-time) 20))))
      (should (eq (plist-get job :status) 'pending))
      (should (= 1 (hash-table-count (drover-schedule--timers))))
      (should-error (drover-schedule-add (drover-schedule-test-target) (time-subtract (current-time) 10) "late")))))

(ert-deftest drover-schedule-test-save-before-arm ()
  "A prompt that could not be saved is not scheduled."
  (drover-schedule-test-state
    (cl-letf (((symbol-function 'drover-schedule--save) (lambda () (error "Disk unavailable"))))
      (should-error (drover-schedule-test-job)))
    (should-not (drover-schedule--jobs))
    (should (= 0 (hash-table-count (drover-schedule--timers))))))

;;;; Events

(defmacro drover-schedule-test-events (&rest body)
  "Run BODY with the event `later' defined, its requests and releases in `asked' and `released'."
  (declare (indent 0) (debug t))
  `(let ((asked 0) (released nil))
     (drover-schedule-define-trigger 'later "later event"
                                     :request (lambda () (cl-incf asked) "later:key")
                                     :release (lambda (key) (push key released)))
     ,@body))

(ert-deftest drover-schedule-test-event-fired ()
  "Prompts waiting for an event wait across restarts, then go once it happened."
  (drover-schedule-test-state
    (drover-schedule-test-events
      (let ((first (drover-schedule-add-after-trigger (drover-schedule-test-target) 'later "verify"))
            (second (drover-schedule-add-after-trigger (drover-schedule-test-target) 'later "again")))
        (should (= asked 2))
        (should (= 0 (hash-table-count (drover-schedule--timers))))
        (should (= 2 (drover-schedule-waiting-count "later:key")))
        (should (= 0 (drover-schedule-waiting-count "other")))
        ;; Waiting once read again, never armed.
        (drover-schedule-test-reload)
        (should (= 2 (seq-count #'drover-schedule--waiting-p (drover-schedule--jobs))))
        (should (= 0 (hash-table-count (drover-schedule--timers))))
        (should (= 0 (drover-schedule-fire "other")))
        (should (= 2 (drover-schedule-fire "later:key")))
        (should (= 2 (hash-table-count (drover-schedule--timers))))
        (dolist (job (drover-schedule--jobs))
          (should (eq (plist-get job :status) 'pending))
          (should (<= (plist-get job :due) (float-time))))
        (should-not released)
        (ignore first second)))))

(ert-deftest drover-schedule-test-event-cancelled-and-released ()
  "An event that will not happen cancels its prompts; the request goes with the last prompt waiting."
  (drover-schedule-test-state
    (drover-schedule-test-events
      (let ((job (drover-schedule-add-after-trigger (drover-schedule-test-target) 'later "verify")))
        (drover-schedule-fire "later:key" "dismissed")
        (should (eq (plist-get job :status) 'cancelled))
        (should (equal (plist-get job :error) "The later event it waited for was dismissed")))
      (let ((job (drover-schedule-add-after-trigger (drover-schedule-test-target) 'later "verify"))
            (other (drover-schedule-add-after-trigger (drover-schedule-test-target) 'later "other")))
        (drover-schedule-cancel job)
        (should-not released)
        (drover-schedule-cancel other)
        (should (equal released '("later:key")))
        (should (eq (plist-get other :status) 'cancelled)))
      ;; Sending a waiting prompt now releases the request too.
      (setq released nil)
      (let ((job (drover-schedule-add-after-trigger (drover-schedule-test-target) 'later "now")))
        (cl-letf (((symbol-function 'drover-schedule--at-point) (lambda () (drover-schedule-view job)))
                  ((symbol-function 'y-or-n-p) #'always))
          (drover-schedule-retry))
        (should (numberp (plist-get job :due)))
        (should (gethash (plist-get job :id) (drover-schedule--timers)))
        (should (equal released '("later:key"))))
      ;; A prompt that could not be saved releases its request.
      (setq released nil)
      (cl-letf (((symbol-function 'drover-schedule--save) (lambda () (error "Disk unavailable"))))
        (should-error (drover-schedule-add-after-trigger (drover-schedule-test-target) 'later "lost")))
      (should (equal released '("later:key"))))))

(ert-deftest drover-schedule-test-event-without-request ()
  "An event without a request is waited for by its name."
  (drover-schedule-test-state
    (drover-schedule-define-trigger 'plain "plain event")
    (let ((job (drover-schedule-add-after-trigger (drover-schedule-test-target) 'plain "go")))
      (should (equal (plist-get job :after) "plain"))
      (should (= 1 (drover-schedule-fire "plain"))))))

;;;; Watches

(defmacro drover-schedule-test-replies (&rest body)
  "Run BODY with the event `reply' defined: it repeats, takes a thread, lives an hour.
Its requests and releases go to `asked' and `released', the threads its
:read returns come from `threads', and :followed is non-nil for the
threads of `followed'."
  (declare (indent 0) (debug t))
  `(let ((asked nil) (released nil) (threads nil) (followed nil))
     (ignore threads followed)
     (drover-schedule-define-trigger
      'reply "Slack reply"
      :read (lambda () (pop threads))
      :request (lambda (thread) (push thread asked) (concat "reply:" thread))
      :release (lambda (key) (push key released))
      :describe (lambda (thread) (concat "thread " thread))
      :recognize (lambda (text)
                   (let ((found nil) (start 0))
                     (while (string-match "thread-\\([0-9]+\\)" text start)
                       (push (concat "T" (match-string 1 text)) found)
                       (setq start (match-end 0)))
                     (nreverse found)))
      :followed (lambda (_session thread) (member thread followed))
      :prompt (lambda (thread) (concat "Automated notice: replies in " thread))
      :repeat t
      :lifetime 3600)
     ,@body))

(defun drover-schedule-test-notices (watch)
  "Return the prompts delivered for WATCH, the newest first."
  (seq-filter (lambda (job) (equal (plist-get job :watch) (plist-get watch :id))) (drover-schedule--jobs)))

(ert-deftest drover-schedule-test-watch-fired ()
  "A watch is sent a copy on each event and goes on waiting, across restarts."
  (drover-schedule-test-state
    (drover-schedule-test-replies
      (let ((watch (drover-schedule-add-after-trigger (drover-schedule-test-target) 'reply "Look" nil "T1")))
        (should (drover-schedule-job-valid-p watch))
        (should (equal asked '("T1")))
        (should (equal (plist-get watch :after) "reply:T1"))
        (should (eq (plist-get watch :repeat) t))
        (should (< (abs (- (plist-get watch :expires) (+ (plist-get watch :created) 3600))) 1))
        ;; Its lifetime's timer, nothing due.
        (should (gethash (plist-get watch :id) (drover-schedule--timers)))
        (should (equal (drover-schedule--when watch) "on each Slack reply: thread T1"))
        (should (equal (drover-schedule--status-text watch) "watching"))
        (should (= 1 (drover-schedule-fire "reply:T1" nil "2 new replies")))
        (should (drover-schedule--waiting-p watch))
        (should (= (plist-get watch :fired) 1))
        (should (equal (drover-schedule--status-text watch) "watching, 1 sent"))
        (let ((notices (drover-schedule-test-notices watch)))
          (should (length= notices 1))
          (should (equal (plist-get (car notices) :prompt) "Look\n\n2 new replies"))
          (should (eq (plist-get (car notices) :hidden) t))
          (should (eq (plist-get (car notices) :status) 'pending)))
        ;; Before the copy went, the next event joins it.
        (drover-schedule-fire "reply:T1" nil "1 new reply")
        (let ((notices (drover-schedule-test-notices watch)))
          (should (length= notices 1))
          (should (equal (plist-get (car notices) :prompt) "Look\n\n2 new replies\n1 new reply"))
          (setf (plist-get (car notices) :status) 'sent)
          (drover-schedule--save))
        (drover-schedule-test-reload)
        (let ((watch (drover-schedule--job (plist-get watch :id))))
          (should (drover-schedule--waiting-p watch))
          (should (gethash (plist-get watch :id) (drover-schedule--timers)))
          (drover-schedule-fire "reply:T1" nil "3 new replies")
          (should (length= (drover-schedule-test-notices watch) 2))
          (should-not released)
          ;; Cancelled, it withdraws its request.
          (drover-schedule-cancel watch)
          (should (equal released '("reply:T1")))
          (should-not (gethash (plist-get watch :id) (drover-schedule--timers))))))))

(ert-deftest drover-schedule-test-handoff-lines ()
  "A prompt asking it has its lines /handoff replaced as it goes, kept as written until then.
As a peer holding no instruction schedules one (:handoff-lines): what
an event tells, added to it, is no prompt's, and its lines stay."
  (require 'drover-handoff)
  (drover-schedule-test-state
    (drover-schedule-test-events
      (drover-schedule-test-replies
        (let* ((drover-handoff-instruction "Hand it off to %m.")
               (text "> The parser drops commas.\n\n/handoff")
               (expanded "> The parser drops commas.\n\nHand it off to a fresh session.")
               (told "> A reply quoting a line\n/handoff")
               (asking (append (drover-schedule-test-target) (list :handoff-lines t)))
               (timed (drover-schedule-add asking (time-add nil 3600) text))
               (plain (drover-schedule-add (drover-schedule-test-target) (time-add nil 3600) text))
               (once (drover-schedule-add-after-trigger asking 'later text))
               (watch (drover-schedule-add-after-trigger asking 'reply text nil "T1"))
               (recurring (drover-schedule-add-recurring asking '(:interval 3600) text)))
          (dolist (job (list timed once watch recurring))
            (should (drover-schedule-job-valid-p job))
            (should (eq (plist-get job :handoff-lines) t))
            ;; Kept, and shown, as written.
            (should (equal (plist-get job :prompt) text))
            (should (equal (plist-get (drover-schedule-view job) :prompt) text)))
          (should-not (drover-schedule-job-valid-p (plist-put (copy-sequence timed) :handoff-lines "yes")))
          ;; As it goes: replaced with the instruction this host has then; one not asking, as written.
          (should (equal (drover-schedule--going timed) expanded))
          (should (equal (drover-schedule--going plain) text))
          (let ((drover-handoff-instruction "Another, by then: %m."))
            (should (equal (drover-schedule--going timed)
                           "> The parser drops commas.\n\nAnother, by then: a fresh session.")))
          ;; Read again from its file, it still asks.
          (drover-schedule-test-reload)
          (should (equal (drover-schedule--going (drover-schedule--job (plist-get timed :id))) expanded))
          ;; An event's text follows the prompt replaced: its own lines are not the prompt's.
          (drover-schedule-fire "later:key" nil told)
          (let ((once (drover-schedule--job (plist-get once :id))))
            (should (equal (plist-get once :prompt) (concat expanded "\n\n" told)))
            (should-not (plist-get once :handoff-lines))
            (should (equal (drover-schedule--going once) (concat expanded "\n\n" told)))
            (should (drover-schedule-job-valid-p once)))
          ;; A watch's copy, and a recurring prompt's: replaced as each is made, the prompt kept as written.
          (let ((watch (drover-schedule--job (plist-get watch :id)))
                (recurring (drover-schedule--job (plist-get recurring :id))))
            (drover-schedule-fire "reply:T1" nil told)
            (let ((copy (car (drover-schedule-test-notices watch))))
              (should (equal (plist-get copy :prompt) (concat expanded "\n\n" told)))
              (should-not (plist-get copy :handoff-lines)))
            (should (equal (plist-get (drover-schedule--send-copy recurring) :prompt) expanded))
            (should (equal (plist-get watch :prompt) text))
            (should (equal (plist-get recurring :prompt) text))))))))

(ert-deftest drover-schedule-test-watch-ends ()
  "A watch quiet past its lifetime ends; retried, it waits again."
  (drover-schedule-test-state
    (drover-schedule-test-replies
      (let ((watch (drover-schedule-add-after-trigger (drover-schedule-test-target) 'reply "Look" nil "T1")))
        ;; A watch sent since waits on.
        (setf (plist-get watch :expires) (+ (float-time) 60))
        (drover-schedule--expire (plist-get watch :id))
        (should (drover-schedule--waiting-p watch))
        (should (gethash (plist-get watch :id) (drover-schedule--timers)))
        (setf (plist-get watch :expires) (- (float-time) 1))
        (drover-schedule--expire (plist-get watch :id))
        (should (eq (plist-get watch :status) 'cancelled))
        (should (equal (plist-get watch :error) "Ended: no Slack reply in 1 hour"))
        (should (equal released '("reply:T1")))
        (drover-schedule-retry-job watch)
        (should (drover-schedule--waiting-p watch))
        (should (equal asked '("T1" "T1")))
        (should (> (plist-get watch :expires) (+ (float-time) 3500)))
        (should (gethash (plist-get watch :id) (drover-schedule--timers)))
        ;; Sent now, it goes on waiting.
        (should-error (drover-schedule-retry-job watch))
        (drover-schedule-retry-job watch t)
        (should (drover-schedule--waiting-p watch))
        (should (equal (plist-get (car (drover-schedule-test-notices watch)) :prompt) "Look"))
        ;; An event that will not happen ends it too.
        (drover-schedule-fire "reply:T1" "dismissed")
        (should (eq (plist-get watch :status) 'cancelled))
        (should-not (gethash (plist-get watch :id) (drover-schedule--timers)))))))

(ert-deftest drover-schedule-test-watch-validity ()
  "A watch waits for an event, never due; its argument is text."
  (drover-schedule-test-state
    (drover-schedule-test-replies
      (let ((watch (drover-schedule-add-after-trigger (drover-schedule-test-target) 'reply "Look" nil "T1")))
        (should-not (drover-schedule-job-valid-p (plist-put (copy-sequence watch) :due 1.0)))
        (should-not (drover-schedule-job-valid-p (plist-put (copy-sequence watch) :argument 'T1)))
        (should-not (drover-schedule-job-valid-p (plist-put (copy-sequence watch) :repeat 'yes)))
        (should-not (drover-schedule-job-valid-p (plist-put (copy-sequence watch) :fired -1))))
      ;; An event taking an argument needs one.
      (should-error (drover-schedule-add-after-trigger (drover-schedule-test-target) 'reply "Look")))))

(ert-deftest drover-schedule-test-watch-reading ()
  "An event taking an argument is read on each, its argument then; peers are not offered it."
  (drover-schedule-test-state
    (drover-schedule-test-with-restarts
      (drover-schedule-test-replies
        (should (equal (drover-schedule-triggers) '((opencode-restart . "OpenCode restart")
                                                     (emacs-restart . "Emacs restart"))))
        (should (assq 'reply (drover-schedule-triggers t)))
        (should (eq (drover-schedule-test-parse "on each Slack reply") 'reply))
        (should (eq (drover-schedule-test-parse "on every slack reply") 'reply))
        (should (equal (drover-schedule-describe 'reply (current-time)) "on each Slack reply"))
        (let (table)
          (setq threads '("T7"))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt collection &rest _) (setq table collection) "on each Slack reply")))
            (let ((chosen (drover-schedule-read-when)))
              (should (eq (car chosen) 'reply))
              (should (equal (nth 3 chosen) "T7"))
              (should (equal (drover-schedule-default-prompt chosen) "Automated notice: replies in T7"))
              (let ((watch (drover-schedule-enqueue (drover-schedule-test-target) chosen "Look")))
                (should (equal (plist-get watch :argument) "T7")))))
          (should (member "on each Slack reply" (all-completions "" table))))
        ;; Nothing read refuses.
        (setq threads nil)
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "on each Slack reply")))
          (should-error (drover-schedule-read-when) :type 'user-error))
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "  ")))
          (should (equal (drover-schedule-read-prompt "Default") "Default"))
          (should-error (drover-schedule-read-prompt) :type 'user-error))))))

;;;; Watches from the list

(ert-deftest drover-schedule-test-new-from-list ()
  "+ schedules for a session chosen, its event's argument and prompt read, empty for the event's own."
  (drover-schedule-test-state
    (drover-schedule-test-replies
      (drover-schedule-test-session)
      (drover-schedule-test-buffer)
      (setq threads '("T3"))
      (cl-letf (((symbol-function 'drover-prompt-read-target)
                 (lambda (_prompt &rest keys)
                   (should (plist-get keys :existing-only))
                   (should (plist-get keys :archived))
                   (drover-find 'fake "fixture")))
                ((symbol-function 'completing-read) (lambda (&rest _) "on each Slack reply"))
                ((symbol-function 'read-string)
                 (lambda (prompt &rest _)
                   (should (string-match-p "empty for \"Automated notice: replies in T3\"" prompt))
                   "")))
        (drover-schedule-new))
      (let ((watch (car (drover-schedule--jobs))))
        (should (equal (plist-get watch :argument) "T3"))
        (should (equal (plist-get watch :prompt) "Automated notice: replies in T3"))
        (should (drover-schedule--waiting-p watch))))))

;;;; Offers

(defmacro drover-schedule-test-offering (answers &rest body)
  "Run BODY with the fixture's session and buffer, y-or-n-p answering ANSWERS in turn.
The questions asked go to `questions', newest first."
  (declare (indent 1) (debug t))
  `(drover-schedule-test-state
     (drover-schedule-test-replies
       (let ((session (drover-schedule-test-session))
             (buffer (drover-schedule-test-buffer))
             (answers ,answers)
             (questions nil))
         (ignore session buffer)
         (cl-letf (((symbol-function 'y-or-n-p)
                    (lambda (question)
                      (push question questions)
                      (let ((answer (pop answers)))
                        (if (eq answer 'quit) (signal 'quit nil) answer)))))
           ,@body)))))

(ert-deftest drover-schedule-test-offer-accepted ()
  "A prompt naming a thread new to the session offers to watch it, once."
  (drover-schedule-test-offering '(t)
    (with-current-buffer buffer
      (insert "earlier: thread-5\n"))
    (let ((session (drover-find 'fake "fixture")))
      (drover-note-sent-text session "Asked the team in thread-9 and thread-5" buffer)
      (should (equal questions '("Tell Session fixture of each Slack reply: thread T9? ")))
      (let ((watch (car (drover-schedule--jobs))))
        (should (equal (plist-get watch :argument) "T9"))
        (should (eq (plist-get watch :repeat) t))
        (should (equal (plist-get watch :prompt) "Automated notice: replies in T9"))
        (should (equal (plist-get watch :link) "agent-session:claude-code/fixture-session"))
        (should (equal (plist-get watch :title) (buffer-name buffer))))
      ;; Watched now, and offered: neither asks again.
      (setq questions nil)
      (drover-note-sent-text session "thread-9 again" buffer)
      (should-not questions)
      ;; Offers survive Emacs.
      (setq drover-schedule--offers-file nil)
      (should (drover-schedule--offered-p "agent-session:claude-code/fixture-session" 'reply "T9")))))

(ert-deftest drover-schedule-test-offer-declined-and-skipped ()
  "Declined, an offer is not made again; one followed or mentioned, never."
  (drover-schedule-test-offering '(nil)
    (let ((session (drover-find 'fake "fixture")))
      (drover-note-sent-text session "see thread-1" buffer)
      (should (length= questions 1))
      (should-not (drover-schedule--jobs))
      (drover-note-sent-text session "see thread-1" buffer)
      (should (length= questions 1))
      ;; Followed otherwise.
      (setq followed '("T2"))
      (drover-note-sent-text session "see thread-2" buffer)
      (should (length= questions 1))
      ;; Mentioned before the prompt's start, not after it.
      (with-current-buffer buffer
        (insert "said thread-3\n")
        (let ((start (point)))
          (insert "see thread-4 and thread-3")
          (drover-note-sent-text session "see thread-4 and thread-3" buffer start)))
      (should (length= questions 2))
      (should (string-search "thread T4" (car questions)))
      ;; Without its start, before where the prompt shows last.
      (with-current-buffer buffer
        (insert "\nsee thread-6\n"))
      (drover-note-sent-text session "see thread-6" buffer)
      (should (length= questions 3))
      ;; Asking nobody, nothing is offered.
      (let ((inhibit-interaction t))
        (drover-note-sent-text session "see thread-7" buffer))
      (should (length= questions 3)))))

(ert-deftest drover-schedule-test-offer-quit ()
  "A question quit stops the offers, never the caller."
  (drover-schedule-test-offering '(quit)
    (let ((after nil)
          (drover-sent-text-functions (list #'drover-schedule-offer (lambda (&rest _) (push t after)))))
      (should (functionp (drover-note-sent-text (drover-find 'fake "fixture") "thread-1 thread-2" buffer)))
      (should (length= questions 1))
      (should-not after)
      (should-not (drover-schedule--jobs)))))

(ert-deftest drover-schedule-test-offer-new-session ()
  "A prompt starting a session asks then, and watches once the session tells its conversation."
  (drover-schedule-test-offering '(t)
    (let ((later (drover-note-sent-text nil "investigate thread-4" nil)))
      (should (equal questions '("Tell the new session of each Slack reply: thread T4? ")))
      (should-not (drover-schedule--jobs))
      (funcall later (drover-find 'fake "fixture"))
      (should (equal (plist-get (car (drover-schedule--jobs)) :argument) "T4")))))

(ert-deftest drover-schedule-test-session-target ()
  "A session without a buffer is scheduled for through its record, when its backend takes prompts."
  (drover-schedule-test-state
    (let ((session (drover-schedule-test-session :directory temporary-file-directory)))
      (should (equal (drover-schedule-session-target session)
                     (list :link "agent-session:claude-code/fixture-session" :backend 'fake
                           :directory (file-name-as-directory (expand-file-name temporary-file-directory))
                           :title (drover-session-display-title session))))
      ;; Of another host, which keeps its prompts: one this host knows no peer of is refused.
      (setf (drover-session-host session) "core")
      (should (string-match-p "core is not a peer"
                              (cadr (should-error (drover-schedule-session-target session) :type 'user-error)))))))

;;;; Delivery

(ert-deftest drover-schedule-test-delivery ()
  "A due prompt finds its session's buffer, waits until it takes a prompt, then is submitted once."
  (drover-schedule-test-state
    (drover-schedule-test-session)
    (let* ((buffer (drover-schedule-test-buffer))
           (job (drover-schedule-test-job))
           (displayed nil)
           (drover-schedule-display-function (lambda (shown title) (setq displayed (list shown title)) nil))
           (drover-schedule-test-blocker "the input holds a draft")
           run)
      (drover-schedule--run (plist-get job :id))
      (setq run (gethash (plist-get job :id) (drover-schedule--active)))
      (should (equal displayed (list buffer "Scheduler fixture")))
      (should (eq (plist-get run :buffer) buffer))
      (should (eq (plist-get job :status) 'waiting))
      (should (timerp (plist-get run :timer)))
      (drover-schedule--poll job run)
      (should-not drover-schedule-test-submitted)
      (setq drover-schedule-test-blocker nil)
      (drover-schedule--poll job run)
      (drover-schedule--poll job run)
      (should (= 1 (length drover-schedule-test-submitted)))
      (pcase-let ((`(,id ,text ,then ,_else) (car drover-schedule-test-submitted)))
        (should (equal (list id text) '("fixture" "check")))
        (should (eq (plist-get job :status) 'sending))
        (funcall then)
        ;; Once only.
        (funcall then))
      (should (eq (plist-get job :status) 'sent))
      (should (numberp (plist-get job :sent-at)))
      (should (= 0 (hash-table-count (drover-schedule--active))))
      (drover-schedule-test-reload)
      (should (numberp (plist-get (car (drover-schedule--jobs)) :sent-at))))))

(ert-deftest drover-schedule-test-delivery-of-a-command ()
  "A due prompt that begins with a command of its session runs it; any other slash is submitted as text."
  (drover-schedule-test-state
    (drover-schedule-test-session)
    (let ((ran nil))
      ;; A front end taking prompts as text, and running its commands itself.
      (apply #'drover-register-backend 'fake
             :commands (lambda (_session callback) (funcall callback '("review")))
             :command (lambda (session name arguments options)
                        (push (list (drover-session-id session) name arguments) ran)
                        (funcall (plist-get options :then)))
             (alist-get 'fake drover--backends))
      (drover-schedule-test-buffer)
      (cl-flet ((deliver (text)
                  (let* ((job (drover-schedule-add (drover-schedule-test-target) (time-add (current-time) 3600) text))
                         (drover-schedule-display-function #'ignore))
                    (drover-schedule--run (plist-get job :id))
                    (when-let* ((run (gethash (plist-get job :id) (drover-schedule--active))))
                      (drover-schedule--poll job run))
                    job)))
        ;; The command: run once, and the prompt is sent as its front end took it.
        (let ((job (deliver "/review HEAD~1")))
          (should (equal ran '(("fixture" "review" "HEAD~1"))))
          (should-not drover-schedule-test-submitted)
          (should (eq (plist-get job :status) 'sent)))
        ;; No command of the session: the text, submitted.
        (let ((job (deliver "/nosuch thing")))
          (should (length= ran 1))
          (pcase-let ((`(,id ,text ,then ,_else) (car drover-schedule-test-submitted)))
            (should (equal (list id text) '("fixture" "/nosuch thing")))
            (funcall then))
          (should (eq (plist-get job :status) 'sent)))))))

(ert-deftest drover-schedule-test-hidden-delivery ()
  "A prompt another host scheduled is delivered out of every window, no frame made."
  (drover-schedule-test-state
    (drover-schedule-test-session)
    (let* ((buffer (drover-schedule-test-buffer))
           (job (drover-schedule-add (append (drover-schedule-test-target) (list :by "adept" :hidden t))
                                     (time-add (current-time) 3600) "from the phone"))
           (displayed nil)
           (frames (frame-list))
           (windows (mapcar #'window-buffer (window-list)))
           (drover-schedule-display-function (lambda (&rest _) (setq displayed t) (selected-window)))
           run)
      (drover-schedule--run (plist-get job :id))
      (setq run (gethash (plist-get job :id) (drover-schedule--active)))
      (should-not displayed)
      (should-not (plist-get run :window))
      (should (eq (plist-get run :buffer) buffer))
      (drover-schedule--poll job run)
      (should (equal (cadr (car drover-schedule-test-submitted)) "from the phone"))
      (should (equal (frame-list) frames))
      (should (equal (mapcar #'window-buffer (window-list)) windows))
      (should (equal (plist-get job :by) "adept")))))

(ert-deftest drover-schedule-test-retry-job ()
  "A prompt is retried without asking; one waiting is sent now only when told so."
  (drover-schedule-test-state
    (let ((changed 0)
          (drover-schedule-changed-hook nil))
      (cl-letf (((symbol-function 'drover-schedule--refresh)
                 (lambda () (drover-run-hook-reporting 'drover-schedule-changed-hook))))
        (add-hook 'drover-schedule-changed-hook (lambda () (cl-incf changed)))
        (let ((job (drover-schedule-test-job)))
          (should (> changed 0))
          (drover-schedule-cancel job)
          (should (eq (plist-get job :status) 'cancelled))
          (drover-schedule-retry-job job)
          (should (eq (plist-get job :status) 'pending)))
        (drover-schedule-test-session :status 'working)
        (let ((job (drover-schedule-add-after-turn (drover-schedule-test-target) "after")))
          (should-error (drover-schedule-retry-job job))
          (drover-schedule-retry-job job t)
          (should (numberp (plist-get job :due))))
        (drover-schedule-define-trigger 'restart "Emacs restart")
        (should (equal (drover-schedule-triggers) '((restart . "Emacs restart"))))))))

(ert-deftest drover-schedule-test-delivery-interrupted ()
  "A prompt that may have gone is interrupted where nothing reads its conversation."
  (drover-schedule-test-state
    (drover-schedule-test-session)
    (drover-schedule-test-buffer)
    (let ((job (drover-schedule-test-job)) run)
      (drover-schedule--run (plist-get job :id))
      (setq run (gethash (plist-get job :id) (drover-schedule--active)))
      (drover-schedule--poll job run)
      (funcall (nth 3 (car drover-schedule-test-submitted)) "Connection lost")
      (should (eq (plist-get job :status) 'interrupted))
      (should (equal (plist-get job :error) "Connection lost"))
      (should-error (cl-letf (((symbol-function 'drover-schedule--at-point) (lambda () (drover-schedule-view job)))
                              ((symbol-function 'y-or-n-p) #'ignore))
                      (drover-schedule-retry)
                      (error "Not retried")))
      (cl-letf (((symbol-function 'drover-schedule--at-point) (lambda () (drover-schedule-view job)))
                ((symbol-function 'y-or-n-p) #'always))
        (drover-schedule-retry))
      (should (eq (plist-get job :status) 'pending)))))

(ert-deftest drover-schedule-test-delivery-applies-options ()
  "Stored options switch the session before the prompt goes out, unless the run ended meanwhile."
  (drover-schedule-test-state
    (let ((session (drover-schedule-test-session))
          (buffer (drover-schedule-test-buffer)))
      (let* ((job (drover-schedule-test-job)) (run (list :buffer buffer)) applied)
        (setf (plist-get job :options) '(:agent "plan" :model nil :variant high))
        (puthash (plist-get job :id) run (drover-schedule--active))
        (cl-letf (((symbol-function 'drover-prompt-apply-options)
                   (lambda (target options then &optional _else) (setq applied (list target options then)))))
          (drover-schedule--send job run)
          (should (eq (plist-get job :status) 'sending))
          (should (equal (butlast applied) (list session '(:agent "plan" :model nil :variant high))))
          (should-not drover-schedule-test-submitted)
          (funcall (nth 2 applied))
          (should (= 1 (length drover-schedule-test-submitted)))
          (funcall (nth 2 (car drover-schedule-test-submitted)))
          (should (eq (plist-get job :status) 'sent))
          ;; A late callback of a finished run sends nothing.
          (funcall (nth 2 applied))
          (should (= 1 (length drover-schedule-test-submitted)))))
      (let* ((closed (generate-new-buffer " *schedule-closed*"))
             (job (drover-schedule-test-job)) (run (list :buffer closed)) then)
        (setf (plist-get job :options) '(:agent "plan"))
        (puthash (plist-get job :id) run (drover-schedule--active))
        (with-current-buffer closed
          (setq-local drover-session-at-point-function (lambda () session)))
        (cl-letf (((symbol-function 'drover-prompt-apply-options) (lambda (_ _ next &optional _else) (setq then next))))
          (drover-schedule--send job run)
          (kill-buffer closed)
          (funcall then))
        ;; Nothing went: its conversation opens again.
        (should (eq (plist-get job :status) 'waiting))
        (should (equal (plist-get job :error) "its buffer was closed"))))))

(ert-deftest drover-schedule-test-switch-refused ()
  "A refused scheduled option marks the job failed without submitting its text."
  (drover-schedule-test-state
    (drover-schedule-test-session)
    (let* ((buffer (drover-schedule-test-buffer))
           (job (drover-schedule-test-job))
           (run (list :buffer buffer)))
      (setf (plist-get job :options) '(:variant high))
      (puthash (plist-get job :id) run (drover-schedule--active))
      (cl-letf (((symbol-function 'drover-prompt-apply-options)
                 (lambda (_session _options then &optional else)
                   (funcall else "Effort refused")
                   (funcall then))))
        (drover-schedule--send job run))
      (should (eq (plist-get job :status) 'failed))
      (should-not drover-schedule-test-submitted))))

(ert-deftest drover-schedule-test-exact-session ()
  "The buffer delivered to shows the conversation in the job's backend, with a live process."
  (drover-schedule-test-state
    (let ((other (drover-test-session "other" :engine 'claude-code :engine-id "other-session")))
      (drover-schedule-test-session)
      (push other drover-test-sessions)
      (drover-schedule-test-buffer "other")
      (should-not (drover-schedule--buffer (drover-schedule-test-job)))
      (let ((buffer (drover-schedule-test-buffer)))
        (should (eq buffer (drover-schedule--buffer (drover-schedule-test-job))))
        (should-not (drover-schedule--buffer (plist-put (drover-schedule-test-job) :backend 'elsewhere)))
        (delete-process (get-buffer-process buffer))
        (should-not (drover-schedule--buffer (drover-schedule-test-job)))))))

(ert-deftest drover-schedule-test-resume ()
  "A conversation without a buffer resumes in its backend, in the window given, from its directory."
  (drover-schedule-test-state
    (let ((drover--resumers nil)
          (drover--resumer-properties nil)
          (resumed nil)
          (window (selected-window)))
      (drover-schedule-test-session)
      (drover-register-resumer 'claude-code 'fake
                               (lambda (id directory)
                                 (push (list id directory (selected-window)) resumed)
                                 (drover-schedule-test-buffer)))
      (let* ((drover-schedule-display-function (lambda (buffer _title) (should-not buffer) window))
             (job (drover-schedule-test-job)))
        (drover-schedule--run (plist-get job :id))
        (should (equal resumed (list (list "fixture-session" temporary-file-directory window))))
        (should (eq (plist-get (gethash (plist-get job :id) (drover-schedule--active)) :buffer)
                    (alist-get "fixture" drover-schedule-test-buffers nil nil #'equal)))
        (should (eq (plist-get job :status) 'waiting))))))

(ert-deftest drover-schedule-test-resume-later ()
  "A front end opening the conversation later attaches its buffer then; one failing is tried again."
  (drover-schedule-test-state
    (let ((drover--resumers nil)
          (drover--resumer-properties nil)
          (later nil))
      (drover-schedule-test-session)
      (drover-register-resumer 'claude-code 'fake
                               (lambda (_id _directory then else) (setq later (list then else)))
                               :by-id t :async t)
      (let ((job (drover-schedule-test-job)) run)
        (drover-schedule--run (plist-get job :id))
        (setq run (gethash (plist-get job :id) (drover-schedule--active)))
        (should (eq (plist-get job :status) 'opening))
        (funcall (car later) (drover-schedule-test-buffer))
        (should (eq (plist-get job :status) 'waiting))
        (drover-schedule-cancel job)
        (kill-buffer (alist-get "fixture" drover-schedule-test-buffers nil nil #'equal)))
      (let ((job (drover-schedule-test-job)))
        (drover-schedule--run (plist-get job :id))
        (funcall (cadr later) "No OpenCode session")
        (should (eq (plist-get job :status) 'waiting))
        (should (equal (plist-get job :error) "No OpenCode session"))
        (let ((run (gethash (plist-get job :id) (drover-schedule--active))))
          (setq later nil)
          ;; Nothing tells whether the conversation exists: it opens again.
          (drover-schedule--poll job run)
          (drover-schedule--poll job run)
          (should later)
          ;; One that never answers is given up, and tried again too.
          (plist-put run :spent (1+ drover-schedule-wait-seconds))
          (drover-schedule--poll job run)
          (should (equal (plist-get job :error) "its session never opened")))))))

(defun drover-schedule-test--archived-by-drover ()
  "Have drover archive the fake sessions itself, as for a backend without an archive."
  (let ((plist (alist-get 'fake drover--backends))
        (kept nil))
    (while plist
      (unless (eq (car plist) :archive)
        (setq kept (append kept (list (car plist) (cadr plist)))))
      (setq plist (cddr plist)))
    (setf (alist-get 'fake drover--backends) kept)))

(ert-deftest drover-schedule-test-delivery-restores-archived ()
  "A prompt to a conversation drover archived restores it, then goes to its buffer, still open.
One that cannot be restored is sent nothing and fails, saying why."
  (drover-schedule-test-state
    (drover-schedule-test--archived-by-drover)
    (let ((session (drover-schedule-test-session))
          (buffer (drover-schedule-test-buffer)))
      (drover-archive-session session)
      (should (drover-session-archived-p session))
      (should (buffer-live-p buffer))
      (should-not (drover-sessions))
      (let ((job (drover-schedule-test-job)) run)
        (drover-schedule--run (plist-get job :id))
        (setq run (gethash (plist-get job :id) (drover-schedule--active)))
        ;; Restored as delivery begins, its open buffer taken.
        (should-not (drover-session-archived-p session))
        (should (eq (plist-get run :buffer) buffer))
        (drover-schedule--poll job run)
        (should (equal (mapcar #'car drover-schedule-test-submitted) '("fixture")))
        (funcall (nth 2 (car drover-schedule-test-submitted)))
        (should (eq (plist-get job :status) 'sent)))
      ;; Archived again; restored, no backend would list it.
      (setq drover-schedule-test-submitted nil)
      (drover-archive-session session)
      (cl-letf (((symbol-function 'drover--followed-p) #'ignore))
        (let ((job (drover-schedule-test-job)) run)
          (drover-schedule--run (plist-get job :id))
          (setq run (gethash (plist-get job :id) (drover-schedule--active)))
          (should (eq (plist-get run :buffer) buffer))
          (drover-schedule--poll job run)
          (should-not drover-schedule-test-submitted)
          (should (eq (plist-get job :status) 'failed))
          (should (string-prefix-p "Could not restore Session fixture from the archive: no front end follows"
                                   (plist-get job :error)))
          (should (drover-session-archived-p session)))))))

(ert-deftest drover-schedule-test-delivery-restores-resumed ()
  "A conversation drover archived, without a buffer, is resumed, then restored before the prompt goes."
  (drover-schedule-test-state
    (drover-schedule-test--archived-by-drover)
    (let ((drover--resumers nil)
          (drover--resumer-properties nil)
          (session (drover-schedule-test-session)))
      (drover-archive-session session)
      ;; No backend lists it any more, but drover's archive.
      (drover-test-serve nil)
      (drover-register-resumer 'claude-code 'fake
                               (lambda (_id _directory)
                                 (drover-schedule-test-session)
                                 (drover-schedule-test-buffer)))
      (let ((job (drover-schedule-test-job)) run)
        (drover-schedule--run (plist-get job :id))
        (setq run (gethash (plist-get job :id) (drover-schedule--active)))
        (should (plist-get run :buffer))
        ;; Not before it was resumed, as nothing listed it.
        (should (drover-session-archived-p (drover-find 'fake "fixture")))
        (drover-schedule--poll job run)
        (should-not (drover-session-archived-p (drover-find 'fake "fixture")))
        (should (equal (mapcar #'car drover-schedule-test-submitted) '("fixture")))))))

(ert-deftest drover-schedule-test-turn-of-archived ()
  "The turn of a session drover archived is waited for, as of any session."
  (drover-schedule-test-state
    (drover-schedule-test--archived-by-drover)
    (let ((session (drover-schedule-test-session :status 'working)))
      (drover-schedule-test-buffer)
      (drover-archive-session session)
      (let ((job (drover-schedule-add-after-turn (drover-schedule-test-target) "next")))
        (drover-schedule--turn-check)
        (should (drover-schedule--turn-waiting-p job))
        (setf (drover-session-status session) 'idle)
        (drover-backend-changed 'fake "fixture")
        (drover-schedule--turn-check)
        (should-not (drover-schedule--turn-waiting-p job))
        (should (gethash (plist-get job :id) (drover-schedule--timers)))))))

(ert-deftest drover-schedule-test-submit-not-sent ()
  "A front end telling nothing was sent has the prompt tried again, later each time; one refusing it fails it."
  (drover-schedule-test-state
    (drover-schedule-test-session)
    (drover-schedule-test-buffer)
    (let ((job (drover-schedule-test-job)) run)
      (drover-schedule--run (plist-get job :id))
      (setq run (gethash (plist-get job :id) (drover-schedule--active)))
      (drover-schedule--poll job run)
      (dolist (seconds '(2 4 8 16 32 64 128 256 300 300))
        (should (eq (plist-get job :status) 'sending))
        (funcall (nth 3 (car drover-schedule-test-submitted)) "The service is away" t)
        (should (eq (plist-get job :status) 'waiting))
        (should (equal (plist-get job :error) "The service is away"))
        (should-not (plist-get job :uncertain))
        (should (= (plist-get run :delay) seconds))
        (drover-schedule--poll job run)
        (drover-schedule--poll job run))
      (should (length= drover-schedule-test-submitted 11))
      (funcall (nth 3 (car drover-schedule-test-submitted)) "No such agent" 'refused)
      (should (eq (plist-get job :status) 'failed))
      (should (equal (plist-get job :error) "No such agent")))))

(ert-deftest drover-schedule-test-delivery-refused ()
  "A prompt no front end resumes, or takes, fails at once; one of a directory away waits, no window shown."
  (drover-schedule-test-state
    (let* ((displayed nil)
           (drover-schedule-display-function (lambda (&rest _) (setq displayed t) nil))
           (away (drover-schedule-add (plist-put (drover-schedule-test-target) :directory "/nonexistent/dir/")
                                      (time-add (current-time) 3600) "check")))
      ;; A volume not mounted comes back.
      (drover-schedule--run (plist-get away :id))
      (should (eq (plist-get away :status) 'waiting))
      (should (string-match-p "unavailable" (plist-get away :error)))
      (should-not displayed)
      (drover-schedule-cancel away))
    (let ((job (drover-schedule-test-job)))
      (drover-schedule--run (plist-get job :id))
      (should (eq (plist-get job :status) 'failed))
      (should (string-match-p "does not resume" (plist-get job :error))))
    (drover-schedule-test-session)
    (drover-schedule-test-buffer)
    (setf (alist-get 'fake drover--backends) (plist-put (alist-get 'fake drover--backends) :submit nil))
    (let ((job (drover-schedule-test-job)))
      (drover-schedule--run (plist-get job :id))
      (drover-schedule--poll job (gethash (plist-get job :id) (drover-schedule--active)))
      (should (eq (plist-get job :status) 'failed))
      (should (string-match-p "takes no scheduled prompt" (plist-get job :error))))
    (should (= 0 (hash-table-count (drover-schedule--active))))))

(ert-deftest drover-schedule-test-delivery-there ()
  "A prompt of this queue naming another host's conversation goes through that host once it takes prompts."
  (drover-schedule-test-state
    (let* ((target (plist-put (drover-schedule-test-target) :link "agent-session://aiur/claude-code/x"))
           (late (drover-schedule-add target (time-add (current-time) 3600) "never there"))
           (job (drover-schedule-add (plist-put (copy-sequence target) :options '(:agent "plan"))
                                     (time-add (current-time) 3600) "over there"))
           (applied nil))
      (should (equal (drover-schedule--key job) '("aiur" claude-code . "x")))
      ;; Its host not connected: it waits, nothing shown here, however long.
      (drover-schedule--run (plist-get late :id))
      (should (eq (plist-get late :status) 'waiting))
      (let ((run (gethash (plist-get late :id) (drover-schedule--active))))
        (should (plist-get run :there))
        (plist-put run :spent (* 10 drover-schedule-wait-seconds))
        (drover-schedule--poll late run))
      (should (eq (plist-get late :status) 'waiting))
      (should (string-match-p "aiur is not connected" (plist-get late :error)))
      (drover-schedule-cancel late)
      ;; Connected, its session listed: submitted there, its options applied first.
      (setq drover-test-sessions (list (drover-test-session "far" :host "aiur" :engine 'claude-code :engine-id "x")))
      (drover-backend-changed 'fake)
      (drover-changed-now)
      (cl-letf (((symbol-function 'drover-prompt-apply-options)
                 (lambda (session options then &rest _)
                   (push (list (drover-session-host session) options) applied)
                   (funcall then))))
        (drover-schedule--run (plist-get job :id))
        (drover-schedule--poll job (gethash (plist-get job :id) (drover-schedule--active))))
      (should (equal applied '(("aiur" (:agent "plan")))))
      (pcase-let ((`(,id ,text ,then ,_else) (car drover-schedule-test-submitted)))
        (should (equal id "far"))
        (should (equal text "over there"))
        (funcall then))
      (should (eq (plist-get job :status) 'sent))
      ;; Its turn is the session's there; one its host does not list waits.
      (let ((turn (drover-schedule--new-job target "after" nil :turn t)))
        (should-not (drover-schedule--turn-over-p turn nil))
        (should (drover-schedule--turn-over-p turn (drover-schedule--sessions)))
        (setf (drover-session-status (car drover-test-sessions)) 'working)
        (should-not (drover-schedule--turn-over-p turn drover-test-sessions))))))

(ert-deftest drover-schedule-test-one-at-a-time ()
  "Two prompts due for one conversation go one after the other."
  (drover-schedule-test-state
    (drover-schedule-test-session)
    (drover-schedule-test-buffer)
    (let ((first (drover-schedule-test-job)) (second (drover-schedule-test-job)))
      (drover-schedule--run (plist-get first :id))
      (drover-schedule--run (plist-get second :id))
      (should (eq (plist-get first :status) 'waiting))
      (should (eq (plist-get second :status) 'pending))
      (should (gethash (plist-get second :id) (drover-schedule--timers))))))

(ert-deftest drover-schedule-test-cancel-late-callback ()
  "A prompt cancelled while delivered ignores what comes back late."
  (drover-schedule-test-state
    (let* ((job (drover-schedule-test-job)) (run (list :deadline (+ (float-time) 100))))
      (puthash (plist-get job :id) run (drover-schedule--active))
      (drover-schedule--status job 'waiting)
      (drover-schedule-cancel job)
      (drover-schedule--finish job run 'sent)
      (should (eq (plist-get job :status) 'cancelled))
      (should (= 0 (hash-table-count (drover-schedule--active))))
      (should (= 0 (hash-table-count (drover-schedule--timers))))
      (should-error (drover-schedule-cancel job) :type 'user-error))))

;;;; Waiting for the session, trying again, and looking for what may have gone

(defvar drover-schedule-test-reads nil
  "What was asked of the conversations read, newest first, as (QUERY . CALLBACK).")

(defmacro drover-schedule-test-read (&rest body)
  "Run BODY in `drover-schedule-test-state', the fixture's session served in a buffer.
Its engine reads its conversation, answering as BODY calls what
`drover-schedule-test-reads' holds."
  (declare (indent 0) (debug t))
  `(drover-schedule-test-state
     (let ((drover-schedule-test-reads nil))
       (drover-test-register-engine 'claude-code :directory #'ignore
                                    :received (lambda (query callback)
                                                (push (cons query callback) drover-schedule-test-reads)))
       (drover-schedule-test-session)
       (drover-schedule-test-buffer)
       ,@body)))

(defun drover-schedule-test-start (job)
  "Start delivering JOB, as its timer would, and return its run."
  (drover-schedule--run (plist-get job :id))
  (gethash (plist-get job :id) (drover-schedule--active)))

(defun drover-schedule-test-lose (job &optional message)
  "Deliver JOB, whose front end then fails with MESSAGE, telling not whether it went.
Return its run."
  (let ((run (drover-schedule-test-start job)))
    (drover-schedule--poll job run)
    (should (eq (plist-get job :status) 'sending))
    (funcall (nth 3 (car drover-schedule-test-submitted))
             (or message "no connection to 127.0.0.1:28894 within 5 s"))
    run))

(ert-deftest drover-schedule-test-question-open ()
  "A prompt whose session waits for its user waits however long, then goes once the user answered."
  (drover-schedule-test-state
    (let* ((session (drover-schedule-test-session
                     :status 'waiting :requests (list (list :id "q1" :kind 'question :summary "Which one?"))))
           (job (drover-schedule-test-job))
           (run (progn (drover-schedule-test-buffer) (drover-schedule-test-start job))))
      ;; Past every bound, as when the user is away for hours.
      (dolist (deadline (list (+ (float-time) 100) 0))
        (plist-put run :deadline deadline)
        (plist-put run :spent (- (float-time) deadline))
        (drover-schedule--poll job run)
        (should (eq (plist-get job :status) 'waiting))
        (should (equal (plist-get job :error) "its session waits for your answer to a question")))
      (should-not drover-schedule-test-submitted)
      (should (equal (drover-schedule--status-text job)
                     "waiting: its session waits for your answer to a question"))
      ;; Nothing changed: it is looked at when its timer says.
      (drover-schedule--later job run 20)
      (drover-schedule--wake)
      (should (= (plist-get run :delay) 20))
      (setf (drover-session-status session) 'idle)
      (drover-backend-changed 'fake "fixture")
      (drover-schedule--wake)
      (should (= (plist-get run :delay) 0))
      (drover-schedule--poll job run)
      (should (equal (mapcar #'cadr drover-schedule-test-submitted) '("check")))
      (funcall (nth 2 (car drover-schedule-test-submitted)))
      (should (eq (plist-get job :status) 'sent)))
    (should (equal (drover-schedule--asking-line
                    (drover-test-session "p" :status 'waiting :requests '((:id "p1" :kind permission))))
                   "its session waits for your answer to a permission request"))))

(ert-deftest drover-schedule-test-looks-spread ()
  "A session that takes no prompt is looked at less and less often, within bounds, and told once."
  (drover-schedule-test-state
    (drover-schedule-test-session)
    (drover-schedule-test-buffer)
    (let* ((drover-schedule-test-blocker "the input holds a draft")
           (job (drover-schedule-test-job))
           (run (drover-schedule-test-start job))
           (delays nil)
           (saves 0)
           (save (symbol-function 'drover-schedule--save)))
      (cl-letf (((symbol-function 'drover-schedule--save) (lambda () (cl-incf saves) (funcall save))))
        (dotimes (_ 40)
          (drover-schedule--poll job run)
          (push (plist-get run :delay) delays)))
      (should (= saves 1))
      (should (= (car (last delays)) 0.5))
      (should (= (car delays) drover-schedule--look-seconds))
      (should (equal delays (sort delays :reverse t)))
      (should (equal (plist-get job :error) "the input holds a draft"))
      ;; Asked to go now, it is looked at now, and waits on.
      (should-error (drover-schedule-retry-job job))
      (drover-schedule-retry-job job t)
      (should (= (plist-get run :delay) 0))
      (drover-schedule--poll job run)
      (should-not drover-schedule-test-submitted)
      (should (eq (plist-get job :status) 'waiting)))))

(ert-deftest drover-schedule-test-timeout-then-sent ()
  "A connection that failed is not the end of a prompt: known not to have gone, it goes again."
  (drover-schedule-test-read
    (let* ((job (drover-schedule-test-job))
           (run (drover-schedule-test-lose job)))
      (should (eq (plist-get job :status) 'waiting))
      (should (string-search "no connection to 127.0.0.1:28894" (plist-get job :error)))
      (should (numberp (plist-get job :uncertain)))
      (drover-schedule--poll job run)
      (let ((drover-schedule--settle-seconds 0))
        (funcall (cdr (car drover-schedule-test-reads)) 'absent))
      (should-not (plist-get job :uncertain))
      (drover-schedule--poll job run)
      (should (length= drover-schedule-test-submitted 2))
      (funcall (nth 2 (car drover-schedule-test-submitted)))
      (should (eq (plist-get job :status) 'sent))
      (should-not (plist-get job :error)))))

(ert-deftest drover-schedule-test-uncertain-received ()
  "A prompt that may have gone, found in its conversation, is sent, when it went, and goes once."
  (drover-schedule-test-read
    (let* ((before (float-time))
           (job (drover-schedule-test-job))
           (run (drover-schedule-test-lose job)))
      (drover-schedule--poll job run)
      (pcase-let ((`(,query . ,callback) (car drover-schedule-test-reads)))
        (should (equal (plist-get query :id) "fixture-session"))
        (should (equal (plist-get query :text) "check"))
        (should (eq (plist-get query :backend) 'fake))
        ;; Only what came since it began to be sent.
        (should (<= before (plist-get query :since) (float-time)))
        (should (equal (plist-get query :run) (plist-get job :run)))
        (should (equal (get-text-property 0 'drover-run (nth 1 (car drover-schedule-test-submitted)))
                       (plist-get job :run)))
        ;; While it is read, it is neither read again nor sent.
        (drover-schedule--poll job run)
        (should (length= drover-schedule-test-reads 1))
        (funcall callback 'received (+ before 1))
        (funcall callback 'absent))
      (should (eq (plist-get job :status) 'sent))
      (should (= (plist-get job :sent-at) (+ before 1)))
      (should (length= drover-schedule-test-submitted 1))
      (should (= 0 (hash-table-count (drover-schedule--active)))))))

(ert-deftest drover-schedule-test-uncertain-absent ()
  "A prompt not found goes again, as the same run, only once what may still record it had its time."
  (drover-schedule-test-read
    (let* ((job (drover-schedule-test-job))
           (run (drover-schedule-test-lose job))
           (identifier (plist-get job :run))
           (since (plist-get job :run-at)))
      (drover-schedule--poll job run)
      ;; Read at once, it may still be on its way.
      (funcall (cdr (car drover-schedule-test-reads)) 'absent)
      (should (plist-get job :uncertain))
      (should (< 10 (plist-get run :delay) 16))
      (should (length= drover-schedule-test-submitted 1))
      (plist-put job :uncertain (- (float-time) 60))
      (drover-schedule--poll job run)
      (funcall (cdr (car drover-schedule-test-reads)) 'absent)
      (should-not (plist-get job :uncertain))
      (drover-schedule--poll job run)
      (should (length= drover-schedule-test-submitted 2))
      (should (equal (plist-get job :run) identifier))
      (should (equal (get-text-property 0 'drover-run (nth 1 (car drover-schedule-test-submitted))) identifier))
      (should (= (plist-get job :run-at) since))
      ;; The try given up answers late: it went.
      (funcall (nth 3 (cadr drover-schedule-test-submitted)) "late failure")
      (should (eq (plist-get job :status) 'sending))
      (funcall (nth 2 (cadr drover-schedule-test-submitted)))
      (should (eq (plist-get job :status) 'sent)))))

(ert-deftest drover-schedule-test-uncertain-unreadable ()
  "A prompt that may have gone is never sent again while its conversation cannot be read."
  (drover-schedule-test-read
    (let* ((job (drover-schedule-test-job))
           (run (drover-schedule-test-lose job))
           (delays nil))
      (plist-put job :uncertain 1.0)
      (dotimes (n 12)
        (drover-schedule--poll job run)
        (should (length= drover-schedule-test-reads (1+ n)))
        (funcall (cdr (car drover-schedule-test-reads)) nil "the service is away")
        (push (plist-get run :delay) delays)
        (should (eq (plist-get job :status) 'waiting))
        (should (string-search "cannot be read: the service is away" (plist-get job :error))))
      (should (length= drover-schedule-test-submitted 1))
      (should (equal (nreverse delays) '(4 8 16 32 64 128 256 300 300 300 300 300)))
      ;; A reading that signals, or never ends, is one that failed.
      (drover-test-register-engine 'claude-code :received (lambda (&rest _) (error "Torn file")))
      (drover-schedule--poll job run)
      (should (string-search "cannot be read: " (plist-get job :error)))
      (should (string-search "Torn file" (plist-get job :error)))
      (drover-test-register-engine 'claude-code :received #'ignore)
      (drover-schedule--poll job run)
      (plist-put run :spent (1+ drover-schedule-wait-seconds))
      (drover-schedule--poll job run)
      (should (string-search "reading it did not end" (plist-get job :error)))
      (should (length= drover-schedule-test-submitted 1))
      ;; Its conversation deleted meanwhile, nobody will ever know.
      (kill-buffer (plist-get run :buffer))
      (drover-test-register-engine 'claude-code :received (lambda (_query callback) (funcall callback 'gone)))
      (drover-schedule--poll job run)
      (should (eq (plist-get job :status) 'interrupted))
      (should (string-search "no longer exists" (plist-get job :error))))))

(ert-deftest drover-schedule-test-startup-mid-send ()
  "A prompt Emacs ended while sending is looked for as the queue is read again, before anything opens."
  (dolist (found '(received absent))
    (drover-schedule-test-read
      (let* ((job (drover-schedule-test-job))
             (run (drover-schedule-test-start job)))
        (setf (plist-get job :due) (- (float-time) 60))
        (drover-schedule--poll job run)
        (should (eq (plist-get job :status) 'sending))
        (let ((identifier (plist-get job :run))
              (since (plist-get job :run-at)))
          (should (stringp identifier))
          (drover-schedule-test-reload)
          (setq job (car (drover-schedule--jobs)))
          (should (eq (plist-get job :status) 'pending))
          (should (gethash (plist-get job :id) (drover-schedule--timers)))
          (let* ((displayed nil)
                 (drover-schedule-display-function (lambda (&rest _) (setq displayed t) nil))
                 (run (drover-schedule-test-start job)))
            (should (length= drover-schedule-test-reads 1))
            (should (equal (plist-get (car (car drover-schedule-test-reads)) :run) identifier))
            (should (= (plist-get (car (car drover-schedule-test-reads)) :since) since))
            (should-not displayed)
            (should (length= drover-schedule-test-submitted 1))
            (let ((drover-schedule--settle-seconds 0))
              (funcall (cdr (car drover-schedule-test-reads)) found (and (eq found 'received) (float-time))))
            (if (eq found 'received)
                (should (eq (plist-get job :status) 'sent))
              (drover-schedule--poll job run)
              (drover-schedule--poll job run)
              (should displayed)
              (should (length= drover-schedule-test-submitted 2)))))))))

(ert-deftest drover-schedule-test-asleep ()
  "The time the machine slept while a prompt was sent does not count against it."
  (drover-schedule-test-read
    (let* ((job (drover-schedule-test-job))
           (run (drover-schedule-test-start job)))
      (drover-schedule--poll job run)
      ;; Asleep for eight hours: the front end answers a moment after it woke.
      (plist-put run :looked (- (float-time) (* 8 3600)))
      (plist-put run :deadline (- (float-time) (* 7 3600)))
      (drover-schedule--poll job run)
      (should (eq (plist-get job :status) 'sending))
      (funcall (nth 2 (car drover-schedule-test-submitted)))
      (should (eq (plist-get job :status) 'sent)))
    ;; Awake, one that never answers is given up, and looked for.
    (let* ((job (drover-schedule-test-job))
           (run (drover-schedule-test-start job)))
      (drover-schedule--poll job run)
      (plist-put run :spent (1+ drover-schedule-wait-seconds))
      (drover-schedule--poll job run)
      (should (eq (plist-get job :status) 'waiting))
      (should (plist-get job :uncertain)))))

(ert-deftest drover-schedule-test-stuck ()
  "A prompt is stuck while nothing its user does lets it go, for as long as the machine is awake."
  (drover-schedule-test-state
    (let* ((buffer (drover-schedule-test-buffer))
           (session (drover-schedule-test-session))
           (other (drover-test-session "other" :engine 'claude-code :engine-id "other-session"))
           (shows session)
           (drover-schedule-test-blocker "a draft is being written")
           (job (drover-schedule-test-job)))
      (with-current-buffer buffer
        (setq-local drover-session-at-point-function (lambda () shows)))
      (let ((run (drover-schedule-test-start job)))
        (drover-schedule--poll job run)
        (should (eq (plist-get job :status) 'waiting))
        (should-not (drover-schedule-stuck job))
        ;; Its terminal turns to another conversation.
        (setq shows other)
        (plist-put run :opened buffer)
        (cl-letf (((symbol-function 'drover-schedule--buffer) #'ignore))
          (drover-schedule--poll job run)
          (pcase-let ((`(,since . ,seconds) (drover-schedule-stuck job)))
            (should (< (- (float-time) since) 60))
            (should (= seconds 0))
            (plist-put run :looked (- (float-time) (* 8 3600)))
            (plist-put run :delay 30)
            (drover-schedule--poll job run)
            (should (equal (car (drover-schedule-stuck job)) since))
            (should (<= 30 (cdr (drover-schedule-stuck job)) 36))))
        (setq shows session)
        (drover-schedule--poll job run)
        (should-not (drover-schedule-stuck job))
        (setq drover-schedule-test-blocker nil)
        (drover-schedule--poll job run)
        (funcall (nth 2 (car drover-schedule-test-submitted)))
        (should (eq (plist-get job :status) 'sent))
        (should-not (drover-schedule-stuck job))))))

(ert-deftest drover-schedule-test-stuck-directory ()
  "A prompt whose conversation cannot be opened, its directory gone, is stuck."
  (drover-schedule-test-state
    (drover-schedule-test-session)
    (let* ((job (drover-schedule-add (plist-put (drover-schedule-test-target) :directory "/drover-no-such/")
                                     (time-add (current-time) 3600) "check"))
           (run (drover-schedule-test-start job)))
      (should run)
      (should (eq (plist-get job :status) 'waiting))
      (should (string-search "directory" (plist-get job :error)))
      (should (drover-schedule-stuck job)))))

(ert-deftest drover-schedule-test-cancel-waiting ()
  "A prompt cancelled while it waits, or is looked for, stays so; retried, it is looked for first."
  (drover-schedule-test-read
    (let* ((drover-schedule-test-blocker "the input holds a draft")
           (job (drover-schedule-test-job))
           (run (drover-schedule-test-start job)))
      (drover-schedule--poll job run)
      (drover-schedule-cancel job)
      (setq drover-schedule-test-blocker nil)
      (drover-schedule--poll job run)
      (drover-schedule--wake)
      (should (eq (plist-get job :status) 'cancelled))
      (should-not drover-schedule-test-submitted))
    (let* ((job (drover-schedule-test-job))
           (run (drover-schedule-test-lose job))
           (identifier (plist-get job :run)))
      (drover-schedule--poll job run)
      (drover-schedule-cancel job)
      (funcall (cdr (car drover-schedule-test-reads)) 'absent)
      (funcall (nth 2 (car drover-schedule-test-submitted)))
      (should (eq (plist-get job :status) 'cancelled))
      (should (string-search "may have gone" (plist-get job :error)))
      (drover-schedule-retry-job job)
      (drover-schedule-test-start job)
      (should (length= drover-schedule-test-reads 2))
      (should (equal (plist-get job :run) identifier))
      (should (length= drover-schedule-test-submitted 1))
      (funcall (cdr (car drover-schedule-test-reads)) 'received (float-time))
      (should (eq (plist-get job :status) 'sent)))))

(ert-deftest drover-schedule-test-edited-waiting ()
  "A prompt changed while it waits goes as it is then; a watch's copy that may have gone stays as it went."
  (drover-schedule-test-read
    (drover-schedule-test-replies
      (let* ((watch (drover-schedule-add-after-trigger (drover-schedule-test-target) 'reply "Look" nil "T1"))
             (drover-schedule-test-blocker "the input holds a draft"))
        (drover-schedule-fire (plist-get watch :after) nil "one")
        (let* ((copy (car (drover-schedule-test-notices watch)))
               (run (drover-schedule-test-start copy)))
          (drover-schedule--poll copy run)
          (should (eq (plist-get copy :status) 'waiting))
          (drover-schedule-fire (plist-get watch :after) nil "two")
          (should (length= (drover-schedule-test-notices watch) 1))
          (setq drover-schedule-test-blocker nil)
          (drover-schedule--poll copy run)
          (should (equal (nth 1 (car drover-schedule-test-submitted)) "Look\n\none\ntwo"))
          (funcall (nth 3 (car drover-schedule-test-submitted)) "Connection lost")
          (drover-schedule-fire (plist-get watch :after) nil "three")
          (should (equal (plist-get copy :prompt) "Look\n\none\ntwo"))
          (should (length= (drover-schedule-test-notices watch) 2)))))))

(ert-deftest drover-schedule-test-recurring-waiting ()
  "A recurring prompt whose run still waits past the next ones, or is looked for, stacks no other."
  (drover-schedule-test-read
    (let* ((drover-schedule-test-blocker "the input holds a draft")
           (job (drover-schedule-test-recurring '(:interval 1800))))
      (drover-schedule-test-due job 1)
      (let* ((copy (car (drover-schedule-test-copies job)))
             (run (drover-schedule-test-start copy)))
        (drover-schedule--poll copy run)
        (should (eq (plist-get copy :status) 'waiting))
        (dotimes (_ 3) (drover-schedule-test-due job 1))
        (should (equal (drover-schedule-test-copies job) (list copy)))
        (setq drover-schedule-test-blocker nil)
        (drover-schedule--poll copy run)
        (funcall (nth 3 (car drover-schedule-test-submitted)) "Connection lost")
        (drover-schedule-test-due job 1)
        (should (equal (drover-schedule-test-copies job) (list copy)))
        (should (= (plist-get job :skipped) 4))
        (drover-schedule--poll copy run)
        (funcall (cdr (car drover-schedule-test-reads)) 'received (float-time))
        (let ((first (plist-get copy :run)))
          (drover-schedule-test-due job 1)
          (should (length= (drover-schedule-test-copies job) 2))
          ;; The next run is another, looked for since it began.
          (let ((next (car (drover-schedule-test-copies job))))
            (drover-schedule--poll next (drover-schedule-test-start next))
            (should-not (equal (plist-get next :run) first))
            (should (> (plist-get next :run-at) (plist-get copy :run-at)))))))))

(ert-deftest drover-schedule-test-buffer-found-anew ()
  "Each try finds the buffer of the conversation again, and tells what the one it had shows."
  (drover-schedule-test-state
    (let* ((other (drover-test-session "other" :engine 'claude-code :engine-id "other-session" :title "Other work"))
           (session (drover-schedule-test-session))
           (buffer (drover-schedule-test-buffer))
           (job (drover-schedule-test-job))
           (run (drover-schedule-test-start job)))
      (should (eq (plist-get run :buffer) buffer))
      (push other drover-test-sessions)
      (drover-schedule-test-buffer "other")
      ;; Its conversation shows in another buffer, the one it had in none.
      (setf (alist-get "fixture" drover-schedule-test-buffers nil nil #'equal) nil)
      (let ((shown (drover-schedule-test-buffer)))
        (with-current-buffer buffer
          (setq-local drover-session-at-point-function #'ignore))
        (drover-schedule--poll job run)
        (should (eq (plist-get run :buffer) shown))
        (should (eq (plist-get job :status) 'waiting))
        (should-not (plist-get job :error))
        (drover-schedule--poll job run)
        (should (length= drover-schedule-test-submitted 1)))
      (kill-buffer buffer)
      (should (equal (drover-schedule--shown-line nil) "its buffer shows no session yet"))
      (should (equal (drover-schedule--shown-line (drover-test-session "new" :engine 'claude-code))
                     "its buffer shows a session whose conversation is not known yet"))
      (should (equal (drover-schedule--shown-line other)
                     "its buffer shows another session, Other work (claude-code/other-session)"))
      (should (equal (drover-schedule--shown-line session)
                     "its buffer shows another session, Session fixture (claude-code/fixture-session)")))))

(ert-deftest drover-schedule-test-buffer-not-yet ()
  "A buffer opened for the conversation is waited for while it shows none or another, and never opened twice."
  (drover-schedule-test-state
    (let* ((drover--resumers nil)
           (drover--resumer-properties nil)
           (opened 0)
           (shows nil)
           (other (drover-test-session "other" :engine 'claude-code :engine-id "other-session" :title "Other work")))
      (drover-schedule-test-session)
      (drover-register-resumer 'claude-code 'fake
                               (lambda (&rest _)
                                 (cl-incf opened)
                                 (let ((buffer (drover-schedule-test-buffer "resumed")))
                                   (with-current-buffer buffer
                                     (setq-local drover-session-at-point-function (lambda () shows)))
                                   buffer)))
      (let* ((job (drover-schedule-test-job))
             (run (drover-schedule-test-start job)))
        (dolist (case (list (cons nil "its buffer shows no session yet")
                            (cons other "its buffer shows another session, Other work (claude-code/other-session)")))
          (setq shows (car case))
          (plist-put run :spent (* 2 drover-schedule-wait-seconds))
          (drover-schedule--poll job run)
          (should (eq (plist-get job :status) 'waiting))
          (should (equal (plist-get job :error) (cdr case))))
        (should (= opened 1))
        (setq shows (drover-find 'fake "fixture"))
        (drover-schedule--poll job run)
        (should (length= drover-schedule-test-submitted 1))))))

(ert-deftest drover-schedule-test-buffer-closed ()
  "A buffer closed before the prompt went opens again, in no window once its own was closed."
  (drover-schedule-test-state
    (let* ((drover--resumers nil)
           (drover--resumer-properties nil)
           (opened 0)
           (displayed 0)
           (drover-schedule-display-function (lambda (&rest _) (cl-incf displayed) nil)))
      (drover-schedule-test-session)
      (drover-register-resumer 'claude-code 'fake
                               (lambda (&rest _) (cl-incf opened) (drover-schedule-test-buffer)))
      (let* ((buffer (drover-schedule-test-buffer))
             (job (drover-schedule-test-job))
             (run (drover-schedule-test-start job)))
        (kill-buffer buffer)
        (drover-schedule--poll job run)
        (should (eq (plist-get job :status) 'waiting))
        (should (equal (plist-get job :error) "its buffer was closed"))
        (should (= opened 0))
        ;; Looked for first, where something reads the conversation.
        (drover-schedule--poll job run)
        (drover-schedule--poll job run)
        (should (= opened 1))
        (should (= displayed 1))
        (drover-schedule--poll job run)
        (should (length= drover-schedule-test-submitted 1))))))

(ert-deftest drover-schedule-test-conversation-gone ()
  "A conversation that does not open and no longer exists fails its prompt; one that does opens again."
  (drover-schedule-test-state
    (let* ((drover--resumers nil)
           (drover--resumer-properties nil)
           (opened 0)
           (found 'absent))
      (drover-test-register-engine 'claude-code :directory #'ignore
                                   :received (lambda (_query callback) (funcall callback found)))
      (drover-register-resumer 'claude-code 'fake
                               (lambda (_id _directory _then else)
                                 (cl-incf opened)
                                 (funcall else "No such conversation"))
                               :by-id t :async t)
      (let* ((job (drover-schedule-test-job))
             (run (drover-schedule-test-start job)))
        (should (eq (plist-get job :status) 'waiting))
        (should (equal (plist-get job :error) "No such conversation"))
        (drover-schedule--poll job run)
        (drover-schedule--poll job run)
        (should (= opened 2))
        (should (eq (plist-get job :status) 'waiting))
        (setq found 'gone)
        (drover-schedule--poll job run)
        (should (eq (plist-get job :status) 'failed))
        (should (equal (plist-get job :error) "Its conversation no longer exists"))
        (should (= opened 2)))
      ;; Shown by a running front end, it exists, though nothing is recorded of it yet: it did not go.
      (drover-schedule-test-session)
      (drover-schedule-test-buffer)
      (let* ((job (drover-schedule-test-job))
             (run (drover-schedule-test-lose job)))
        (plist-put job :uncertain 1.0)
        (drover-schedule--poll job run)
        (should (eq (plist-get job :status) 'waiting))
        (should-not (plist-get job :uncertain))
        (drover-schedule--poll job run)
        (should (length= drover-schedule-test-submitted 2))))))

;; Emacs does not declare it special: bound here, `featurep' reads it.
(defvar features)

(ert-deftest drover-schedule-test-reader-of-host ()
  "A prompt that may have gone to another host waits for its link, not on yet as Emacs starts."
  (drover-schedule-test-state
    (let ((job (drover-schedule-add (plist-put (drover-schedule-test-target) :link "agent-session://aiur/claude-code/x")
                                    (time-add (current-time) 3600) "over there"))
          (asked nil))
      (plist-put job :uncertain 1.0)
      (let ((run (let ((features (remq 'drover-remote features)))
                   (drover-schedule-test-start job))))
        (should (eq (plist-get job :status) 'waiting))
        (should (string-search "aiur is not connected" (plist-get job :error)))
        (cl-letf (((symbol-function 'drover-remote-schedule-received)
                   (lambda (&rest arguments) (push arguments asked))))
          (let ((features (append '(drover-remote drover-remote-schedule) features)))
            (drover-schedule--poll job run)))
        (should (equal (car (car asked)) "aiur"))
        (should (eq (plist-get (nth 1 (car asked)) :engine) 'claude-code))))))

(ert-deftest drover-schedule-test-options-lost ()
  "Options that did not apply as the connection was lost are applied again; those refused fail the prompt."
  (drover-schedule-test-state
    (drover-schedule-test-session)
    (let ((buffer (drover-schedule-test-buffer)))
      (pcase-dolist (`(,reason ,slept ,blocker ,status)
                     (list (list "Effort refused" nil nil 'failed)
                           (list (propertize "Effort refused" 'drover-failure 'refused) nil "not connected" 'failed)
                           (list (propertize "No answer" 'drover-failure 'lost) nil nil 'waiting)
                           (list "Timed out setting effort" t nil 'waiting)
                           (list "Not connected" nil "the session is not connected" 'waiting)))
        (let* ((job (drover-schedule-test-job))
               (run (list :buffer buffer))
               (drover-schedule-test-blocker blocker))
          (setf (plist-get job :options) '(:variant high))
          (puthash (plist-get job :id) run (drover-schedule--active))
          (cl-letf (((symbol-function 'drover-prompt-apply-options)
                     (lambda (_session _options _then &optional else)
                       (let ((drover-step-timeout (if slept 0 drover-step-timeout)))
                         (funcall else reason)))))
            (drover-schedule--send job run))
          (should (eq (plist-get job :status) status))
          (should-not (plist-get job :uncertain))
          (should (equal (plist-get job :error) reason))
          (when (eq status 'waiting) (drover-schedule-cancel job))))
      (should-not drover-schedule-test-submitted))))

(ert-deftest drover-schedule-test-next-in-turn ()
  "The prompts due for one conversation wait for the one before, and go as soon as it is over, in order."
  (drover-schedule-test-state
    (drover-schedule-test-session)
    (drover-schedule-test-buffer)
    (let* ((first (drover-schedule-test-job))
           (second (drover-schedule-test-job))
           (third (drover-schedule-test-job))
           (later (drover-schedule-test-job))
           (armed nil))
      (setf (plist-get second :due) (- (float-time) 20)
            (plist-get third :due) (- (float-time) 10))
      (drover-schedule-test-start first)
      (drover-schedule--run (plist-get third :id))
      (drover-schedule--run (plist-get second :id))
      (cl-letf (((symbol-function 'drover-schedule--arm) (lambda (job &optional delay) (push (cons job delay) armed))))
        (drover-schedule-cancel first))
      (should (equal (nreverse armed) (list (cons second 0) (cons third 0))))
      (should (eq (plist-get later :status) 'pending)))))

(ert-deftest drover-schedule-test-followed-uncertain ()
  "A prompt following one that may have gone waits for the turn that one started, once it is found."
  (drover-schedule-test-state
    (drover-test-register-engine 'claude-code :directory #'ignore
                                 :received (lambda (_query callback) (funcall callback 'received (float-time))))
    (let ((state (list 'idle (- (float-time) 600))))
      (drover-schedule-test-chain state
        (pcase-let ((`(,threads ,turns) (drover-schedule-add-chain (drover-schedule-test-target)
                                                                   '("/threads" "/turns"))))
          (drover-schedule-test-go threads)
          (funcall (nth 3 (car drover-schedule-test-submitted)) "Connection lost")
          (should (plist-get threads :uncertain))
          (drover-schedule-test-turn state 'working)
          (should (numberp (plist-get turns :started)))
          (drover-schedule-test-turn state 'idle)
          (should (drover-schedule--turn-waiting-p turns))
          (drover-schedule--poll threads (gethash (plist-get threads :id) (drover-schedule--active)))
          (should (eq (plist-get threads :status) 'sent))
          (drover-schedule--turn-check)
          (should-not (drover-schedule--turn-waiting-p turns)))))))

;;;; Waiting for a turn to end

(defmacro drover-schedule-test-turns (statuses &rest body)
  "Run BODY with drover listing the fixture's session in the first of STATUSES.
STATUSES is a variable holding a list: its car is the status of the
session, nil for a session drover does not list.  Starting drover's
backends does nothing."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'drover-start) #'ignore)
             ((symbol-function 'drover-known-sessions)
              (lambda (&rest _)
                (and (car ,statuses)
                     (list (drover-test-session "fixture" :engine 'claude-code :engine-id "fixture-session"
                                                :status (car ,statuses)))))))
     ,@body))

(ert-deftest drover-schedule-test-prompt-turn-end ()
  "From drover's prompt, the session comes first, and its running turn is offered and waited for."
  (drover-schedule-test-state
    (let ((statuses (list 'working)) (asked nil))
      (drover-schedule-test-turns statuses
        (drover-schedule-test-prompt (drover-schedule-test-model 'claude-code)
          (setf (drover-session-status session) 'retrying)
          (cl-letf (((symbol-function 'drover-prompt-read-target)
                     (lambda (_prompt &rest _) (push 'session asked) session))
                    ((symbol-function 'drover-schedule-read-when)
                     (lambda (&optional turn)
                       (push (list 'when turn) asked)
                       (drover-schedule-test-chosen 'turn-end))))
            (drover-schedule-prompt))
          (should (memq #'drover-schedule--turn-check drover-changed-hook))
          ;; The session first, then the time, offering the end of its turn.
          (should (equal (reverse asked) '(session (when t))))
          (should-not (buffer-live-p prompt-buf))
          (let ((job (car (drover-schedule--jobs))))
            (should (drover-schedule--turn-waiting-p job))
            (should (equal (plist-get job :prompt) "Look:\n```sh\nls\n```"))
            (should (drover-model-p (plist-get (plist-get job :options) :model)))
            (should (= 0 (hash-table-count (drover-schedule--timers))))
            ;; Working, then waiting for an answer, are the turn still.
            (drover-schedule--turn-check)
            (setcar statuses 'waiting)
            (drover-schedule--turn-check)
            (should (drover-schedule--turn-waiting-p job))
            (should (= 0 (hash-table-count (drover-schedule--timers))))
            ;; Done: the prompt gets a time, now, and is armed and saved.
            (setcar statuses 'done)
            (drover-schedule--turn-check)
            (should-not (drover-schedule--turn-waiting-p job))
            (should (<= (plist-get job :due) (float-time)))
            (should (gethash (plist-get job :id) (drover-schedule--timers)))
            (cl-letf (((symbol-function 'drover-schedule--turn-check) #'ignore))
              (drover-schedule-test-reload))
            (should (numberp (plist-get (car (drover-schedule--jobs)) :due)))
            (should (plist-get (car (drover-schedule--jobs)) :turn)))))))
  ;; An idle session is offered no turn's end.
  (drover-schedule-test-state
    (drover-schedule-test-prompt nil
      (cl-letf (((symbol-function 'drover-schedule-read-when)
                 (lambda (&optional turn) (should-not turn) (drover-schedule-test-chosen))))
        (drover-schedule-prompt))
      (should (numberp (plist-get (car (drover-schedule--jobs)) :due))))))

(ert-deftest drover-schedule-test-turn-end-on-restore ()
  "Restored, a prompt waiting for a turn goes to a session idle at once, and waits for one at work."
  (drover-schedule-test-state
    (let ((statuses (list 'working)))
      (drover-schedule-test-turns statuses
        (let ((job (drover-schedule-add-after-turn (drover-schedule-test-target) "next" "when turn ends")))
          (should (drover-schedule--turn-waiting-p job))
          (should (equal (plist-get job :instruction) "when turn ends"))
          (drover-schedule-test-reload)
          (should (drover-schedule--turn-waiting-p (car (drover-schedule--jobs))))
          (should (= 0 (hash-table-count (drover-schedule--timers))))
          (setcar statuses 'idle)
          (drover-schedule-test-reload)
          (should-not (drover-schedule--turn-waiting-p (car (drover-schedule--jobs))))
          (should (gethash (plist-get (car (drover-schedule--jobs)) :id) (drover-schedule--timers))))))
    ;; Not listed: a terminal's turn ended with it; a service's, once the
    ;; backend lists all it runs; a backend not loaded tells nothing.
    (let ((statuses (list nil)) (ready nil))
      (drover-test-register-simple 'terminal nil :runs-in-buffer t)
      (drover-test-register-simple 'service nil :ready (lambda () ready))
      (drover-schedule-test-turns statuses
        (let ((terminal (drover-schedule-add-after-turn (plist-put (drover-schedule-test-target) :backend 'terminal)
                                                        "a"))
              (service (drover-schedule-add-after-turn (plist-put (drover-schedule-test-target) :backend 'service)
                                                       "b"))
              (unloaded (drover-schedule-add-after-turn (plist-put (drover-schedule-test-target) :backend 'unloaded)
                                                        "c")))
          (should-not (drover-schedule--turn-waiting-p terminal))
          (should (drover-schedule--turn-waiting-p service))
          (setq ready t)
          (drover-schedule--turn-check)
          (should-not (drover-schedule--turn-waiting-p service))
          (should (drover-schedule--turn-waiting-p unloaded)))))))

;;;; Chains: a prompt after the turn another starts

(defmacro drover-schedule-test-chain (state &rest body)
  "Run BODY with drover listing the fixture's session as STATE tells.
STATE is a variable holding (STATUS SINCE): the status of the session,
nil for a session drover does not list, and when it began.  The
fixture's session is served with a buffer, which takes prompts.
Starting drover's backends does nothing."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'drover-start) #'ignore)
             ((symbol-function 'drover-known-sessions)
              (lambda (&rest _)
                (and (car ,state)
                     (list (drover-test-session "fixture" :engine 'claude-code :engine-id "fixture-session"
                                                :status (car ,state) :since (cadr ,state)))))))
     (drover-schedule-test-session)
     (drover-schedule-test-buffer)
     ,@body))

(defun drover-schedule-test-turn (state status)
  "Have the session STATE describes be STATUS from now, and drover hear of it."
  (setcar state status)
  (setcar (cdr state) (float-time))
  (drover-schedule--turn-check))

(defun drover-schedule-test-go (job)
  "Deliver JOB, due, as its timer would: submitted to the fixture's buffer.
Return the text submitted, its front end not having answered yet."
  (should (numberp (plist-get job :due)))
  (drover-schedule--run (plist-get job :id))
  (when-let* ((run (gethash (plist-get job :id) (drover-schedule--active))))
    (drover-schedule--poll job run))
  (should (eq (plist-get job :status) 'sending))
  (nth 1 (car drover-schedule-test-submitted)))

(defun drover-schedule-test-took ()
  "Have the fixture's front end take the prompt submitted last."
  (funcall (nth 2 (car drover-schedule-test-submitted))))

(ert-deftest drover-schedule-test-chain-after-the-turn-started ()
  "The second prompt goes once the turn the first starts ran and ended, never before."
  (drover-schedule-test-state
    (let ((state (list 'idle (- (float-time) 600))))
      (drover-schedule-test-chain state
        (pcase-let ((`(,threads ,turns) (drover-schedule-add-chain (drover-schedule-test-target)
                                                                   '("/threads" "/turns") "when turn ends")))
          ;; Idle: the first goes at once; the second waits for it.
          (should (numberp (plist-get threads :due)))
          (should (drover-schedule--turn-waiting-p turns))
          (should (equal (plist-get turns :follows) (plist-get threads :id)))
          (should (equal (drover-schedule--when turns) "after the turn /threads starts"))
          (should (equal (drover-schedule-test-go threads) "/threads"))
          ;; Submitted: the session idle still, the turn not reported yet.
          (should (numberp (plist-get turns :went)))
          (drover-schedule--turn-check)
          (should (drover-schedule--turn-waiting-p turns))
          (drover-schedule-test-took)
          (should (eq (plist-get threads :status) 'sent))
          (drover-schedule--turn-check)
          (should (drover-schedule--turn-waiting-p turns))
          ;; The turn of /threads runs, asks, then ends.
          (drover-schedule-test-turn state 'working)
          (should (numberp (plist-get turns :started)))
          (drover-schedule-test-turn state 'waiting)
          (should (drover-schedule--turn-waiting-p turns))
          (should (length= drover-schedule-test-submitted 1))
          (drover-schedule-test-turn state 'idle)
          (should-not (drover-schedule--turn-waiting-p turns))
          (should (equal (drover-schedule-test-go turns) "/turns"))
          (drover-schedule-test-took)
          (should (eq (plist-get turns :status) 'sent))
          (should (equal (mapcar #'cadr drover-schedule-test-submitted) '("/turns" "/threads"))))))))

(ert-deftest drover-schedule-test-chain-short-turn ()
  "A turn too short to be seen running ends the wait once it ended unseen, never once seen alone."
  (drover-schedule-test-state
    (let ((state (list 'done (- (float-time) 600))))
      (drover-schedule-test-chain state
        (pcase-let ((`(,threads ,turns) (drover-schedule-add-chain (drover-schedule-test-target)
                                                                   '("/threads" "/turns"))))
          (drover-schedule-test-go threads)
          ;; The turn before, seen meanwhile, tells nothing.
          (drover-schedule-test-turn state 'idle)
          (drover-schedule-test-took)
          (drover-schedule--turn-check)
          (should (drover-schedule--turn-waiting-p turns))
          ;; Done since /threads went: its turn ran, unseen.
          (drover-schedule-test-turn state 'done)
          (should-not (drover-schedule--turn-waiting-p turns)))))))

(ert-deftest drover-schedule-test-chain-after-a-running-turn ()
  "A session at work gets the first prompt once its turn ended, the second after the turn that one starts."
  (drover-schedule-test-state
    (let ((state (list 'working (- (float-time) 600))))
      (drover-schedule-test-chain state
        (pcase-let ((`(,threads ,turns) (drover-schedule-add-chain (drover-schedule-test-target)
                                                                   '("/threads" "/turns"))))
          (should (drover-schedule--turn-waiting-p threads))
          (should (drover-schedule--turn-waiting-p turns))
          ;; The running turn is not the one /turns waits for.
          (drover-schedule-test-turn state 'retrying)
          (should (drover-schedule--turn-waiting-p threads))
          (should-not (plist-get turns :started))
          (drover-schedule-test-turn state 'idle)
          (should-not (drover-schedule--turn-waiting-p threads))
          (should (drover-schedule--turn-waiting-p turns))
          (drover-schedule-test-go threads)
          (drover-schedule-test-took)
          (drover-schedule-test-turn state 'working)
          (drover-schedule-test-turn state 'done)
          (should-not (drover-schedule--turn-waiting-p turns))
          (should (equal (drover-schedule-test-go turns) "/turns")))))))

(ert-deftest drover-schedule-test-chain-turn-told-before-taken ()
  "A turn the service tells before it answers the submission is the one the next prompt waits for."
  (drover-schedule-test-state
    (let ((state (list 'idle (- (float-time) 600))))
      (drover-schedule-test-chain state
        (pcase-let ((`(,threads ,turns) (drover-schedule-add-chain (drover-schedule-test-target)
                                                                   '("/threads" "/turns"))))
          (drover-schedule-test-go threads)
          (drover-schedule-test-turn state 'working)
          (should (numberp (plist-get turns :started)))
          (drover-schedule-test-took)
          (drover-schedule-test-turn state 'idle)
          (should-not (drover-schedule--turn-waiting-p turns)))))))

(ert-deftest drover-schedule-test-chain-through-restarts ()
  "The chain is kept in the queue's file: before the first went, and while its turn runs."
  (drover-schedule-test-state
    (let ((state (list 'working (- (float-time) 600))))
      (drover-schedule-test-chain state
        (drover-schedule-add-chain (drover-schedule-test-target) '("/threads" "/turns"))
        (cl-flet ((jobs () (let ((jobs (drover-schedule--jobs)))
                             (list (seq-find (lambda (job) (equal (plist-get job :prompt) "/threads")) jobs)
                                   (seq-find (lambda (job) (equal (plist-get job :prompt) "/turns")) jobs)))))
          (drover-schedule-test-reload)
          (pcase-let ((`(,threads ,turns) (jobs)))
            (should (drover-schedule--turn-waiting-p threads))
            (should (equal (plist-get turns :follows) (plist-get threads :id)))
            (drover-schedule-test-turn state 'idle)
            (drover-schedule-test-go threads)
            (drover-schedule-test-took)
            (drover-schedule-test-turn state 'working))
          (drover-schedule-test-reload)
          (pcase-let ((`(,threads ,turns) (jobs)))
            (should (eq (plist-get threads :status) 'sent))
            (should (numberp (plist-get turns :went)))
            (should (numberp (plist-get turns :started)))
            (should (drover-schedule--turn-waiting-p turns))
            ;; The turn ended while Emacs did not run: restored, the prompt goes.
            (setcar state 'idle)
            (drover-schedule-test-reload)
            (setq turns (cadr (jobs)))
            (should-not (drover-schedule--turn-waiting-p turns))
            (should (gethash (plist-get turns :id) (drover-schedule--timers)))))))))

(ert-deftest drover-schedule-test-chain-cancelled ()
  "Cancelling a prompt cancels those following it; one failing leaves them waiting for it."
  (drover-schedule-test-state
    (let ((state (list 'working (- (float-time) 600))))
      (drover-schedule-test-chain state
        (pcase-let ((`(,first ,second ,third)
                     (drover-schedule-add-chain (drover-schedule-test-target) '("/threads" "/turns" "/wrap"))))
          (should (equal (plist-get third :follows) (plist-get second :id)))
          (should (equal (drover-schedule--when third) "after the turn /turns starts"))
          (drover-schedule-cancel first)
          (should (eq (plist-get second :status) 'cancelled))
          (should (eq (plist-get third :status) 'cancelled))
          (should (string-search "/threads" (plist-get second :error))))
        (setcar state 'idle)
        (pcase-let ((`(,threads ,turns) (drover-schedule-add-chain (drover-schedule-test-target)
                                                                   '("/threads" "/turns"))))
          (drover-schedule-test-go threads)
          (funcall (nth 3 (car drover-schedule-test-submitted)) "refused" 'refused)
          (should (eq (plist-get threads :status) 'failed))
          (drover-schedule-test-turn state 'working)
          (drover-schedule-test-turn state 'idle)
          (should (drover-schedule--turn-waiting-p turns))
          (should-not (plist-get turns :started))
          ;; Retried, it goes, and the next waits for its turn.
          (drover-schedule-retry-job threads)
          (drover-schedule-test-go threads)
          (drover-schedule-test-took)
          (drover-schedule-test-turn state 'working)
          (drover-schedule-test-turn state 'idle)
          (should-not (drover-schedule--turn-waiting-p turns)))
        ;; A prompt waiting for an event, followed; the event called off.
        (drover-schedule-define-trigger 'restart "Emacs restart" :request (lambda () "test:restart"))
        (let* ((first (drover-schedule-add-after-trigger (drover-schedule-test-target) 'restart "/threads"))
               (next (car (drover-schedule-add-followers first '("/turns")))))
          (should (equal (drover-schedule--when next) "after the turn /threads starts"))
          (drover-schedule-fire "test:restart" "dismissed")
          (drover-schedule--turn-check)
          (should (eq (plist-get next :status) 'cancelled)))))))

(ert-deftest drover-schedule-test-chain-of-a-session ()
  "A chain for a session goes out of every window, its commands run as the front end runs them."
  (drover-schedule-test-state
    (let ((state (list 'idle (- (float-time) 600)))
          (ran nil)
          (displayed nil))
      (drover-schedule-test-chain state
        (apply #'drover-register-backend 'fake
               :commands (lambda (_session callback) (funcall callback '("threads" "turns")))
               :command (lambda (session name arguments options)
                          (push (list (drover-session-id session) name arguments) ran)
                          (funcall (plist-get options :then)))
               (alist-get 'fake drover--backends))
        (let* ((drover-schedule-display-function (lambda (&rest _) (setq displayed t) (selected-window)))
               (threads (drover-schedule-chain (drover-find 'fake "fixture") '("/threads" "/turns")))
               (turns (seq-find (lambda (job) (plist-get job :follows)) (drover-schedule--jobs))))
          (should (plist-get threads :hidden))
          (should (plist-get turns :hidden))
          (drover-schedule--run (plist-get threads :id))
          (drover-schedule--poll threads (gethash (plist-get threads :id) (drover-schedule--active)))
          (should (eq (plist-get threads :status) 'sent))
          (drover-schedule-test-turn state 'working)
          (drover-schedule-test-turn state 'idle)
          (drover-schedule--run (plist-get turns :id))
          (drover-schedule--poll turns (gethash (plist-get turns :id) (drover-schedule--active)))
          (should (eq (plist-get turns :status) 'sent))
          (should (equal ran '(("fixture" "turns" "") ("fixture" "threads" ""))))
          (should-not drover-schedule-test-submitted)
          (should-not displayed))
        (should-error (drover-schedule-chain (drover-find 'fake "fixture") nil) :type 'user-error)))))

;;;; The list

(ert-deftest drover-schedule-test-queue-view ()
  "The list shows when each prompt goes; r sends a waiting one now, k cancels, RET shows it."
  (let ((refresh (symbol-function 'drover-schedule--refresh)))
    (drover-schedule-test-state
      (let ((statuses (list 'working)))
        (drover-schedule-test-turns statuses
          (let ((job (drover-schedule-add-after-turn (drover-schedule-test-target) "later"))
                (other (drover-schedule-add-after-turn (drover-schedule-test-target) "never")))
            (should (drover-schedule-job-valid-p job))
            (should-not (drover-schedule-job-valid-p (plist-put (copy-sequence job) :turn "yes")))
            (unwind-protect
                (cl-letf (((symbol-function 'drover-schedule--refresh) refresh)
                          ((symbol-function 'pop-to-buffer) #'ignore))
                  (drover-schedule-list)
                  (with-current-buffer drover-schedule--list-buffer
                    (should (eq major-mode 'drover-schedule-list-mode))
                    (should (eq (keymap-lookup drover-schedule-list-mode-map "k") #'drover-schedule-cancel))
                    (should (eq (keymap-lookup drover-schedule-list-mode-map "r") #'drover-schedule-retry))
                    (should (eq (keymap-lookup drover-schedule-list-mode-map "RET") #'drover-schedule-inspect))
                    (should (eq (keymap-lookup drover-schedule-list-mode-map "+") #'drover-schedule-new))
                    (should (string-match-p "after the turn of Scheduler fixture" (buffer-string)))
                    (cl-letf (((symbol-function 'drover-schedule--at-point) (lambda () (drover-schedule-view job))))
                      (drover-schedule-inspect)
                      (should (string-match-p "Scheduled: after the turn of Scheduler fixture"
                                              (with-current-buffer "*drover scheduled prompt*" (buffer-string))))
                      (cl-letf (((symbol-function 'y-or-n-p)
                                 (lambda (prompt)
                                   (should (equal prompt "Send now instead of after the turn of Scheduler fixture? "))
                                   t)))
                        (drover-schedule-retry)))
                    (should (numberp (plist-get job :due)))
                    (should (gethash (plist-get job :id) (drover-schedule--timers)))
                    (drover-schedule-cancel other)
                    (should (eq (plist-get other :status) 'cancelled))
                    (should-not (drover-schedule--turn-waiting-p other))))
              (dolist (name (list drover-schedule--list-buffer "*drover scheduled prompt*"))
                (when (get-buffer name) (kill-buffer name))))))))))

(ert-deftest drover-schedule-test-dispatch ()
  "The menu lists scheduled prompts with #, which loads nothing until used."
  (should (eq (plist-get (cdr (transient-get-suffix 'drover-dispatch "#")) :command) #'drover-schedule-list))
  (should (commandp #'drover-schedule-list)))

(ert-deftest drover-schedule-test-prints-in-proportion ()
  "The queue prints in proportion to its prompts, deliveries in progress included.
Emacs prints a value whole in an error's data, or as `format' does: a
prompt or a delivery leading back to the queue would print it all again."
  (drover-schedule-test-state
    (let ((drover-schedule-test-blocker "the input holds a draft")
          (jobs nil))
      (dotimes (i 100)
        (let ((id (format "s%d" i)))
          (push (drover-test-session id :engine 'claude-code :engine-id (concat id "-session"))
                drover-test-sessions)
          (push (cons id (drover-schedule-add (drover-schedule-test-target (concat id "-session"))
                                              (time-add (current-time) 3600) (format "check %d" i)))
                jobs)
          (drover-schedule-add (drover-schedule-test-target (concat id "-session"))
                               (time-add (current-time) 7200) (format "then %d" i))))
      ;; Half wait for their sessions to take a prompt.  Only these have
      ;; a buffer: the process of each holds four descriptors, and macOS
      ;; allows a process 256 by default.
      (pcase-dolist (`(,id . ,job) (seq-take jobs 50))
        (drover-schedule-test-buffer id)
        (drover-schedule--run (plist-get job :id))
        (should (eq (plist-get job :status) 'waiting)))
      (setq jobs (mapcar #'cdr jobs))
      (let ((job (car jobs)))
        (drover-test-prints-in-proportion
         200 (list (cons "a prompt" job)
                   (cons "a delivery" (gethash (plist-get job :id) (drover-schedule--active)))))))))

;;;; A host with no graphical terminal

(ert-deftest drover-schedule-test-display-headless ()
  "With no graphical terminal, as in batch or on a daemon, delivery opens no frame."
  (should-not (drover-schedule-graphic-terminal))
  (should (eq (drover-schedule-display-default nil "Title") 'hidden))
  (should (eq (drover-schedule-display-frame nil "Title") 'hidden))
  (should (eq (default-value 'drover-schedule-display-function) #'drover-schedule-display-default))
  (drover-schedule-test-state
    (drover-schedule-test-session)
    (let* ((buffer (drover-schedule-test-buffer))
           (job (drover-schedule-test-job))
           (frames (frame-list))
           (windows (mapcar #'window-buffer (window-list)))
           (drover-schedule-display-function #'drover-schedule-display-default)
           run)
      (drover-schedule--run (plist-get job :id))
      (setq run (gethash (plist-get job :id) (drover-schedule--active)))
      (should (plist-get run :hidden))
      (should-not (plist-get run :window))
      (should (eq (plist-get run :buffer) buffer))
      (drover-schedule--poll job run)
      (should (equal (cadr (car drover-schedule-test-submitted)) "check"))
      (should (equal (frame-list) frames))
      (should (equal (mapcar #'window-buffer (window-list)) windows))
      ;; Nothing of it is saved: the next delivery asks the display again.
      (should-not (plist-get job :hidden)))))

(ert-deftest drover-schedule-test-display-hidden-resume ()
  "A conversation resumed while no terminal is graphical resumes out of every window."
  (drover-schedule-test-state
    (let ((drover--resumers nil)
          (drover--resumer-properties nil)
          (actions nil)
          (drover-schedule-display-function #'drover-schedule-display-default))
      (drover-schedule-test-session)
      (drover-register-resumer 'claude-code 'fake
                               (lambda (_id _directory)
                                 (push (list display-buffer-overriding-action inhibit-interaction) actions)
                                 (drover-schedule-test-buffer)))
      (let ((job (drover-schedule-test-job)))
        (drover-schedule--run (plist-get job :id))
        (should (equal actions '(((display-buffer-no-window (allow-no-window . t)) t))))
        (should (eq (plist-get job :status) 'waiting))))))

(ert-deftest drover-schedule-test-display-graphic ()
  "With a graphical terminal, the default makes a frame there, whichever terminal is selected."
  (let ((made nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional display) (eq display 'screen)))
              ((symbol-function 'terminal-list) (lambda () (list (frame-terminal) 'screen)))
              ((symbol-function 'make-frame) (lambda (parameters) (push parameters made) (selected-frame)))
              ((symbol-function 'make-frame-visible) #'ignore))
      (should (eq (drover-schedule-graphic-terminal) 'screen))
      (should (eq (drover-schedule-display-default nil "Fix it") (selected-window))))
    (should (equal made '(((name . "Scheduled: Fix it") (terminal . screen)))))))

;;;; Recurring prompts

(defun drover-schedule-test-run-at (every after &optional anchor)
  "Return the run of EVERY after AFTER, from ANCHOR, as \"Day YYYY-MM-DD HH:MM\" in the test zone."
  (when-let* ((run (drover-schedule-next-run every (float-time after) (and anchor (float-time anchor))
                                             drover-schedule-test-zone)))
    (format-time-string "%a %F %R" (seconds-to-time run) drover-schedule-test-zone)))

(ert-deftest drover-schedule-test-parse-recurrence ()
  "Intervals, days and times read as recurrences; anything else is nil rather than a guess."
  (dolist (case '(("every 30m" (:interval 1800)) ("every 2 hours" (:interval 7200))
                  ("every hour" (:interval 3600)) ("Every  90 minutes" (:interval 5400))
                  ("every minute" (:interval 60))
                  ("every day 7:00" (:days (0 1 2 3 4 5 6) :at (7 . 0)))
                  ("every day at 7am" (:days (0 1 2 3 4 5 6) :at (7 . 0)))
                  ("daily at 18:30" (:days (0 1 2 3 4 5 6) :at (18 . 30)))
                  ("daily" (:days (0 1 2 3 4 5 6) :at (9 . 0)))
                  ("every morning" (:days (0 1 2 3 4 5 6) :at (9 . 0)))
                  ("every weekday 9am" (:days (1 2 3 4 5) :at (9 . 0)))
                  ("every weekend at noon" (:days (0 6) :at (12 . 0)))
                  ("every mon,wed,fri 18:00" (:days (1 3 5) :at (18 . 0)))
                  ("every Monday and Thursday at 8:15am" (:days (1 4) :at (8 . 15)))
                  ("every tue thu" (:days (2 4) :at (9 . 0)))
                  ("every sundays evening" (:days (0) :at (18 . 0)))
                  ("every day 7:00 UTC" (:days (0 1 2 3 4 5 6) :at (7 . 0) :zone "UTC"))
                  ("every day 7:00 in utc" (:days (0 1 2 3 4 5 6) :at (7 . 0) :zone "UTC"))
                  ("every day 7:00 EST5EDT,M3.2.0,M11.1.0"
                   (:days (0 1 2 3 4 5 6) :at (7 . 0) :zone "EST5EDT,M3.2.0,M11.1.0"))))
    (should (equal (drover-schedule-parse-recurrence (car case)) (list :every (cadr case))))
    (should (drover-schedule-recurrence-valid-p (cadr case)))
    ;; The time grammar reads them too.
    (should (equal (drover-schedule-parse-time (car case) (drover-schedule-test-now) drover-schedule-test-zone)
                   (list :every (cadr case)))))
  (dolist (text '("every" "every 0m" "every 30s" "every 2 days" "every fortnight" "every day 25:00"
                  "every day 13pm" "every 30m UTC" "every someday" "every day at" "every mon, funday"
                  "each day" "every day 7:00 Mars/Olympus_Mons" "in 30m" "tomorrow 7:00"))
    (should-not (drover-schedule-parse-recurrence text)))
  (dolist (every '((:interval 30) (:interval 60.5) (:interval 3600 :days (1)) (:days nil :at (9 . 0))
                   (:days (7) :at (9 . 0)) (:days (1 1) :at (9 . 0)) (:days (1) :at (24 . 0))
                   (:days (1) :at (9 . 0) :zone "../../etc/passwd") (:days (1))))
    (should-not (drover-schedule-recurrence-valid-p every))))

(ert-deftest drover-schedule-test-recurrence-zones ()
  "A zone this system does not know is refused, named; IANA names need the zone files."
  (should (drover-schedule-zone-known-p "UTC"))
  (should (drover-schedule-zone-known-p "EST5EDT,M3.2.0,M11.1.0"))
  (should-not (drover-schedule-zone-known-p "Mars/Olympus_Mons"))
  (should-not (drover-schedule-zone-known-p "../zoneinfo/UTC"))
  (should (equal (drover-schedule--split-zone "every day 7:00 Mars/Olympus_Mons")
                 '("every day 7:00" :unknown "Mars/Olympus_Mons")))
  (should (equal (drover-schedule--split-zone "every mon,wed,fri") '("every mon,wed,fri")))
  (should (equal (drover-schedule--unreadable "every day 7:00 Mars/Olympus_Mons")
                 "no time zone Mars/Olympus_Mons here"))
  (let ((drover-schedule-zoneinfo-directories nil))
    (with-environment-variables (("TZDIR" nil))
      (should-not (drover-schedule-zone-known-p "America/New_York"))))
  (let ((zoneinfo (seq-find (lambda (directory) (file-regular-p (expand-file-name "America/New_York" directory)))
                            drover-schedule-zoneinfo-directories)))
    (skip-unless zoneinfo)
    (should (drover-schedule-zone-known-p "America/New_York"))
    (should (equal (drover-schedule-parse-recurrence "every weekday 9am America/New_York")
                   '(:every (:days (1 2 3 4 5) :at (9 . 0) :zone "America/New_York"))))
    ;; 9:00 in New York is 14:00 UTC in winter.
    (should (equal (format-time-string "%F %R" (seconds-to-time
                                                (drover-schedule-next-run
                                                 '(:days (1 2 3 4 5) :at (9 . 0) :zone "America/New_York")
                                                 (float-time (encode-time '(0 0 12 1 12 2026 nil nil t)))))
                                       t)
                   "2026-12-01 14:00"))))

(ert-deftest drover-schedule-test-next-run ()
  "Clock times keep their hour across DST, skip a day lacking them, take the first of two; intervals count from their anchor."
  (let ((now (drover-schedule-test-now)))
    (should (equal (drover-schedule-test-run-at '(:days (0 1 2 3 4 5 6) :at (7 . 0)) now) "Sun 2026-11-01 07:00"))
    (should (equal (drover-schedule-test-run-at '(:days (0 1 2 3 4 5 6) :at (15 . 0)) now) "Sat 2026-10-31 15:00"))
    ;; Strictly after: a run at the very time is the next day's.
    (should (equal (drover-schedule-test-run-at '(:days (0 1 2 3 4 5 6) :at (14 . 0)) now) "Sun 2026-11-01 14:00"))
    (should (equal (drover-schedule-test-run-at '(:days (1 2 3 4 5) :at (9 . 0)) now) "Mon 2026-11-02 09:00"))
    (should (equal (drover-schedule-test-run-at '(:days (1 3 5) :at (18 . 0)) (drover-schedule-test-now 18 2 11))
                   "Wed 2026-11-04 18:00"))
    ;; The zone of the recurrence wins over the reader's.
    (should (equal (drover-schedule-test-run-at '(:days (0 1 2 3 4 5 6) :at (7 . 0) :zone "UTC") now)
                   "Sun 2026-11-01 02:00"))
    ;; 2:30 does not exist on 14 March 2027 in the test zone: the next day's.
    (should (equal (drover-schedule-test-run-at '(:days (0 1 2 3 4 5 6) :at (2 . 30)) (drover-schedule-test-now 12 13 3 2027))
                   "Mon 2027-03-15 02:30"))
    ;; 1:30 happens twice on 1 November 2026: the first, in daylight time,
    ;; on every platform, once that day.
    (let ((first (float-time (encode-time (list 0 30 1 1 11 2026 nil t drover-schedule-test-zone)))))
      (should (= (drover-schedule-next-run '(:days (0 1 2 3 4 5 6) :at (1 . 30)) (float-time now)
                                           nil drover-schedule-test-zone)
                 first))
      (should (equal (drover-schedule-test-run-at '(:days (0 1 2 3 4 5 6) :at (1 . 30)) (seconds-to-time first))
                     "Mon 2026-11-02 01:30"))
      (should (= (float-time (drover-schedule-parse-time "tomorrow 1:30" now drover-schedule-test-zone)) first))
      (should (= (float-time (drover-schedule-parse-time "in 1d" (drover-schedule-test-now 1 31 10)
                                                         drover-schedule-test-zone))
                 (- first 1800))))
    (let ((anchor (drover-schedule-test-now 14)))
      (should (equal (drover-schedule-test-run-at '(:interval 1800) (time-add anchor 2700) anchor)
                     "Sat 2026-10-31 15:00"))
      (should (equal (drover-schedule-test-run-at '(:interval 1800) anchor anchor) "Sat 2026-10-31 14:30"))
      ;; Elapsed time: an hour across the fall change reads 1:00 twice.
      ;; The first 1:00 is asked for by its daylight time: which one an
      ;; ambiguous time means is the platform's choice, the second on Windows.
      (should (equal (drover-schedule-test-run-at
                      '(:interval 3600)
                      (encode-time (list 0 0 1 1 11 2026 nil t drover-schedule-test-zone))
                      nil)
                     "Sun 2026-11-01 01:00")))))

(ert-deftest drover-schedule-test-describe-recurrence ()
  "Recurrences read as they were asked, the next run after them."
  (dolist (case '(((:interval 1800) "every 30 minutes") ((:interval 3600) "every hour")
                  ((:interval 7200) "every 2 hours") ((:interval 60) "every minute")
                  ((:days (0 1 2 3 4 5 6) :at (7 . 0)) "every day at 07:00")
                  ((:days (1 2 3 4 5) :at (9 . 0)) "every weekday at 09:00")
                  ((:days (0 6) :at (10 . 30)) "every Saturday and Sunday at 10:30")
                  ((:days (1 3 5) :at (18 . 0) :zone "UTC") "every Monday, Wednesday and Friday at 18:00 UTC")
                  ((:days (4) :at (8 . 5)) "every Thursday at 08:05")))
    (should (equal (drover-schedule-describe-recurrence (car case)) (cadr case))))
  (should (equal (drover-schedule-describe '(:every (:days (1 2 3 4 5) :at (9 . 0)))
                                           (drover-schedule-test-now) drover-schedule-test-zone)
                 "every weekday at 09:00, next Mon 2 Nov 09:00")))

(defun drover-schedule-test-recurring (every &optional prompt)
  "Schedule PROMPT, \"brief\" by default, for the fixture's target at each run of EVERY."
  (drover-schedule-add-recurring (drover-schedule-test-target) every (or prompt "brief")))

(defun drover-schedule-test-copies (job)
  "Return the copies JOB, a recurring prompt, sent, the newest first."
  (seq-filter (lambda (other) (equal (plist-get other :recurrence) (plist-get job :id))) (drover-schedule--jobs)))

(defun drover-schedule-test-due (job seconds-ago)
  "Make the recurring prompt JOB due SECONDS-AGO, its runs counting from then, and run its timer."
  (let ((due (- (float-time) seconds-ago)))
    (setf (plist-get job :due) due (plist-get job :created) due)
    (drover-schedule--run (plist-get job :id))))

(ert-deftest drover-schedule-test-recurring-fires ()
  "A recurring prompt sends a copy at each run and stays due at its next, across restarts."
  (drover-schedule-test-state
    (let ((job (drover-schedule-test-recurring '(:interval 1800))))
      (should (drover-schedule-job-valid-p job))
      (should (< (abs (- (plist-get job :due) (+ (plist-get job :created) 1800))) 1))
      (should (gethash (plist-get job :id) (drover-schedule--timers)))
      (should (equal (drover-schedule--status-text job) "recurring"))
      (should (string-prefix-p "every 30 minutes, next " (drover-schedule--when job)))
      (drover-schedule-test-due job 1)
      (let ((copies (drover-schedule-test-copies job)))
        (should (length= copies 1))
        (should (equal (plist-get (car copies) :prompt) "brief"))
        (should (equal (plist-get (car copies) :origin) "recurring"))
        (should (eq (plist-get (car copies) :status) 'pending))
        (should (equal (plist-get (car copies) :link) (plist-get job :link))))
      (should (eq (plist-get job :status) 'pending))
      (should (= (plist-get job :fired) 1))
      (should (> (plist-get job :due) (float-time)))
      (should (gethash (plist-get job :id) (drover-schedule--timers)))
      (should (equal (drover-schedule--status-text job) "recurring, 1 sent"))
      ;; Its copy not gone yet, the next run is skipped rather than stacked.
      (drover-schedule-test-due job 1)
      (should (length= (drover-schedule-test-copies job) 1))
      (should (= (plist-get job :skipped) 1))
      (should (equal (drover-schedule--status-text job) "recurring, 1 sent, 1 skipped"))
      (setf (plist-get (car (drover-schedule-test-copies job)) :status) 'sent)
      (drover-schedule--save)
      (drover-schedule-test-reload)
      (let ((job (drover-schedule--job (plist-get job :id))))
        (should (eq (plist-get job :status) 'pending))
        (should (equal (plist-get job :every) '(:interval 1800)))
        (should (gethash (plist-get job :id) (drover-schedule--timers)))
        (drover-schedule-test-due job 1)
        (should (length= (drover-schedule-test-copies job) 2))
        (should (= (plist-get job :fired) 2))))))

(ert-deftest drover-schedule-test-recurring-catch-up ()
  "Runs missed are skipped, but for one copy as the option says; a late timer is on time."
  (dolist (case '((t 1 3) (nil 0 4) (600 0 4) (3600 1 3)))
    (drover-schedule-test-state
      (let ((drover-schedule-recurrence-catch-up (nth 0 case))
            (job (drover-schedule-test-recurring '(:interval 3600))))
        ;; Four runs fell due, the latest half an hour ago.
        (drover-schedule-test-due job (+ (* 3 3600) 1800))
        (should (length= (drover-schedule-test-copies job) (nth 1 case)))
        (should (= (plist-get job :skipped) (nth 2 case)))
        (should (< (abs (- (plist-get job :due) (+ (float-time) 1800))) 2)))))
  (drover-schedule-test-state
    (let ((drover-schedule-recurrence-catch-up nil)
          (job (drover-schedule-test-recurring '(:interval 3600))))
      ;; The latest run a minute ago: its timer came late, not missed.
      (drover-schedule-test-due job (+ 3600 60))
      (should (length= (drover-schedule-test-copies job) 1))
      (should (= (plist-get job :skipped) 1)))))

(ert-deftest drover-schedule-test-recurring-restored-overdue ()
  "A recurring prompt overdue as the queue is read again catches up once, then keeps its runs."
  (drover-schedule-test-state
    (let* ((job (drover-schedule-test-recurring '(:interval 3600)))
           (due (- (float-time) (* 5 3600) 1800)))
      (setf (plist-get job :due) due (plist-get job :created) due)
      (drover-schedule--save)
      (drover-schedule-test-reload)
      (let ((job (drover-schedule--job (plist-get job :id))))
        (should (gethash (plist-get job :id) (drover-schedule--timers)))
        ;; As its timer, armed at once, fires.
        (drover-schedule--run (plist-get job :id))
        (should (length= (drover-schedule-test-copies job) 1))
        (should (= (plist-get job :skipped) 5))
        (should (> (plist-get job :due) (float-time)))))))

(ert-deftest drover-schedule-test-recurring-copies-pruned ()
  "Only the newest copies that went stay in the queue."
  (drover-schedule-test-state
    (let ((drover-schedule-recurrence-keep 2)
          (job (drover-schedule-test-recurring '(:interval 1800))))
      (dotimes (_ 4)
        (drover-schedule-test-due job 1)
        (setf (plist-get (car (drover-schedule-test-copies job)) :status) 'sent))
      (drover-schedule-test-due job 1)
      (let ((copies (drover-schedule-test-copies job)))
        (should (length= copies 3))
        (should (eq (plist-get (car copies) :status) 'pending))
        (should (= (seq-count (lambda (copy) (eq (plist-get copy :status) 'sent)) copies) 2))))))

(ert-deftest drover-schedule-test-recurring-retry-and-cancel ()
  "r sends a copy now and recurs on; k cancels; retried, it recurs from its next run, nothing caught up."
  (drover-schedule-test-state
    (let ((job (drover-schedule-test-recurring '(:days (0 1 2 3 4 5 6) :at (7 . 0)))))
      (should-error (drover-schedule-retry-job job))
      (drover-schedule-retry-job job t)
      (should (length= (drover-schedule-test-copies job) 1))
      (should (eq (plist-get job :status) 'pending))
      (should-error (drover-schedule-retry-job job t))
      (cl-letf (((symbol-function 'drover-schedule--at-point) (lambda () (drover-schedule-view job)))
                ((symbol-function 'y-or-n-p)
                 (lambda (prompt) (should (equal prompt "Send a copy now, still recurring every day at 07:00? ")) nil)))
        (drover-schedule-retry))
      (drover-schedule-cancel job)
      (should (eq (plist-get job :status) 'cancelled))
      (should-not (gethash (plist-get job :id) (drover-schedule--timers)))
      (should (equal (drover-schedule--when job) "every day at 07:00"))
      (setf (plist-get job :due) (- (float-time) (* 3 86400)))
      (drover-schedule-retry-job job)
      (should (eq (plist-get job :status) 'pending))
      (should (> (plist-get job :due) (float-time)))
      (should (< (plist-get job :due) (+ (float-time) 86401)))
      (should (gethash (plist-get job :id) (drover-schedule--timers))))))

(ert-deftest drover-schedule-test-recurring-validity ()
  "A recurring prompt is due, waits for no event, and keeps a recurrence of a known shape."
  (drover-schedule-test-state
    (let ((job (drover-schedule-test-recurring '(:interval 1800))))
      (should-not (drover-schedule-job-valid-p (plist-put (copy-sequence job) :every '(:interval 5))))
      (should-not (drover-schedule-job-valid-p (plist-put (copy-sequence job) :skipped -1)))
      (should-not (drover-schedule-job-valid-p (plist-put (copy-sequence job) :recurrence 'id)))
      (should-not (drover-schedule-job-valid-p (plist-put (plist-put (copy-sequence job) :due nil)
                                                          :turn t))))
    (should-error (drover-schedule-test-recurring '(:days (1) :at (9 . 0) :zone "Mars/Olympus_Mons")))
    (should-error (drover-schedule-test-recurring '(:interval 1800) " "))
    (should-error (drover-schedule-test-recurring '(:interval 10)))))

(ert-deftest drover-schedule-test-recurring-read ()
  "The reader takes a recurrence, shows its next run, and the list says when it goes."
  (drover-schedule-test-state
    (let ((now (current-time)))
      (should (string-match-p "\\`→ every weekday at 09:00, next "
                              (drover-schedule--preview-text "every weekday 9am")))
      (should (equal (substring-no-properties (drover-schedule--preview-text "every day 7:00 Mars/Olympus_Mons"))
                     "not a time"))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "every mon,wed,fri 18:00")))
        (let* ((chosen (drover-schedule-read-when))
               (job (drover-schedule-enqueue (drover-schedule-test-target) chosen "standup")))
          (should (equal (car chosen) '(:every (:days (1 3 5) :at (18 . 0)))))
          (should (equal (plist-get job :every) '(:days (1 3 5) :at (18 . 0))))
          (should (equal (plist-get job :instruction) "every mon,wed,fri 18:00"))
          (should (time-less-p now (seconds-to-time (plist-get job :due))))
          (should (string-prefix-p "every Monday, Wednesday and Friday at 18:00, next "
                                   (drover-schedule--when job))))))
    (let ((prompts nil) (inputs '("every day 7:00 Mars/Olympus_Mons" "every hour")))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (prompt &rest _) (push prompt prompts) (pop inputs))))
        (should (equal (car (drover-schedule-read-when)) '(:every (:interval 3600)))))
      (should (equal (car prompts) "Send when (no time zone Mars/Olympus_Mons here): ")))))

;;;; The ledger of deliveries

(defun drover-schedule-test-sent (job)
  "Finish JOB's delivery as sent, as its session took it."
  (let ((run (list :deadline (+ (float-time) 100))))
    (puthash (plist-get job :id) run (drover-schedule--active))
    (drover-schedule--finish job run 'sent)))

(ert-deftest drover-schedule-test-ledger ()
  "Each delivery, run skipped and end goes to the ledger, which outlives the queue's copies."
  (drover-schedule-test-state
    (let* ((drover-schedule-recurrence-keep 1)
           (since (- (float-time) 60))
           (once (drover-schedule-add (append (drover-schedule-test-target)
                                              (list :by "agent fake/fixture"
                                                    :by-link "agent-session:claude-code/fixture-session"))
                                      (time-add (current-time) 3600) "check once"))
           (job (drover-schedule-test-recurring '(:interval 1800) "package watch")))
      (drover-schedule-test-sent once)
      (drover-schedule-forget (plist-get once :id))
      (dotimes (_ 3)
        (drover-schedule-test-due job 1)
        (drover-schedule-test-sent (car (drover-schedule-test-copies job))))
      ;; Its copy not gone, the next run is skipped.
      (drover-schedule-test-due job 1)
      (drover-schedule-test-due job 1)
      (drover-schedule-cancel job)
      (should (length< (drover-schedule-test-copies job) 3))
      (let ((entries (drover-schedule-ledger since (+ (float-time) 1))))
        (should (equal (mapcar (lambda (entry) (list (plist-get entry :kind) (plist-get entry :status)
                                                     (plist-get entry :count)))
                               entries)
                       '(("once" "sent" nil)
                         ("copy" "sent" nil) ("copy" "sent" nil) ("copy" "sent" nil)
                         ("recurring" "skipped" 1)
                         ("recurring" "cancelled" nil))))
        (let ((first (car entries)))
          (should (equal (plist-get first :id) (plist-get once :id)))
          (should (equal (plist-get first :series) (plist-get once :id)))
          (should (equal (plist-get first :by-link) "agent-session:claude-code/fixture-session"))
          (should (equal (plist-get first :by) "agent fake/fixture"))
          (should (equal (plist-get first :prompt) "check once"))
          (should (equal (plist-get first :link) "agent-session:claude-code/fixture-session"))
          (should (numberp (plist-get first :sent))))
        (dolist (entry (cdr entries))
          (should (equal (plist-get entry :series) (plist-get job :id))))
        (should (equal (plist-get (car (last entries)) :when) "every 30 minutes")))
      (should-not (drover-schedule-ledger (+ (float-time) 1) (+ (float-time) 2))))))

(ert-deftest drover-schedule-test-ledger-rotated ()
  "Past its size the ledger starts a new file; both are read, a line that does not read left out."
  (drover-schedule-test-state
    (let ((drover-schedule-ledger-size 10)
          (since (- (float-time) 60))
          (first (drover-schedule-test-job))
          (second (drover-schedule-test-job)))
      (drover-schedule-test-sent first)
      (drover-schedule-test-sent second)
      (should (file-exists-p (concat (drover-schedule-ledger-file) ".1")))
      (write-region "{\"t\": 1" nil (drover-schedule-ledger-file) t 'silent)
      (should (equal (mapcar (lambda (entry) (plist-get entry :id))
                             (drover-schedule-ledger since (+ (float-time) 1)))
                     (list (plist-get first :id) (plist-get second :id)))))))

(ert-deftest drover-schedule-test-ledger-watch-and-restart ()
  "An event called off is told; a prompt Emacs stopped submitting only once what became of it is known."
  (drover-schedule-test-state
    (drover-schedule-test-with-restarts
      (let* ((since (- (float-time) 60))
             (waiting (drover-schedule-add-after-trigger (drover-schedule-test-target) 'emacs-restart "after it"))
             (job (drover-schedule-test-job)))
        (drover-schedule-fire-event 'emacs-restart "dismissed")
        (should (eq (plist-get waiting :status) 'cancelled))
        (setf (plist-get job :status) 'sending)
        (drover-schedule--save)
        (drover-schedule-test-reload)
        (cl-flet ((told () (mapcar (lambda (entry) (list (plist-get entry :id) (plist-get entry :status)))
                                   (drover-schedule-ledger since (+ (float-time) 1)))))
          (should (equal (told) (list (list (plist-get waiting :id) "cancelled"))))
          ;; Nothing reads its conversation here.
          (drover-schedule--run (plist-get job :id))
          (should (equal (told) (list (list (plist-get waiting :id) "cancelled")
                                      (list (plist-get job :id) "interrupted")))))))))

;;;; Callers nobody watches

(ert-deftest drover-schedule-test-when-text ()
  "Text is read as the reader reads it, without asking; why it reads as nothing is said."
  (drover-schedule-test-with-restarts
    (let ((now (current-time)))
      (should (eq (car (drover-schedule-when "when turn ends" now)) 'turn-end))
      (should (eq (car (drover-schedule-when "after Emacs restart" now)) 'emacs-restart))
      (should (equal (car (drover-schedule-when "every 30m" now)) '(:every (:interval 1800))))
      (should (time-equal-p (car (drover-schedule-when "in 2h" now)) (time-add now 7200)))
      (should (equal (cdr (drover-schedule-when " in 2h " now)) (list "in 2h" now nil)))
      (dolist (case '(("" "No time given") ("soon" "cannot read “soon” as a time")
                      ("11/4/2020" "Wed 4 Nov 2020 09:00 is past")
                      ("every day 7:00 Mars/Olympus_Mons" "no time zone Mars/Olympus_Mons here")))
        (should (equal (cadr (should-error (drover-schedule-when (car case) now) :type 'user-error))
                       (cadr case)))))))

(ert-deftest drover-schedule-test-session-named ()
  "A session is named by its conversation's link or its key; another host's or none is refused."
  (drover-schedule-test-state
    (let ((session (drover-schedule-test-session)))
      (should (equal (drover-session-key (drover-schedule-session-named "agent-session:claude-code/fixture-session"))
                     (drover-session-key session)))
      (should (equal (drover-session-key (drover-schedule-session-named "fake/fixture"))
                     (drover-session-key session)))
      (should (equal (drover-session-key (drover-schedule-session-named
                                          (format "agent-session://%s/claude-code/fixture-session" drover-host)))
                     (drover-session-key session)))
      (dolist (name '("agent-session:claude-code/nope" "fake/nope" "nobackend/fixture" "fixture" nil))
        (should-error (drover-schedule-session-named name) :type 'user-error))
      (should (string-match-p "runs on core"
                              (cadr (should-error (drover-schedule-session-named
                                                   "agent-session://core/claude-code/fixture-session")
                                                  :type 'user-error)))))))

(ert-deftest drover-schedule-test-for-session ()
  "A caller with no buffer schedules once, at a time, recurring or after an event; asking nobody."
  (drover-schedule-test-state
    (drover-schedule-test-events
      (let ((session (drover-schedule-test-session)))
        (drover-schedule-test-buffer)
        (let ((job (drover-schedule-for-session session "every weekday 7:00" "brief" '(:hidden t :by "agent"))))
          (should (equal (plist-get job :every) '(:days (1 2 3 4 5) :at (7 . 0))))
          (should (eq (plist-get job :hidden) t))
          (should (equal (plist-get job :by) "agent"))
          (should (gethash (plist-get job :id) (drover-schedule--timers))))
        (let ((job (drover-schedule-for-session session "in 90m" "check")))
          (should (< (abs (- (plist-get job :due) (+ (float-time) 5400))) 2)))
        (let ((job (drover-schedule-for-session session "after later event" "go on")))
          (should (equal (plist-get job :after) "later:key"))
          (should (= asked 1)))
        (should-error (drover-schedule-for-session session "whenever" "x") :type 'user-error)
        (should-error (drover-schedule-for-session session "in 1h" "  ") :type 'user-error)
        (should (length= (drover-schedule--jobs) 3))))))

(ert-deftest drover-schedule-test-fire-event ()
  "An event fired by its name releases every prompt waiting for it, or those of one argument."
  (drover-schedule-test-state
    (drover-schedule-test-replies
      (drover-schedule-define-trigger 'nightly "nightly backup")
      (drover-schedule-add-after-trigger (drover-schedule-test-target) 'nightly "check the backup")
      (drover-schedule-add-after-trigger (drover-schedule-test-target) 'reply "Look" nil "T1")
      (drover-schedule-add-after-trigger (drover-schedule-test-target) 'reply "Look again" nil "T2")
      (should (eq (drover-schedule-trigger-named "nightly") 'nightly))
      (should-not (drover-schedule-trigger-named "weekly"))
      (should (= 1 (drover-schedule-fire-event 'nightly nil "done at 3:00")))
      (should (= 0 (drover-schedule-fire-event 'nightly)))
      (should (= 1 (drover-schedule-fire-event 'reply nil "a reply" "T2")))
      (should (= 2 (drover-schedule-fire-event 'reply nil "replies")))
      (should (equal (plist-get (seq-find (lambda (job) (eq (plist-get job :trigger) 'nightly)) (drover-schedule--jobs))
                                :prompt)
                     "check the backup\n\ndone at 3:00")))))

;;;; Sessions of other hosts

(defmacro drover-schedule-test-there (&rest body)
  "Run BODY with `session', the fixture's session, on the host core.
Core keeps its prompts, its event `core-restart' its own; what is asked
of it goes to `sent', newest first, each (WHEN TEXT ARGUMENT OPTIONS),
and it answers with a prompt it keeps."
  (declare (indent 0) (debug t))
  `(drover-schedule-test-state
     (require 'drover-remote-schedule)
     (let ((session (drover-schedule-test-session :host "core" :title "Far"))
           (sent nil))
       (cl-letf (((symbol-function 'drover-remote-schedule-target)
                  (lambda (session) (list :host "core" :session session :title "Far")))
                 ((symbol-function 'drover-remote-schedule-events)
                  (lambda (host)
                    (should (equal host "core"))
                    (list (list 'core-restart :label "Core restart"))))
                 ((symbol-function 'drover-remote-schedule-now)
                  (lambda (_session when text argument &optional _by options)
                    (push (list when text argument options) sent)
                    (list :host "core" :id "J1" :title "Far" :prompt text :status 'pending
                          :next (+ (float-time) 60)))))
         ,@body))))

(ert-deftest drover-schedule-test-another-host ()
  "A prompt for a session of another host is read as here, that host's events offered, and kept there."
  (drover-schedule-test-there
    (drover-schedule-test-replies
      (drover-schedule-define-trigger 'emacs-restart "Emacs restart")
      (setq threads '("T3"))
      (let ((answers (list "in 2h" "after Core restart" "every weekday 9:00" "on each Slack reply"))
            (offered nil))
        (cl-letf (((symbol-function 'drover-prompt-read-target) (lambda (&rest _) session))
                  ((symbol-function 'completing-read)
                   (lambda (_prompt table &rest _)
                     (setq offered (all-completions "" table))
                     (pop answers)))
                  ((symbol-function 'read-string)
                   (lambda (prompt &rest _) (if (string-search "empty for" prompt) "" "Do it"))))
          (dotimes (_ 4) (drover-schedule-new)))
        ;; Its own events, and this host's taking an argument, read here.
        (should (member "after Core restart" offered))
        (should (member "on each Slack reply" offered))
        (should-not (member "after Emacs restart" offered))
        (pcase-let ((`(,watch ,recurring ,event ,time) sent))
          (should (time-less-p (time-add (current-time) 7000) (car time)))
          (should (equal (cdr time) '("Do it" nil nil)))
          (should (equal event '("after the next Core restart" "Do it" nil nil)))
          (should (equal recurring '("every weekday 9:00" "Do it" nil nil)))
          (should (equal watch '("on each Slack reply" "Automated notice: replies in T3" "T3" nil))))
        ;; Nothing kept nor asked for here.
        (should-not (drover-schedule--jobs))
        (should-not asked)
        ;; The options chosen go with it.
        (drover-schedule-enqueue (list :host "core" :session session :title "Far" :options '(:agent "plan"))
                                 (drover-schedule-when "in 1h") "Plan it")
        (should (equal (nth 3 (car sent)) '(:agent "plan")))))))

(ert-deftest drover-schedule-test-session-input-there ()
  "An OpenCode buffer of another host's session, relayed here, schedules its input there, with that host's events."
  (drover-schedule-test-there
    (drover-schedule-test-opencode "  check there\n"
      (setq-local drover-session-at-point-function (lambda () session))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   (should (member "after Core restart" (all-completions "" table)))
                   "after Core restart")))
        (call-interactively #'drover-schedule-prompt))
      (should (equal (buffer-string) "transcript\n> "))
      (should (equal (car sent) '("after the next Core restart" "check there" nil nil)))
      (should-not (drover-schedule--jobs)))))

(defun drover-schedule-test-goto (id)
  "Move to the row of ID in the list of scheduled prompts."
  (goto-char (point-min))
  (while (and (not (equal (tabulated-list-get-id) id)) (zerop (forward-line 1))))
  (should (equal (tabulated-list-get-id) id)))

(ert-deftest drover-schedule-test-list-of-hosts ()
  "The list shows other hosts' prompts beside this host's, one not connected told; k and r act there."
  (drover-schedule-test-state
    (require 'drover-remote-schedule)
    (let* ((job (drover-schedule-test-job))
           (watch (list :host "core" :id "W1" :title "Far" :prompt "Look" :length 4 :status 'pending
                        :after "Slack reply" :trigger "reply" :argument "thread T1" :value "T1" :each t
                        :fired 2 :stale (- (float-time) 300)))
           (failed (list :host "core" :id "F1" :title "Far" :prompt "Again" :length 9000 :status 'failed
                         :next (+ (float-time) 30) :error "No buffer"))
           (acted nil)
           (questions nil))
      (cl-letf (((symbol-function 'drover-schedule--peer-views) (lambda () (list watch failed)))
                ((symbol-function 'drover-remote-schedule-act)
                 (lambda (view action &optional now) (push (list (plist-get view :id) action now) acted)))
                ((symbol-function 'drover-host-state) (lambda (host) (and host "reconnecting")))
                ((symbol-function 'y-or-n-p) (lambda (question) (push question questions) t))
                ((symbol-function 'pop-to-buffer) #'ignore))
        (unwind-protect
            (progn
              (drover-schedule-list)
              (with-current-buffer drover-schedule--list-buffer
                (should (equal (car (aref tabulated-list-format 0)) "Host"))
                (should (equal (mapcar #'car tabulated-list-entries)
                               (list '("core" . "F1") (plist-get job :id) '("core" . "W1"))))
                (let ((row (cadr (assoc '("core" . "W1") tabulated-list-entries))))
                  (should (string-prefix-p "core 5m" (aref row 0)))
                  (should (equal (get-text-property 0 'help-echo (aref row 0)) "Not connected: reconnecting"))
                  (should (equal (aref row 1) "on each Slack reply: thread T1"))
                  (should (equal (aref row 2) "watching, 2 sent")))
                (should (equal (aref (cadr (assoc (plist-get job :id) tabulated-list-entries)) 2) "pending"))
                (drover-schedule-test-goto '("core" . "W1"))
                (drover-schedule-retry)
                (should (equal questions '("Send a copy now, still waiting for each Slack reply? ")))
                (drover-schedule-cancel)
                (should (equal acted '(("W1" cancel nil) ("W1" retry t))))
                (drover-schedule-test-goto '("core" . "F1"))
                (should (string-match-p "already failed" (cadr (should-error (drover-schedule-cancel)))))
                (drover-schedule-retry)
                (should (equal (car acted) '("F1" retry nil)))
                (should (length= questions 1))
                (drover-schedule-inspect)
                (with-current-buffer "*drover scheduled prompt*"
                  (should (string-match-p "^Host: core$" (buffer-string)))
                  (should (string-match-p "No buffer" (buffer-string)))
                  (should (string-match-p "the first 5 of its 9000 characters" (buffer-string))))
                ;; This host's own, acted on here.
                (drover-schedule-test-goto (plist-get job :id))
                (should-error (drover-schedule-retry) :type 'user-error)
                (drover-schedule-cancel)
                (should (eq (plist-get job :status) 'cancelled))
                (should (length= acted 3))))
          (dolist (name (list drover-schedule--list-buffer "*drover scheduled prompt*"))
            (when (get-buffer name) (kill-buffer name))))))))

(ert-deftest drover-schedule-test-offer-another-host ()
  "A prompt sent to a session of another host offers to wait there, unless its host told it waits already."
  (drover-schedule-test-there
    (drover-schedule-test-replies
      (let ((questions nil) (views nil))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (question) (push question questions) t))
                  ((symbol-function 'drover-schedule--peer-views) (lambda () views)))
          (drover-note-sent-text session "see thread-9" nil)
          (should (equal questions '("Tell Far of each Slack reply: thread T9? ")))
          (should (equal (car sent) '("on each Slack reply" "Automated notice: replies in T9" "T9" nil)))
          (should-not (drover-schedule--jobs))
          (should-not asked)
          ;; Waited for there already, as its host told: not offered.
          (setq views (list (list :host "core" :id "W" :key (drover-session-key session) :status 'pending
                                  :after "Slack reply" :trigger "reply" :value "T8" :each t)))
          (drover-note-sent-text session "see thread-8" nil)
          (should (length= questions 1)))))))

(ert-deftest drover-schedule-test-shared-event ()
  "A shared event is asked for here for other hosts' prompts, told to them once it happens, withdrawn when none waits."
  (drover-schedule-test-state
    (drover-schedule-test-replies
      (setf (alist-get 'reply drover-schedule--triggers)
            (append '(:shared t) (alist-get 'reply drover-schedule--triggers)))
      (drover-schedule-define-trigger 'emacs-restart "Emacs restart")
      (let* ((relayed nil)
             (drover-schedule-relay-functions (list (lambda (&rest arguments) (push arguments relayed)))))
        (drover-schedule-hold-for-peers '((reply . "T1") (reply . "T1") (emacs-restart)))
        (should (equal asked '("T1")))
        (should (= (drover-schedule-waiting-count "reply:T1") 2))
        (should (= (drover-schedule-waiting-count "emacs-restart") 0))
        ;; Told again: nothing asked anew.
        (drover-schedule-hold-for-peers '((reply . "T1")))
        (should (equal asked '("T1")))
        (should (= (drover-schedule-waiting-count "reply:T1") 1))
        (let ((watch (drover-schedule-add-after-trigger (drover-schedule-test-target) 'reply "Look" nil "T1")))
          (should (= 2 (drover-schedule-fire "reply:T1" nil "two replies")))
          (should (equal relayed '((reply "T1" nil "two replies"))))
          ;; Told by another host: released here, told no further.
          (setq relayed nil)
          (should (= 2 (drover-schedule-fire-relayed 'reply nil "more" "T1")))
          (should-not relayed)
          ;; Fired by its name: told once.
          (drover-schedule-fire-event 'reply nil "again")
          (should (equal relayed '((reply nil nil "again"))))
          ;; None waits there any more: withdrawn once none here does either.
          (drover-schedule-hold-for-peers nil)
          (should-not released)
          (drover-schedule-cancel watch)
          (should (equal released '("reply:T1"))))
        ;; An event of this host's own is never told.
        (setq relayed nil)
        (drover-schedule-add-after-trigger (drover-schedule-test-target) 'emacs-restart "Restarted")
        (should (= 1 (drover-schedule-fire "emacs-restart")))
        (should-not relayed)))))

(provide 'drover-schedule-test)
;;; drover-schedule-test.el ends here
