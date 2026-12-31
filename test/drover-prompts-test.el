;;; drover-prompts-test.el --- Tests of the prompts the user sent  -*- lexical-binding: t; -*-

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

;; The prompts of a period read from OpenCode's database, Claude Code's
;; transcripts and Codex's rollouts in throwaway homes: those of the
;; user alone, within the period, bounded, each once; what travels to
;; a peer and what is taken from one.

;;; Code:

(require 'drover-test-helpers)
(require 'drover-transcript-fixtures)
(require 'drover-prompts)

(defvar drover-schedule--queue)

(defconst drover-prompts-test--base 1790000000.0
  "The start of the period of the tests.")

(defmacro drover-prompts-test-with (&rest body)
  "Run BODY over fresh homes, every engine read, nothing left out."
  (declare (indent 0) (debug t))
  `(drover-test-with-homes
    (drover-test-with-backend nil
                              (let ((drover-prompts-engines '(opencode claude-code codex))
                                    (drover-prompts-ignore-regexps nil)
                                    (drover-prompts-ignore-directories nil)
                                    (drover-prompts-text-limit 4000)
                                    (drover-prompts-limit 5000))
                                ,@body))))

(defun drover-prompts-test-collect (&optional since until)
  "Return what `drover-prompts-collect' reads from SINCE to UNTIL, once read.
SINCE and UNTIL default to the period of the tests, a day from its base."
  (let ((result nil))
    (drover-prompts-collect (or since drover-prompts-test--base) (or until (+ drover-prompts-test--base 86400))
                            (lambda (value) (setq result value)))
    (with-timeout (10 (error "The prompts were not read in time"))
      (while (not result)
        (accept-process-output nil 0.01)))
    result))

(defun drover-prompts-test-texts (result)
  "Return the texts of the prompts RESULT tells, oldest first."
  (mapcar (lambda (prompt) (plist-get prompt :text)) (plist-get result :prompts)))

;;;; OpenCode

(defun drover-prompts-test-oc-db ()
  "Make OpenCode's database, with the tables and columns the prompts read; return it."
  (make-directory (file-name-directory drover-opencode-database) t)
  (let ((db (sqlite-open drover-opencode-database)))
    (sqlite-execute db "CREATE TABLE session_v2 (id text PRIMARY KEY, project_id text, parent_id text, directory text, title text, time_created integer, time_updated integer)")
    (sqlite-execute db "CREATE TABLE session_message (id text PRIMARY KEY, session_id text NOT NULL, type text NOT NULL, seq integer, time_created integer NOT NULL, time_updated integer, data text NOT NULL)")
    (sqlite-execute db "CREATE INDEX session_message_time_created_idx ON session_message (time_created)")
    db))

(defun drover-prompts-test-oc-session (db id parent directory title)
  "Add the OpenCode session ID of PARENT to DB, in DIRECTORY, titled TITLE."
  (sqlite-execute db "INSERT INTO session_v2 VALUES (?, 'prj', ?, ?, ?, 0, 0)" (list id parent directory title)))

(defun drover-prompts-test-oc-message (db id session type time text)
  "Add the message ID of SESSION to DB, of TYPE, at TIME, saying TEXT."
  (sqlite-execute db "INSERT INTO session_message VALUES (?, ?, ?, 0, ?, ?, ?)"
                  (list id session type (round (* 1000 time)) (round (* 1000 time))
                        (json-serialize `((time . ((created . ,(round (* 1000 time))))) (text . ,text))))))

(ert-deftest drover-prompts-test-opencode ()
  "The user's prompts of the period, of sessions at the top of their trees, oldest first."
  (skip-unless (and (fboundp 'sqlite-available-p) (sqlite-available-p)))
  (drover-prompts-test-with
    (let ((db (drover-prompts-test-oc-db))
          (base drover-prompts-test--base)
          (work (expand-file-name "work/" home)))
      (unwind-protect
          (progn
            (drover-prompts-test-oc-session db "ses_a" nil work "Fix the login")
            (drover-prompts-test-oc-session db "ses_sub" "ses_a" work "A subagent")
            (drover-prompts-test-oc-message db "msg_1" "ses_a" "user" (- base 10) "Before the period")
            (drover-prompts-test-oc-message db "msg_2" "ses_a" "user" (+ base 20) "  Second prompt  ")
            (drover-prompts-test-oc-message db "msg_3" "ses_a" "user" (+ base 10) "First prompt")
            (drover-prompts-test-oc-message db "msg_4" "ses_a" "assistant" (+ base 11) "A reply")
            (drover-prompts-test-oc-message db "msg_5" "ses_a" "synthetic" (+ base 12) "<system-reminder>")
            (drover-prompts-test-oc-message db "msg_6" "ses_sub" "user" (+ base 13) "The subagent's task")
            (drover-prompts-test-oc-message db "msg_7" "ses_a" "user" (+ base 90000) "After the period"))
        (sqlite-close db))
      (let* ((result (drover-prompts-test-collect))
             (first (car (plist-get result :prompts))))
        (should (equal (drover-prompts-test-texts result) '("First prompt" "Second prompt")))
        (should (equal (plist-get first :engine) 'opencode))
        (should (equal (plist-get first :id) "ses_a"))
        (should (equal (plist-get first :title) "Fix the login"))
        (should (equal (plist-get first :directory) work))
        (should (= (plist-get first :time) (+ base 10)))
        (should (= (plist-get result :cut) 0))
        (should-not (plist-get result :failures))))))

(ert-deftest drover-prompts-test-opencode-pages-and-bounds ()
  "Pages of the database follow one another; a long prompt is cut, its length told."
  (skip-unless (and (fboundp 'sqlite-available-p) (sqlite-available-p)))
  (drover-prompts-test-with
    (let ((db (drover-prompts-test-oc-db))
          (base drover-prompts-test--base)
          (drover-prompts-text-limit 50))
      (unwind-protect
          (progn
            (drover-prompts-test-oc-session db "ses_a" nil home "Pages")
            (dotimes (index (+ drover-prompts-opencode-page 5))
              ;; Two at each time: the page's end falls between them.
              (drover-prompts-test-oc-message db (format "msg_%04d" index) "ses_a" "user"
                                              (+ base 1 (/ index 2)) (format "Prompt %d" index)))
            (drover-prompts-test-oc-message db "msg_long" "ses_a" "user" (+ base 5000) (make-string 200 ?x)))
        (sqlite-close db))
      (let* ((result (drover-prompts-test-collect))
             (prompts (plist-get result :prompts))
             (long (car (last prompts))))
        (should (length= prompts (+ drover-prompts-opencode-page 6)))
        (should (equal (delete-dups (mapcar (lambda (prompt) (plist-get prompt :text)) prompts))
                       (mapcar (lambda (prompt) (plist-get prompt :text)) prompts)))
        (should (length= (plist-get long :text) 51))
        (should (= (plist-get long :cut) 200))))))

(ert-deftest drover-prompts-test-ignored ()
  "The configuration leaves out prompts by their text and by their session's directory."
  (skip-unless (and (fboundp 'sqlite-available-p) (sqlite-available-p)))
  (drover-prompts-test-with
    (let* ((db (drover-prompts-test-oc-db))
           (base drover-prompts-test--base)
           (automation (expand-file-name "automation/" home))
           (drover-prompts-ignore-regexps '("\\`Automated notice: "))
           (drover-prompts-ignore-directories (list automation)))
      (unwind-protect
          (progn
            (drover-prompts-test-oc-session db "ses_a" nil home "Mine")
            (drover-prompts-test-oc-session db "ses_b" nil (expand-file-name "below/" automation) "Its")
            (drover-prompts-test-oc-message db "msg_1" "ses_a" "user" (+ base 1) "Automated notice: a request")
            (drover-prompts-test-oc-message db "msg_2" "ses_a" "user" (+ base 2) "Mine to keep")
            (drover-prompts-test-oc-message db "msg_3" "ses_b" "user" (+ base 3) "In the automation's directory"))
        (sqlite-close db))
      (let ((result (drover-prompts-test-collect)))
        (should (equal (drover-prompts-test-texts result) '("Mine to keep")))
        (should (equal (plist-get result :left) '((configured . 2))))))))

(ert-deftest drover-prompts-test-agents-left-out ()
  "Prompts other agents or drover itself sent are left out; the user's quote of a session is kept.
Another agent's names its sender first."
  (skip-unless (and (fboundp 'sqlite-available-p) (sqlite-available-p)))
  (drover-prompts-test-with
    (let* ((db (drover-prompts-test-oc-db))
           (base drover-prompts-test--base))
      (unwind-protect
          (progn
            (drover-prompts-test-oc-session db "ses_a" nil home "Mine")
            (drover-prompts-test-oc-message
             db "msg_1" "ses_a" "user" (+ base 1)
             "From agent session [[agent-session:opencode/ses_b][Other]], not the user:\n\nRebase on main")
            (drover-prompts-test-oc-message
             db "msg_2" "ses_a" "user" (+ base 2) "From agent session \"Other\", not the user:\n\nAgain")
            (drover-prompts-test-oc-message
             db "msg_3" "ses_a" "user" (+ base 3)
             "From agent session [[agent-session:opencode/ses_a][Mine]]:\n```markdown\nA line\n```\n\nwhy?")
            (require 'drover-stall)
            (drover-prompts-test-oc-message db "msg_4" "ses_a" "user" (+ base 4)
                                            (drover-stall-prompt "the Drone build")))
        (sqlite-close db))
      (let ((result (drover-prompts-test-collect)))
        (should (equal (drover-prompts-test-texts result)
                       '("From agent session [[agent-session:opencode/ses_a][Mine]]:\n```markdown\nA line\n```\n\nwhy?")))
        (should (equal (plist-get result :left) '((agent . 2) (drover . 1))))))))

;;;; Prompts no one typed

(defun drover-prompts-test-oc-automation (db id session time text automation)
  "Add the message ID of SESSION to DB at TIME, saying TEXT, as AUTOMATION sends it."
  (sqlite-execute db "INSERT INTO session_message VALUES (?, ?, 'user', 0, ?, ?, ?)"
                  (list id session (round (* 1000 time)) (round (* 1000 time))
                        (json-serialize `((time . ((created . ,(round (* 1000 time))))) (text . ,text)
                                          (metadata . ((automation . ((id . ,automation) (name . "watch")
                                                                      (run . 1) (late . :false))))))))))

(defun drover-prompts-test-delivered (time link text &rest more)
  "Append to the ledger that drover's queue sent TEXT to LINK at TIME.
MORE are members of the entry, such as :kind, \"copy\" by default, :by
and :origin."
  (require 'drover-schedule)
  (let ((entry (append (list :t time :id (format "job-%s" time) :series (format "job-%s" time)
                             :kind (or (plist-get more :kind) "copy") :status "sent" :link link
                             :title "A session" :when "every 8 hours" :prompt text :sent time)
                       (cl-loop for (key value) on more by #'cddr
                                unless (eq key :kind) append (list key value)))))
    (drover-fixture-write (drover-schedule-ledger-file)
                          (list (concat (json-serialize entry) "\n"))
                          t)))

(ert-deftest drover-prompts-test-automations-and-queue-left-out ()
  "Prompts an automation or drover's queue sent are left out and counted; the user's own of the same text stay."
  (skip-unless (and (fboundp 'sqlite-available-p) (sqlite-available-p)))
  (require 'drover-schedule)
  (drover-prompts-test-with
    (let* ((db (drover-prompts-test-oc-db))
           (base drover-prompts-test--base)
           (id "dddddddd-0000-4000-8000-00000000000d")
           (directory (expand-file-name "work/" home))
           (link (concat "agent-session:claude-code/" id))
           (watch "Package watch (every 8 h). Run mu find and read any new delivery emails.")
           (drover-schedule--queue nil))
      (unwind-protect
          (progn
            (drover-prompts-test-oc-session db "ses_a" nil home "Mine")
            (drover-prompts-test-oc-message db "msg_1" "ses_a" "user" (+ base 10) "Fix the login")
            (drover-prompts-test-oc-automation db "msg_aut_w_1" "ses_a" (+ base 20) "Watchdog: check the build"
                                               "aut_w"))
        (sqlite-close db))
      (drover-fixture-write
       (drover-fixture-claude-file id directory)
       (list (drover-fixture-claude-user id directory (+ base 100) watch)
             (drover-fixture-claude-user id directory (+ base 300) "Remind me to call the bank")
             (drover-fixture-claude-user id directory (+ base 400) "Check the deploy, as you planned")
             (drover-fixture-claude-user id directory (+ base 500) "Keep going toward the goal")
             ;; Typed by the user, the same text, hours later.
             (drover-fixture-claude-user id directory (+ base 5000) watch)))
      ;; A run of a recurring prompt; one the user scheduled; one an agent did; a goal's.
      (drover-prompts-test-delivered (+ base 99) link watch)
      (drover-prompts-test-delivered (+ base 299) link "Remind me to call the bank" :kind "once")
      (drover-prompts-test-delivered (+ base 399) link "Check the deploy, as you planned" :kind "once"
                                     :by "agent opencode/ses_a")
      (drover-prompts-test-delivered (+ base 499) link "Keep going toward the goal" :kind "once"
                                     :origin "goal g1")
      (let ((result (drover-prompts-test-collect)))
        (should (equal (drover-prompts-test-texts result)
                       (list "Fix the login" "Remind me to call the bank" watch)))
        (should (= (plist-get (car (last (plist-get result :prompts))) :time) (+ base 5000)))
        (should (equal (plist-get result :left) '((automation . 1) (queue . 3))))
        (should-not (plist-get (car (plist-get result :prompts)) :left))))))

(ert-deftest drover-prompts-test-queue-before-the-ledger ()
  "A prompt the queue still holds as sent, which the ledger does not tell, is left out too."
  (require 'drover-schedule)
  (drover-prompts-test-with
    (let* ((base drover-prompts-test--base)
           (id "eeeeeeee-0000-4000-8000-00000000000e")
           (directory (expand-file-name "work/" home))
           (link (concat "agent-session:claude-code/" id))
           (copy (list :id "copy-1" :link link :backend 'fake :directory directory :title "A session"
                       :prompt "Brief me on the day" :status 'sent :due (+ base 59) :sent-at (+ base 60)
                       :origin "recurring" :recurrence "recurring-1" :created (+ base 59) :error nil))
           (drover-schedule--queue (drover-schedule--queue-make :loaded t :jobs (list copy))))
      (drover-fixture-write
       (drover-fixture-claude-file id directory)
       (list (drover-fixture-claude-user id directory (+ base 62) "Brief me on the day")
             (drover-fixture-claude-user id directory (+ base 70) "Thanks, now the week")))
      (let ((result (drover-prompts-test-collect)))
        (should (equal (drover-prompts-test-texts result) '("Thanks, now the week")))
        (should (equal (plist-get result :left) '((queue . 1))))))))

(ert-deftest drover-prompts-test-ignored-through-a-link ()
  "A directory left out through a symbolic link leaves out the sessions its true name records."
  (skip-unless (and (fboundp 'sqlite-available-p) (sqlite-available-p)))
  (drover-prompts-test-with
    (let* ((db (drover-prompts-test-oc-db))
           (base drover-prompts-test--base)
           (true (expand-file-name "documents/automation/" home))
           (link (expand-file-name "local" home))
           (drover-prompts-ignore-directories (list (expand-file-name "local/automation/" home))))
      (make-directory true t)
      (make-symbolic-link (expand-file-name "documents" home) link)
      (unwind-protect
          (progn
            (drover-prompts-test-oc-session db "ses_a" nil home "Mine")
            (drover-prompts-test-oc-session db "ses_b" nil (file-truename true) "Its")
            (drover-prompts-test-oc-message db "msg_1" "ses_a" "user" (+ base 1) "Mine to keep")
            (drover-prompts-test-oc-message db "msg_2" "ses_b" "user" (+ base 2) "Recorded by its true name"))
        (sqlite-close db))
      (should (equal (drover-prompts-test-texts (drover-prompts-test-collect)) '("Mine to keep"))))))

;;;; Claude Code and Codex

(defconst drover-prompts-test--claude "5a1e2b3c-4d5e-4f60-8a7b-9c0d1e2f3a4b"
  "A Claude Code conversation of the tests.")

(ert-deftest drover-prompts-test-claude-code ()
  "Claude Code's prompts of the period: the user's alone, read from the end back to the period's start."
  (drover-prompts-test-with
    (let* ((base drover-prompts-test--base)
           (id drover-prompts-test--claude)
           (directory (expand-file-name "repo/" home))
           ;; Begun before the period, its first prompt is left out.
           (file (drover-fixture-claude id directory :start (- base 100) :prompt "Before the period")))
      (drover-fixture-claude-append
       file
       (drover-fixture-claude-user id directory (+ base 1) "<command-name>/model</command-name>")
       (drover-fixture-claude-user id directory (+ base 2) "Fix the redirect")
       (drover-fixture-claude-assistant id directory (+ base 3) "Fixed.")
       (drover-fixture-claude-user id directory (+ base 4) "A note of the CLI" :meta t)
       (drover-fixture-claude-user id directory (+ base 5) "A subagent's task" :sidechain t)
       (drover-fixture-claude-user id directory (+ base 6) "<system-reminder>Context</system-reminder>")
       (drover-fixture-claude-user id directory (+ base 7) "Base directory for this skill: /x")
       (drover-fixture-claude-user id directory (+ base 8) "Now add a test")
       (drover-fixture-claude-user id directory (+ base 90000) "After the period"))
      (let* ((result (drover-prompts-test-collect))
             (first (car (plist-get result :prompts))))
        (should (equal (drover-prompts-test-texts result) '("Fix the redirect" "Now add a test")))
        (should (eq (plist-get first :engine) 'claude-code))
        (should (equal (plist-get first :id) id))
        (should (equal (plist-get first :directory) directory))
        (should (= (plist-get first :time) (+ base 2)))))))

(ert-deftest drover-prompts-test-claude-code-programs-and-copies ()
  "A program's conversation tells no prompt; a forked copy of a prompt counts once; old files are not read."
  (drover-prompts-test-with
    (let* ((base drover-prompts-test--base)
           (directory (expand-file-name "repo/" home))
           (program "6b2f3c4d-5e6f-4a70-9b8c-0d1e2f3a4b5c")
           (fork "7c3a4d5e-6f7a-4b80-8c9d-1e2f3a4b5c6d")
           (old "8d4b5e6f-7a8b-4c90-9d0e-2f3a4b5c6d7e"))
      (drover-fixture-claude program directory :start (+ base 1) :prompt "Summarize this diff"
                             :entrypoint "sdk-cli")
      (drover-fixture-claude drover-prompts-test--claude directory :start (+ base 10) :prompt "Shared prompt")
      ;; The fork's copy of the history, then a prompt of its own.
      (let ((file (drover-fixture-claude fork directory :start (+ base 10) :prompt "Shared prompt")))
        (drover-fixture-claude-append file (drover-fixture-claude-user fork directory (+ base 20) "Only in the fork"))
        (set-file-times file (seconds-to-time (+ base 21))))
      (let ((file (drover-fixture-claude old directory :start (+ base 30) :prompt "Unchanged since")))
        ;; Changed last before the period: not read, whatever it holds.
        (set-file-times file (seconds-to-time (- base 1))))
      (should (equal (drover-prompts-test-texts (drover-prompts-test-collect))
                     '("Shared prompt" "Only in the fork"))))))

(defconst drover-prompts-test--teammate
  (concat "Another Claude session sent a message:\n"
          "<teammate-message teammate_id=\"dns-postmortems\" color=\"blue\">\n"
          "Done: the postmortems are written.\n</teammate-message>\n\n"
          "This came from another Claude session — not typed by your user, but very likely working on their behalf.")
  "A teammate's message, as Claude Code 2.1 records it for the session of its team's lead.")

(defun drover-prompts-test--claude-record (id directory time content &rest fields)
  "Return a record of the user of conversation ID in DIRECTORY at TIME saying CONTENT.
FIELDS, a plist, are the members Claude Code 2.1.330 adds after its
time, such as :origin and :promptSource."
  (apply #'drover-fixture-line
         :parentUuid :null :isSidechain :false :promptId (concat "prompt-" id)
         :type "user" :message (list :role "user" :content content)
         :uuid (format "%s-x%d" id (truncate time)) :timestamp (drover-fixture-time time)
         (append fields
                 (list :userType "external" :entrypoint "cli" :cwd directory :sessionId id
                       :version "2.1.330" :gitBranch "main"))))

(ert-deftest drover-prompts-test-claude-code-added ()
  "What Claude Code adds as the user is left out; what the user typed stays, whatever it quotes.
By the fields of a record when it has them, else by its opening: a
teammate's message has none.  The line check parses every one of them."
  (drover-prompts-test-with
    (let* ((base drover-prompts-test--base)
           (id drover-prompts-test--claude)
           (directory (expand-file-name "repo/" home))
           (typed (list :origin (list :kind "human") :promptSource "typed" :turnOrigin "human"))
           (lines (list
                   ;; Added: a teammate's message, a task's notification, a peer's, a turn the host made up.
                   (drover-fixture-claude-user id directory (+ base 1) drover-prompts-test--teammate)
                   (drover-prompts-test--claude-record
                    id directory (+ base 2) "<task-notification>\n<task-id>b1</task-id>\n<status>completed</status>\n</task-notification>"
                    :origin (list :kind "task-notification") :promptSource "system" :turnOrigin "task_notification")
                   (drover-prompts-test--claude-record
                    id directory (+ base 3) "A peer's report, told without a tag"
                    :origin (list :kind "peer") :promptSource "system" :turnOrigin "peer")
                   (drover-prompts-test--claude-record
                    id directory (+ base 4) "Background (from the session that started this one):\nThe service spins."
                    :promptSource "sdk" :turnOrigin "host_synthetic")
                   ;; Typed: mentioning a teammate's message, quoting one, pasting text.
                   (drover-fixture-claude-user id directory (+ base 5)
                                               "Why do lines saying \"Another Claude session sent a message:\" count as mine?")
                   (apply #'drover-prompts-test--claude-record id directory (+ base 6)
                          (concat drover-prompts-test--teammate "\n\nWhat did it mean?") typed)
                   (apply #'drover-prompts-test--claude-record id directory (+ base 7)
                          "<pasted_content id=\"16e6\">\nFrom buffer *notes* line 3:\n```\nq\n```\n\nyes\n</pasted_content id=\"16e6\">"
                          typed)
                   ;; Pasted, as Claude Code recorded it before it told its origin.
                   (drover-fixture-claude-user id directory (+ base 8)
                                               "<pasted_content id=\"7b51\">\nFrom agent session A:\nDone.\n</pasted_content id=\"7b51\">")
                   ;; A tag the user typed, its origin told.
                   (apply #'drover-prompts-test--claude-record id directory (+ base 9) "<b>Bold</b> is what I meant" typed))))
      (dolist (line lines)
        (should (drover-prompts--claude-candidate-p (encode-coding-string (string-trim-right line) 'utf-8))))
      (drover-fixture-claude id directory :start (- base 100) :prompt "Before the period")
      (apply #'drover-fixture-claude-append (drover-fixture-claude-file id directory) lines)
      (should (equal (drover-prompts-test-texts (drover-prompts-test-collect))
                     (list "Why do lines saying \"Another Claude session sent a message:\" count as mine?"
                           (concat drover-prompts-test--teammate "\n\nWhat did it mean?")
                           "From buffer *notes* line 3:\n```\nq\n```\n\nyes"
                           "From agent session A:\nDone."
                           "<b>Bold</b> is what I meant"))))))

(ert-deftest drover-prompts-test-codex ()
  "Codex's prompts of the period, those of the user's conversations alone."
  (drover-prompts-test-with
    (let ((base drover-prompts-test--base)
          (directory (expand-file-name "repo/" home))
          (id "0a1b2c3d-4e5f-4a6b-8c7d-9e0f1a2b3c4d"))
      (let ((file (drover-fixture-codex id directory :start (+ base 10) :prompt "Add the export command")))
        (drover-fixture-write file (list (drover-fixture-codex-event (+ base 30) "user_message" :message "Now CSV"))
                              t)
        (set-file-times file (seconds-to-time (+ base 31))))
      (drover-fixture-codex "1b2c3d4e-5f6a-4b7c-9d8e-0f1a2b3c4d5e" directory :start (+ base 11)
                            :prompt "Run by codex exec" :source "exec")
      (drover-fixture-codex "2c3d4e5f-6a7b-4c8d-8e9f-1a2b3c4d5e6f" directory :start (+ base 12)
                            :prompt "A subagent's task" :parent id)
      (let* ((result (drover-prompts-test-collect))
             (first (car (plist-get result :prompts))))
        (should (equal (drover-prompts-test-texts result) '("Add the export command" "Now CSV")))
        (should (eq (plist-get first :engine) 'codex))
        (should (equal (plist-get first :id) id))
        (should (equal (plist-get first :directory) directory))))))

(defun drover-prompts-test-received (engine id text &optional since)
  "Return what `drover-prompts-received' answers of TEXT in conversation ID of ENGINE.
SINCE defaults to the start of the period of the tests."
  (let ((answer nil))
    (drover-prompts-received engine (list :id id :text text :since (or since drover-prompts-test--base))
                             (lambda (&rest found) (should-not answer) (setq answer found)))
    (with-timeout (10 (error "The conversation was not read in time"))
      (while (not answer)
        (accept-process-output nil 0.01)))
    answer))

(ert-deftest drover-prompts-test-match ()
  "A prompt recorded is another's own only when all of it is; one with the same opening may be another."
  (let ((opening "A reply came in the thread you watch, which you should read before anything else: "))
    (pcase-dolist (`(,wanted ,text ,match)
                   `(("Check  the\nbuild " "Check the build" same)
                     ("Check" "<pasted_content id=\"1\">\nCheck\n</pasted_content>" same)
                     ;; The notices that rode with it.
                     ("Check" "Check\n\nThe ticket changed." same)
                     ("Check" "Check the build" nil)
                     ("Check\n\nthe build" "Check" nil)
                     (,(concat opening "one") ,(concat opening "one") same)
                     (,(concat opening "one") ,(concat opening "two") alike)
                     ("Check" "Deploy" nil)))
      (should (eq (drover-prompts-match wanted text) match)))))

(ert-deftest drover-prompts-test-received-claude-code ()
  "A prompt is found in Claude Code's transcript from the time it began to go, whoever sent it."
  (drover-prompts-test-with
    (let* ((base drover-prompts-test--base)
           (id drover-prompts-test--claude)
           (directory (expand-file-name "repo/" home))
           (long (make-string 6000 ?x))
           (file (drover-fixture-claude id directory :start (- base 7200) :prompt "Check the build")))
      ;; The run of the day before is not this one.
      (should (equal (drover-prompts-test-received 'claude-code id "Check the build") '(absent)))
      (should (equal (drover-prompts-test-received 'claude-code id "Check the build" (- base 7300))
                     (list 'received (- base 7199.0))))
      (drover-fixture-claude-append
       file
       (drover-fixture-claude-user id directory (+ base 2) "Automated notice: a build failed")
       (drover-fixture-claude-user id directory (+ base 3) long)
       (drover-fixture-claude-user id directory (+ base 4) "A subagent's task" :sidechain t)
       (drover-fixture-claude-user
        id directory (+ base 5)
        "<command-name>/review</command-name>\n<command-message>review</command-message>\n<command-args>a <b> c</command-args>")
       ;; Queued behind the running turn, then read by it.
       (drover-fixture-line :type "queue-operation" :operation "enqueue" :content "Then deploy"
                            :timestamp (drover-fixture-time (+ base 6)) :sessionId id)
       (drover-fixture-line :type "queue-operation" :operation "remove" :content "Not sent"
                            :timestamp (drover-fixture-time (+ base 7)) :sessionId id)
       ;; An attachment keeps the time it was queued at, older than the lines before it.
       (drover-fixture-line :type "attachment" :timestamp (drover-fixture-time (- base 500)) :sessionId id
                            :attachment (list :type "queued_command" :prompt "Queued before"))
       (drover-fixture-line :type "attachment" :timestamp (drover-fixture-time (+ base 8)) :sessionId id
                            :attachment (list :type "queued_command" :prompt "Read in the turn"))
       (drover-fixture-claude-user id directory (+ base 9) "Automated notice: a build failed"))
      (pcase-dolist (`(,text . ,answer)
                     `(("Automated notice: a build failed" received ,(+ base 2.0))
                       (,long received ,(+ base 3.0))
                       (,(concat long "y") untold "its conversation got a prompt that begins as it does, but differs")
                       ("A subagent's task" absent)
                       ("/review a <b> c" received ,(+ base 5.0))
                       ("/review a" absent)
                       ("Then deploy" received ,(+ base 6.0))
                       ("Not sent" absent)
                       ("Queued before" absent)
                       ("Read in the turn" received ,(+ base 8.0))
                       ("Check the build" absent)
                       ("/clear" untold "its conversation may not record such a command")
                       ("!make" untold "its conversation may not record such a command")))
        (should (equal (drover-prompts-test-received 'claude-code id text) answer)))
      ;; Read a page at a time, the attachment older than the period does not end the reading.
      (let ((drover-prompts-file-page 1))
        (should (equal (drover-prompts-test-received 'claude-code id "Then deploy") (list 'received (+ base 6.0))))
        (should (equal (drover-prompts-test-received 'claude-code id "Check the build") '(absent))))
      ;; The same line a program sent, as `claude -p' records one, counts too.
      (drover-fixture-claude-append
       file (drover-fixture-claude-user id directory (+ base 20) "By a program" :entrypoint "sdk-cli"))
      (should (equal (drover-prompts-test-received 'claude-code id "By a program") (list 'received (+ base 20.0))))
      (should (equal (drover-prompts-test-received 'claude-code id " \n") '(untold "the prompt has no text to look for")))
      (should (eq 'untold (car (drover-prompts-test-received 'claude-code id (make-string 200000 ?x)))))
      ;; No transcript, or no identifier of one.
      (should (equal (drover-prompts-test-received 'claude-code "00000000-0000-4000-8000-000000000000" "Check") '(gone)))
      (should (equal (drover-prompts-test-received 'claude-code "../secret" "Check") '(gone)))
      ;; A failure to read is neither.
      (cl-letf (((symbol-function 'drover-conversation-page-file)
                 (lambda (_file _function _directory _before _count callback &optional _keep)
                   (funcall callback (list :failure "Permission denied")) #'ignore)))
        (should (equal (drover-prompts-test-received 'claude-code id "Check") '(nil "Permission denied")))))))

(ert-deftest drover-prompts-test-received-slices ()
  "A conversation is read for a prompt in slices, the caller held for one at most."
  (drover-prompts-test-with
    (let* ((base drover-prompts-test--base)
           (id drover-prompts-test--claude)
           (directory (expand-file-name "repo/" home))
           (file (drover-fixture-claude id directory :start (+ base 1) :prompt "The first"))
           (drover-conversation-slice 0.0005)
           (drover-slice-delay 0)
           (answer nil))
      (apply #'drover-fixture-claude-append file
             (mapcar (lambda (n) (drover-fixture-claude-user id directory (+ base 2 n) (format "Prompt %d" n)))
                     (number-sequence 1 (* 2 drover-prompts-file-page))))
      (drover-prompts-received 'claude-code (list :id id :text "The first" :since base)
                               (lambda (&rest found) (setq answer found)))
      (should-not answer)
      (should (equal (drover-prompts-test-received 'claude-code id "The first") (list 'received (+ base 2.0)))))))

(ert-deftest drover-prompts-test-received-codex ()
  "A prompt is found in Codex's rollout, from the time it began to go; a command may leave no trace."
  (drover-prompts-test-with
    (let* ((base drover-prompts-test--base)
           (directory (expand-file-name "repo/" home))
           (id "0a1b2c3d-4e5f-4a6b-8c7d-9e0f1a2b3c4d")
           (file (drover-fixture-codex id directory :start (- base 600) :prompt "Check the build")))
      (drover-fixture-write file (list (drover-fixture-codex-event (+ base 30) "user_message" :message "Now CSV")) t)
      (should (equal (drover-prompts-test-received 'codex id "Now CSV") (list 'received (+ base 30.0))))
      (should (equal (drover-prompts-test-received 'codex id "Check the build") '(absent)))
      (should (eq 'untold (car (drover-prompts-test-received 'codex id "/compact"))))
      (should (equal (drover-prompts-test-received 'codex "1b2c3d4e-5f6a-4b7c-9d8e-0f1a2b3c4d5e" "Now CSV") '(gone)))
      ;; Each engine answers through its registration.
      (dolist (engine '(claude-code codex))
        (should (functionp (drover-engine-property engine :received)))))))

(ert-deftest drover-prompts-test-limit-and-period ()
  "Past the limit the oldest prompts are left out, counted; a period is checked."
  (drover-prompts-test-with
    (let ((base drover-prompts-test--base)
          (directory (expand-file-name "repo/" home))
          (id drover-prompts-test--claude)
          (drover-prompts-limit 2))
      (let ((file (drover-fixture-claude id directory :start (+ base 1) :prompt "One")))
        (drover-fixture-claude-append file
                                      (drover-fixture-claude-user id directory (+ base 5) "Two")
                                      (drover-fixture-claude-user id directory (+ base 6) "Three"))
        (set-file-times file (seconds-to-time (+ base 7))))
      (let ((result (drover-prompts-test-collect)))
        (should (equal (drover-prompts-test-texts result) '("Two" "Three")))
        (should (= (plist-get result :cut) 1)))
      (should-error (drover-prompts-collect (+ base 10) base #'ignore))
      (should-error (drover-prompts-collect base (+ base (* 86400 (1+ drover-prompts-days-limit))) #'ignore)))))

(ert-deftest drover-prompts-test-lines-skipped ()
  "Only the lines that may hold a prompt are parsed; no prompt is ever left out so.
Every kind of record the fixtures write is looked at: a line that tells
a prompt is a candidate, and the tools' results, the replies, the
notes and subagents' records are not."
  (drover-prompts-test-with
    (let* ((base drover-prompts-test--base)
           (id drover-prompts-test--claude)
           (directory (expand-file-name "repo/" home))
           (tricky (concat "Why does \"message\":{\"role\":\"user\",\"content\":[{\"tool_use_id\":\"x\","
                           "\"type\":\"tool_result\"} and \"isMeta\":true show?"))
           (lines (append
                   (list (drover-fixture-claude-user id directory (+ base 1) "A prompt")
                         (drover-fixture-claude-user id directory (+ base 2) tricky)
                         (drover-fixture-line :parentUuid :null :isSidechain :false :type "user"
                                              :message (list :role "user"
                                                             :content (vector (list :type "text" :text "In blocks")
                                                                              (list :type "image" :source
                                                                                    (list :type "base64" :data "AAAA"))))
                                              :uuid "u-blocks" :timestamp (drover-fixture-time (+ base 3))
                                              :cwd directory :sessionId id)
                         (drover-fixture-line :type "user" :message (list :role "user" :content "No order kept")
                                              :timestamp (drover-fixture-time (+ base 4)) :isSidechain :false)
                         (drover-fixture-claude-user id directory (+ base 5) "A note" :meta t)
                         (drover-fixture-claude-user id directory (+ base 6) "A subagent's task" :sidechain t)
                         (drover-fixture-claude-assistant id directory (+ base 7) "A reply")
                         (drover-fixture-claude-tool-result id directory (+ base 8))
                         (drover-fixture-claude-summary id directory (+ base 9))
                         (drover-fixture-claude-api-error id directory (+ base 10) "Overloaded")
                         (drover-fixture-claude-request id "user" "Instructions")
                         (drover-fixture-claude-meta id "last-prompt" :lastPrompt "A prompt"))
                   (drover-fixture-claude-launch id directory (+ base 11) "toolu_9" :backgroundTaskId "b1")
                   (drover-fixture-claude-reopened id directory (+ base 12))
                   (drover-fixture-claude-compaction id directory (+ base 13) :trigger "manual" :idle t)
                   (drover-fixture-claude-exit id directory (+ base 14))
                   (drover-fixture-claude-blob id 1000)))
           (prompts 0)
           (skipped nil))
      (dolist (line lines)
        (let* ((bytes (encode-coding-string (string-trim-right line) 'utf-8))
               (record (json-parse-string line :object-type 'alist :array-type 'list
                                          :null-object nil :false-object nil))
               (told (seq-some (lambda (entry) (equal (plist-get entry :y) "user"))
                               (drover-prompts--claude-prompt record base (+ base 86400)))))
          (if (drover-prompts--claude-candidate-p bytes)
              (when told (cl-incf prompts))
            (should-not told)
            (push (alist-get 'type record) skipped))))
      (should (= prompts 4))
      ;; The replies, the tools' results and the subagents' prompts; a
      ;; note, its isMeta past its message, is parsed.
      (should (equal (seq-count (lambda (type) (equal type "assistant")) skipped) 4))
      (should (equal (seq-count (lambda (type) (equal type "user")) skipped) 3)))))

(ert-deftest drover-prompts-test-lines-skipped-same-prompts ()
  "The prompts read are the same whether the lines are looked at first or all parsed."
  (drover-prompts-test-with
    (let* ((base drover-prompts-test--base)
           (directory (expand-file-name "repo/" home))
           (id drover-prompts-test--claude)
           (file (drover-fixture-claude id directory :start (- base 100) :prompt "Before the period")))
      (dotimes (index 40)
        (let ((time (+ base 10 (* 10 index))))
          (apply #'drover-fixture-claude-append file
                 (drover-fixture-claude-user id directory time (format "Prompt %d" index))
                 (drover-fixture-claude-assistant id directory (+ time 1) (make-string 3000 ?r))
                 (drover-fixture-claude-tool-result id directory (+ time 2))
                 (drover-fixture-claude-user id directory (+ time 3) "A note" :meta t)
                 (drover-fixture-claude-launch id directory (+ time 4) (format "toolu_%d" index)))))
      (drover-fixture-codex "0a1b2c3d-4e5f-4a6b-8c7d-9e0f1a2b3c4d" directory :start (+ base 5)
                            :prompt "Add the export command")
      (let ((skipping (drover-prompts-test-collect))
            (parsing (let ((drover-prompts--skip-lines nil)) (drover-prompts-test-collect))))
        (should (length= (plist-get skipping :prompts) 41))
        (should (equal skipping parsing))))))

(ert-deftest drover-prompts-test-gives-way ()
  "A long reading leaves Emacs reading its processes between its slices.
Waiting as its command loop does, through `read-event', Emacs runs the
timers due again and again before it reads its processes: slices each
scheduling the next at once kept it from reading for as long as the
reading lasted, its peers unheard.  So did slices that a slow redisplay
made due before Emacs would read, as they are here, with no delay."
  (drover-prompts-test-with
    (let* ((base drover-prompts-test--base)
           (id drover-prompts-test--claude)
           (directory (expand-file-name "repo/" home))
           (file (drover-fixture-claude id directory :start (+ base 1) :prompt "Prompt 0"))
           (heard 0)
           (talker nil)
           (drover-slice-delay 0)
           (result nil))
      (apply #'drover-fixture-claude-append file
             (cl-loop for index from 1 below 300
                      collect (drover-fixture-claude-user id directory (+ base 1 index) (format "Prompt %d" index))))
      (unwind-protect
          (let ((reader (symbol-function 'drover-prompts--claude-prompt)))
            ;; Another process saying something every 20 ms.
            (setq talker (make-process :name "drover-prompts-test-talker" :noquery t :connection-type 'pipe
                                       :command (drover-test-emacs-command
                                                 "--eval" "(while t (message \"x\") (sleep-for 0.02))")
                                       :filter (lambda (_process _text) (cl-incf heard))))
            (with-timeout (20 (error "The talker did not talk"))
              (while (zerop heard) (accept-process-output talker 0.05)))
            ;; Each prompt takes 4 ms to read: a reading of over a second.
            (cl-letf (((symbol-function 'drover-prompts--claude-prompt)
                       (lambda (&rest arguments)
                         (let ((end (+ (float-time) 0.004)))
                           (while (< (float-time) end)))
                         (apply reader arguments))))
              (let ((before heard)
                    (start (float-time)))
                (drover-prompts-collect base (+ base 86400) (lambda (value) (setq result value)))
                (with-timeout (30 (error "The prompts were not read in time"))
                  (while (not result)
                    (read-event nil nil 0.05)))
                (should (> (- (float-time) start) 1.0))
                (should (length= (plist-get result :prompts) 300))
                ;; Read every few slices, not once at the end.
                (should (> (- heard before) 10)))))
        (when talker (delete-process talker))))))

;;;; Between hosts

(ert-deftest drover-prompts-test-wire ()
  "What travels is bounded, the oldest left out first; what comes from a peer is checked."
  (drover-prompts-test-with
    (let* ((prompts (list (list :engine 'opencode :id "ses_a" :time 1.0e9 :text "Old" :cut nil
                                :directory "/work/" :title "A")
                          (list :engine 'claude-code :id "x" :time 1.1e9 :text "New" :cut 9000)))
           (wire (drover-prompts--encode (list :prompts prompts :cut 2 :left '((automation . 3) (queue . 2))
                                               :failures '((codex . "unreadable")))))
           (decoded (drover-prompts--decode (json-parse-string (json-serialize wire) :object-type 'plist)
                                            "peer")))
      (should (equal (plist-get decoded :left) '((automation . 3) (queue . 2))))
      ;; Nothing left out, nothing told; a peer on an older drover tells none.
      (should-not (plist-member (drover-prompts--encode (list :prompts prompts :cut 0 :failures nil)) :lo))
      (should-not (plist-get (drover-prompts--decode (list :p [] :cut 0 :f []) "old") :left))
      (should (equal (mapcar (lambda (prompt) (plist-get prompt :text)) (plist-get decoded :prompts))
                     '("Old" "New")))
      (should (equal (plist-get (car (plist-get decoded :prompts)) :host) "peer"))
      (should (equal (plist-get (car (plist-get decoded :prompts)) :directory) "/work/"))
      (should (= (plist-get (cadr (plist-get decoded :prompts)) :cut) 9000))
      (should (= (plist-get decoded :cut) 2))
      (should (equal (plist-get decoded :failures) '((codex . "unreadable"))))
      (let ((drover-prompts-remote-bytes 100))
        (let ((cut (drover-prompts--encode (list :prompts prompts :cut 0 :failures nil))))
          (should (length= (plist-get cut :p) 1))
          (should (equal (plist-get (aref (plist-get cut :p) 0) :x) "New"))
          (should (= (plist-get cut :cut) 1)))))
    ;; Hostile values: bounded, or dropped.
    (let* ((drover-prompts-text-limit 100)
           (decoded (drover-prompts--decode
                     (list :p (vector (list :g "no-such-engine-here" :id "a" :t 1.0e9 :x "x")
                                      (list :g "opencode" :id "b" :t "soon" :x "x")
                                      (list :g "opencode" :id (make-string 500 ?i) :t 1.0e9
                                            :x (make-string 100000 ?x) :d (make-string 5000 ?d) :c -4)
                                      "junk")
                           :cut "many" :f (vector (list :g "codex" :m (make-string 5000 ?m)) 7)
                           :lo (list :automation -1 :queue "many" :agent 4 :elsewhere 9))
                     "peer"))
           (prompt (car (plist-get decoded :prompts))))
      (should (length= (plist-get decoded :prompts) 1))
      (should (<= (length (plist-get prompt :id)) 201))
      (should (length= (plist-get prompt :text) 101))
      (should (= (plist-get prompt :cut) 100000))
      (should (<= (length (plist-get prompt :directory)) 1025))
      (should (= (plist-get decoded :cut) 0))
      (should (equal (plist-get decoded :left) '((agent . 4))))
      (should (<= (length (cdar (plist-get decoded :failures))) 301)))))

(ert-deftest drover-prompts-test-gather-this-host ()
  "Without peers, the prompts gathered are this host's, its answer told."
  (skip-unless (and (fboundp 'sqlite-available-p) (sqlite-available-p)))
  (drover-prompts-test-with
    (let ((db (drover-prompts-test-oc-db))
          (base drover-prompts-test--base)
          (result nil))
      (unwind-protect
          (progn
            (drover-prompts-test-oc-session db "ses_a" nil home "Mine")
            (drover-prompts-test-oc-message db "msg_1" "ses_a" "user" (+ base 1) "Here"))
        (sqlite-close db))
      (drover-prompts-gather base (+ base 86400) (lambda (value) (setq result value)))
      (with-timeout (10 (error "Not gathered in time"))
        (while (not result) (accept-process-output nil 0.01)))
      (should (equal (drover-prompts-test-texts result) '("Here")))
      (should (null (plist-get (car (plist-get result :prompts)) :host)))
      (let ((host (car (plist-get result :hosts))))
        (should (length= (plist-get result :hosts) 1))
        (should (null (plist-get host :host)))
        (should (eq (plist-get host :status) 'ok))
        (should (= (plist-get host :count) 1)))
      ;; Stopped, it calls back no more.
      (let ((called nil))
        (funcall (drover-prompts-gather base (+ base 86400) (lambda (_) (setq called t))))
        (accept-process-output nil 0.2)
        (should-not called)))))

(ert-deftest drover-prompts-test-gather-peers ()
  "Each peer is asked or told why not; one answering late is told so, its prompts left out."
  (drover-prompts-test-with
    (let ((base drover-prompts-test--base)
          (asked nil)
          (result nil))
      (cl-letf (((symbol-function 'drover-remote-hosts)
                 (lambda () '(("core" "Core" ready) ("away" "Away" offline)
                              ("broken" "Broken" ready) ("slow" "Slow" ready))))
                ((symbol-function 'drover-remote-ask-prompts)
                 (lambda (name request callback _seconds)
                   (push (cons name request) asked)
                   (pcase name
                     ("core" (run-at-time 0.05 nil callback
                                          (list :p (vector (list :g "codex" :id "c1" :t (+ base 5) :x "From Core"))
                                                :cut 0 :f [] :lo (list :queue 2))
                                          nil))
                     ("broken" (run-at-time 0.05 nil callback nil "it failed there"))))))
        (drover-prompts-gather base (+ base 86400) (lambda (value) (setq result value)) 1)
        (with-timeout (10 (error "Not gathered in time"))
          (while (not result) (accept-process-output nil 0.01))))
      (should (equal (sort (mapcar #'car asked) #'string<) '("broken" "core" "slow")))
      (should (equal (plist-get (cdar asked) :since) base))
      (should (equal (mapcar (lambda (prompt) (list (plist-get prompt :host) (plist-get prompt :text)))
                             (plist-get result :prompts))
                     '(("core" "From Core"))))
      (should (equal (mapcar (lambda (host) (list (plist-get host :host) (plist-get host :label)
                                                  (plist-get host :status)))
                             (plist-get result :hosts))
                     `((nil ,(drover-host-label nil) ok) ("core" "Core" ok) ("away" "Away" offline)
                       ("broken" "Broken" failed) ("slow" "Slow" failed))))
      (should (equal (plist-get (nth 1 (plist-get result :hosts)) :left) '((queue . 2))))
      (should (equal (plist-get (nth 3 (plist-get result :hosts)) :message) "it failed there"))
      (should (string-match-p "did not answer" (plist-get (nth 4 (plist-get result :hosts)) :message))))))

(provide 'drover-prompts-test)
;;; drover-prompts-test.el ends here
