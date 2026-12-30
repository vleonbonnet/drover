;;; drover-turns-test.el --- Tests of what the turns prompts started cost  -*- lexical-binding: t; -*-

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

;; Turns read from OpenCode's database, Claude Code's transcripts and
;; Codex's rollouts, all in the throwaway homes of
;; `drover-test-with-homes', OpenCode's database made with the tables
;; and members its service writes.  Every usage is priced, at
;; `drover-turns-test-prices', or as OpenCode recorded it.

;;; Code:

(require 'drover-test-helpers)
(require 'drover-transcript-fixtures)
(require 'drover-turns)

(defconst drover-turns-test-prices
  '(("opus" :input 5 :output 25 :cache-read 0.5 :cache-write 6.25 :cache-write-1h 10)
    ("gpt" :input 1 :output 8 :cache-read 0.1 :cache-write 0))
  "Prices of the tests, dollars per million tokens.")

(defmacro drover-turns-test-with (&rest body)
  "Run BODY over the fixtures' homes, every usage priced."
  (declare (indent 0) (debug t))
  `(drover-test-with-homes
     (let ((drover-usage-prices drover-turns-test-prices)
           (drover-usage-billing '((nil nil priced)))
           (drover-usage--catalog nil))
       (cl-letf (((symbol-function 'drover-usage--opencode-catalog) #'ignore))
         ,@body))))

(defun drover-turns-test-read (engine id starts)
  "Return the turns STARTS began in conversation ID of ENGINE, waited for."
  (let ((answer 'waiting))
    (drover-turns-read engine id starts (lambda (turns) (setq answer turns)))
    (with-timeout (20 (error "The turns were not read"))
      (while (eq answer 'waiting)
        (accept-process-output nil 0.01)))
    answer))

(defun drover-turns-test-cost (turn &optional key)
  "Return what TURN cost, its :sum or KEY's, in dollars."
  (let ((sum (plist-get turn (or key :sum))))
    (and sum (drover-usage-sum-cost sum))))

(defun drover-turns-test-cost= (a b)
  "Return non-nil when the costs A and B are the same, to a billionth of a dollar."
  (and a b (< (abs (- a b)) 1e-9)))

;;;; OpenCode

(defun drover-turns-test-oc-db ()
  "Make OpenCode's database, with the tables and columns read; return it."
  (make-directory (file-name-directory drover-opencode-database) t)
  (let ((db (sqlite-open drover-opencode-database)))
    (sqlite-execute db "CREATE TABLE session_v2 (id text PRIMARY KEY, parent_id text, directory text, title text, time_created integer, time_archived integer)")
    (sqlite-execute db "CREATE TABLE session_message (id text PRIMARY KEY, session_id text NOT NULL, type text NOT NULL, seq integer, time_created integer NOT NULL, data text NOT NULL)")
    (sqlite-execute db "CREATE TABLE session_part (message_id text, session_id text, ordinal integer, type text, data text)")
    db))

(defun drover-turns-test-oc-message (db session seq id type time &rest members)
  "Add to DB the message ID of SESSION, of TYPE, at SEQ and TIME, with MEMBERS."
  (sqlite-execute db "INSERT INTO session_message VALUES (?, ?, ?, ?, ?, ?)"
                  (list id session type seq (round (* 1000 time))
                        (json-serialize (drover-fixture--object (append (list :type type) members))))))

(cl-defun drover-turns-test-oc-step (db session seq id time &key (cost 0.1) (tokens '(10 20 0 100 0)) files text
                                       tools (model "claude-opus-5-5"))
  "Add to DB a step ID of SESSION at SEQ and TIME, costing COST.
TOKENS is (INPUT OUTPUT REASONING READ WRITE); FILES the files it
changed, TEXT what it said, TOOLS the names of the tools it called."
  (apply #'drover-turns-test-oc-message db session seq id "assistant" time
         :model (list :id model :providerID "gateway")
         :tokens (list :input (nth 0 tokens) :output (nth 1 tokens) :reasoning (nth 2 tokens)
                       :cache (list :read (nth 3 tokens) :write (nth 4 tokens)))
         :cost cost
         (and files (list :snapshot (list :files (vconcat files)))))
  (let ((ordinal 0))
    (when text
      (sqlite-execute db "INSERT INTO session_part VALUES (?, ?, ?, 'text', ?)"
                      (list id session (cl-incf ordinal) (json-serialize (list :type "text" :text text)))))
    (dolist (tool tools)
      (sqlite-execute db "INSERT INTO session_part VALUES (?, ?, ?, 'tool', ?)"
                      (list id session (cl-incf ordinal) (json-serialize (list :type "tool" :name tool)))))))

(defun drover-turns-test-oc-session (db id parent time)
  "Add to DB the session ID, a child of PARENT or nil, made at TIME."
  (sqlite-execute db "INSERT INTO session_v2 VALUES (?, ?, '/work', 'Work', ?, NULL)"
                  (list id parent (round (* 1000 time)))))

(ert-deftest drover-turns-test-opencode ()
  "An automation's turn runs from its prompt to the next idle, its subagents' cost apart."
  (drover-turns-test-with
    (let ((db (drover-turns-test-oc-db))
          (now 1796000000.0))
      (drover-turns-test-oc-session db "ses_w" nil (- now 1000))
      ;; A turn of the user's, then the watchdog's.
      (drover-turns-test-oc-message db "ses_w" 1 "msg_u0" "user" (- now 900) :text "do it")
      (drover-turns-test-oc-step db "ses_w" 2 "msg_a0" (- now 899) :cost 5)
      (drover-turns-test-oc-message db "ses_w" 3 "msg_i0" "idle" (- now 890) :outcome "succeeded")
      (drover-turns-test-oc-message db "ses_w" 10 "msg_aut_x_1" "user" now :text "Watchdog: check the build")
      (drover-turns-test-oc-step db "ses_w" 11 "msg_a1" (+ now 1) :cost 0.1 :files '("a.org") :tools '("shell" "shell"))
      (drover-turns-test-oc-step db "ses_w" 12 "msg_a2" (+ now 9) :cost 0.2 :text "Nothing changed."
                                 :tools '("read"))
      (drover-turns-test-oc-message db "ses_w" 13 "msg_i1" "idle" (+ now 30) :outcome "succeeded")
      (drover-turns-test-oc-session db "ses_c" "ses_w" (+ now 5))
      (drover-turns-test-oc-session db "ses_g" "ses_c" (+ now 6))
      (drover-turns-test-oc-step db "ses_c" 1 "msg_c1" (+ now 6) :cost 1.0)
      (drover-turns-test-oc-step db "ses_g" 1 "msg_g1" (+ now 7) :cost 0.5)
      ;; A subagent started after the turn is not its work.
      (drover-turns-test-oc-session db "ses_late" "ses_w" (+ now 500))
      (drover-turns-test-oc-step db "ses_late" 1 "msg_l1" (+ now 501) :cost 9)
      ;; Sent while the user's turn ran: it joins it.
      (drover-turns-test-oc-message db "ses_w" 20 "msg_u2" "user" (+ now 600) :text "and this")
      (drover-turns-test-oc-message db "ses_w" 21 "msg_aut_x_2" "user" (+ now 601) :text "Watchdog: check the build")
      (drover-turns-test-oc-step db "ses_w" 22 "msg_a3" (+ now 602) :cost 0.05 :text "Busy.")
      (drover-turns-test-oc-message db "ses_w" 23 "msg_i2" "idle" (+ now 610) :outcome "succeeded")
      ;; A prompt drover's queue sent, found by its time and text; then one still running.
      (drover-turns-test-oc-message db "ses_w" 40 "msg_q" "user" (+ now 1002) :text "Package watch: run mu find")
      (drover-turns-test-oc-step db "ses_w" 41 "msg_a4" (+ now 1003) :cost 0.3 :text "No delivery.")
      (drover-turns-test-oc-message db "ses_w" 42 "msg_i3" "idle" (+ now 1010) :outcome "succeeded")
      (drover-turns-test-oc-message db "ses_w" 50 "msg_aut_x_3" "user" (+ now 2000) :text "Watchdog: check the build")
      (drover-turns-test-oc-step db "ses_w" 51 "msg_a5" (+ now 2001) :cost 0.4)
      (sqlite-close db)
      (pcase-let ((`(,first ,joined ,queued ,running ,missing)
                   (drover-turns-test-read
                    'opencode "ses_w"
                    (list (list :time now :message "msg_aut_x_1")
                          (list :time (+ now 601) :message "msg_aut_x_2")
                          (list :time (+ now 1000) :text "Package watch: run mu find, then tell me")
                          (list :time (+ now 2000) :message "msg_aut_x_3")
                          (list :time (+ now 3000) :message "msg_aut_x_9")))))
        (should (plist-get first :found))
        (should (= (plist-get first :steps) 2))
        (should (drover-turns-test-cost= (drover-turns-test-cost first) 0.3))
        (should (drover-turns-test-cost= (drover-turns-test-cost first :work) 1.5))
        (should (= (plist-get first :subagents) 1))
        (should (equal (plist-get first :reply) "Nothing changed."))
        (should (equal (plist-get first :tools) '(("shell" . 2) ("read" . 1))))
        (should (= (plist-get first :files) 1))
        (should (= (plist-get first :end) (+ now 30)))
        (should-not (plist-get first :open))
        (should-not (plist-get first :joined))
        (should (equal (plist-get first :model) "claude-opus-5-5"))
        (should (= (drover-usage-sum-read (plist-get first :sum)) 200))
        (should (plist-get joined :joined))
        (should (drover-turns-test-cost= (drover-turns-test-cost joined) 0.05))
        (should (equal (plist-get queued :reply) "No delivery."))
        (should (= (plist-get queued :time) (+ now 1002)))
        (should (plist-get running :open))
        (should (drover-turns-test-cost= (drover-turns-test-cost running) 0.4))
        (should-not (plist-get missing :found))))))

(ert-deftest drover-turns-test-opencode-run-child ()
  "A run's own child session is the run whole, its subagents its work."
  (drover-turns-test-with
    (let ((db (drover-turns-test-oc-db))
          (now 1796000000.0))
      (drover-turns-test-oc-session db "ses_w" nil (- now 1000))
      (drover-turns-test-oc-session db "ses_aut_y_1" "ses_w" now)
      (drover-turns-test-oc-message db "ses_aut_y_1" 1 "msg_aut_y_1" "user" now :text "Triage the inbox")
      (drover-turns-test-oc-step db "ses_aut_y_1" 2 "msg_b1" (+ now 1) :cost 0.2)
      (drover-turns-test-oc-message db "ses_aut_y_1" 3 "msg_bi" "idle" (+ now 5) :outcome "succeeded")
      (drover-turns-test-oc-step db "ses_aut_y_1" 4 "msg_b2" (+ now 6) :cost 0.1 :text "Done.")
      (drover-turns-test-oc-message db "ses_aut_y_1" 5 "msg_bj" "idle" (+ now 9) :outcome "succeeded")
      (drover-turns-test-oc-session db "ses_k" "ses_aut_y_1" (+ now 600))
      (drover-turns-test-oc-step db "ses_k" 1 "msg_k1" (+ now 601) :cost 2)
      (sqlite-close db)
      (let ((turn (car (drover-turns-test-read 'opencode "ses_aut_y_1"
                                               (list (list :time now :message "msg_aut_y_1"))))))
        (should (= (plist-get turn :steps) 2))
        (should (drover-turns-test-cost= (drover-turns-test-cost turn) 0.3))
        (should (drover-turns-test-cost= (drover-turns-test-cost turn :work) 2))
        (should (equal (plist-get turn :reply) "Done."))
        (should (= (plist-get turn :end) (+ now 9)))))))

(ert-deftest drover-turns-test-opencode-unread ()
  "Without OpenCode's database, each turn tells why it was not found."
  (drover-turns-test-with
    (should (equal (drover-turns-test-read 'opencode "ses_w" (list (list :time 1.0 :message "msg_x")))
                   '((:found nil :failure "OpenCode's database cannot be read"))))
    (should (equal (plist-get (car (drover-turns-test-read 'claude-code "nothing-here" (list (list :time 1.0))))
                              :failure)
                   "no transcript"))))

;;;; Claude Code

(defconst drover-turns-test-claude "cccccccc-0000-4000-8000-00000000000c"
  "A conversation of Claude Code.")

(defun drover-turns-test-claude-reply (time message usage &rest content)
  "Return a reply of the test conversation at TIME, MESSAGE its message.
USAGE is a plist of `drover-fixture-claude-usage'; CONTENT its blocks."
  (drover-fixture-line
   :parentUuid :null :isSidechain :false :type "assistant"
   :message (list :model "claude-opus-5-5" :id message :type "message" :role "assistant"
                  :content (vconcat content) :stop_reason "end_turn" :usage usage)
   :uuid (format "a%d-%s" (truncate time) message) :timestamp (drover-fixture-time time)
   :sessionId drover-turns-test-claude))

(defun drover-turns-test-claude-end (time)
  "Return the record Claude Code writes as a turn ends at TIME."
  (drover-fixture-line :type "system" :subtype "turn_duration" :durationMs 20000
                       :timestamp (drover-fixture-time time) :sessionId drover-turns-test-claude))

(ert-deftest drover-turns-test-claude-code ()
  "A scheduled prompt's turn runs to its end, each message counted once, its subagent apart."
  (drover-turns-test-with
    (let* ((id drover-turns-test-claude)
           (directory (expand-file-name "work/" home))
           (file (drover-fixture-claude-file id directory))
           (now 1796000000.0)
           (usage (drover-fixture-claude-usage :input 10 :read 1000 :hour 200 :output 50))
           (old (cl-loop for index below 400
                         collect (drover-fixture-claude-user id directory (- now 86400 (- 400 index))
                                                             (make-string 1500 ?o)))))
      (drover-fixture-write
       file
       (append
        old
        (list (drover-turns-test-claude-end (- now 86000))
              (drover-fixture-claude-user id directory (+ now 2) "Package watch (every 8 h). Run mu find")
              (drover-turns-test-claude-reply (+ now 3) "msg_1" usage
                                              (list :type "tool_use" :id "t1" :name "Bash"
                                                    :input (list :command "mu find")))
              ;; The same message, recorded again with its final usage.
              (drover-turns-test-claude-reply (+ now 4) "msg_1" usage
                                              (list :type "tool_use" :id "t2" :name "Edit" :input (list)))
              (drover-fixture-line :type "user" :isSidechain :false
                                   :message (list :role "user"
                                                  :content (vector (list :tool_use_id "t2" :type "tool_result"
                                                                         :content "ok")))
                                   :toolUseResult (list :filePath "/work/notes.org" :structuredPatch [])
                                   :timestamp (drover-fixture-time (+ now 5)) :sessionId id)
              (drover-turns-test-claude-reply (+ now 6) "msg_2" usage
                                              (list :type "text" :text "No new delivery."))
              (drover-turns-test-claude-end (+ now 7))
              (drover-fixture-claude-user id directory (+ now 100) "Something else")
              (drover-turns-test-claude-reply (+ now 101) "msg_3" usage (list :type "text" :text "Sure."))
              (drover-turns-test-claude-end (+ now 102))
              (drover-fixture-claude-user id directory (+ now 1000)
                                          "<pasted_content>Package watch (every 8 h). Run mu find</pasted_content>")
              (drover-turns-test-claude-reply (+ now 1001) "msg_4" usage (list :type "text" :text "Still none.")))))
      (drover-fixture-write (expand-file-name "subagents/agent-1.jsonl" (file-name-sans-extension file))
                            (list (drover-fixture-claude-user id directory (+ now 5) "Look" :sidechain t)
                                  (drover-turns-test-claude-reply (+ now 5) "msg_s" usage
                                                                  (list :type "text" :text "Seen."))))
      (should (> (file-attribute-size (file-attributes file)) (* 2 drover-turns-seek-window)))
      ;; The day before is passed over, but for less than a window.
      (should (< 0 (drover-turns--seek file (file-attribute-size (file-attributes file)) (- now 200))))
      (pcase-let* ((per (/ (+ (* 10 5) (* 50 25) (* 1000 0.5) (* 200 10)) 1e6))
                   (`(,first ,second ,missing)
                    (drover-turns-test-read 'claude-code id
                                            (list (list :time now :text "Package watch (every 8 h). Run mu find")
                                                  (list :time (+ now 999) :text "Package watch (every 8 h). Run mu find")
                                                  (list :time (+ now 5000) :text "Gone")))))
        (should (plist-get first :found))
        (should (= (plist-get first :time) (+ now 2)))
        (should (= (plist-get first :end) (+ now 7)))
        (should (= (plist-get first :steps) 2))
        (should (drover-turns-test-cost= (drover-turns-test-cost first) (* 2 per)))
        (should (drover-turns-test-cost= (drover-turns-test-cost first :work) per))
        (should (= (plist-get first :subagents) 1))
        (should (equal (plist-get first :reply) "No new delivery."))
        (should (equal (plist-get first :tools) '(("Bash" . 1) ("Edit" . 1))))
        (should (= (plist-get first :files) 1))
        (should-not (plist-get first :joined))
        (should (plist-get second :open))
        (should (equal (plist-get second :reply) "Still none."))
        (should-not (plist-get missing :found))))))

;;;; Codex

(ert-deftest drover-turns-test-codex ()
  "A prompt's turn in a rollout runs to its task's end, with its patch's files."
  (drover-turns-test-with
    (let* ((id "019a0000-0000-7000-8000-0000000000dd")
           (now 1796000000.0)
           (file (drover-fixture-codex-file id now)))
      (drover-fixture-write
       file
       (list (drover-fixture-line :timestamp (drover-fixture-time now) :type "session_meta"
                                  :payload (list :id id :model_provider "openai"))
             (drover-fixture-line :timestamp (drover-fixture-time now) :type "turn_context"
                                  :payload (list :model "gpt-5.5"))
             (drover-fixture-codex-event (+ now 1) "user_message" :message "Check the release")
             (drover-fixture-codex-tokens (+ now 2) :input 3000 :cached 2000 :output 100)
             (drover-fixture-line :timestamp (drover-fixture-time (+ now 3)) :type "response_item"
                                  :payload (list :type "custom_tool_call" :name "apply_patch"
                                                 :input "*** Begin Patch\n*** Update File: a.rs\n*** Add File: b.rs\n*** End Patch\n"))
             (drover-fixture-codex-event (+ now 4) "agent_message" :message "Released.")
             (drover-fixture-codex-event (+ now 5) "task_complete")
             (drover-fixture-codex-event (+ now 50) "user_message" :message "Other")
             (drover-fixture-codex-tokens (+ now 51) :input 9000 :cached 0 :output 900)))
      (let ((turn (car (drover-turns-test-read 'codex id (list (list :time now :text "Check the release"))))))
        (should (plist-get turn :found))
        (should (= (plist-get turn :end) (+ now 5)))
        (should (= (plist-get turn :steps) 1))
        (should (equal (plist-get turn :model) "gpt-5.5"))
        (should (drover-turns-test-cost= (drover-turns-test-cost turn)
                                         (/ (+ (* 1000 1) (* 100 8) (* 2000 0.1)) 1e6)))
        (should (equal (plist-get turn :reply) "Released."))
        (should (= (plist-get turn :files) 2))
        (should (equal (plist-get turn :tools) '(("apply_patch" . 1))))))))

(provide 'drover-turns-test)
;;; drover-turns-test.el ends here
