;;; drover-claude-code-transcripts-test.el --- Tests of Claude Code's closed conversations  -*- lexical-binding: t; -*-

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

;; The `claude-code' backend over transcripts of the fixtures, in the
;; throwaway homes of `drover-test-with-homes'; its index is looked at
;; synchronously, `drover-transcript-scan', rather than from timers, and
;; no front end is loaded: the resumers are stubs.

;;; Code:

(require 'drover-test-helpers)
(require 'drover-transcript-fixtures)
(require 'drover-list)

(defmacro drover-claude-code-transcripts-test-with (&rest body)
  "Run BODY with the `claude-code' backend alone, over the fixtures' homes.
Its index is fresh, the transcripts' directory and drover's state
empty; `home' is the homes' directory, and `index' the index."
  (declare (indent 0) (debug t))
  `(drover-test-with-homes
     (drover-test-with-backend nil
       (let ((drover-claude-code-transcripts--users nil)
             (drover-claude-code-transcripts--index nil)
             (drover-claude-code-transcripts--task-files (make-hash-table :test #'equal))
             (drover-claude-code-transcripts--agents (make-hash-table :test #'equal))
             (drover-claude-code-transcripts--title-queue nil)
             (drover-claude-code-transcripts--title-scan nil)
             (drover-claude-code-agents-interval nil)
             (drover-claude-code-history-days nil)
             (drover--resumers nil)
             (drover--resumer-properties nil)
             (drover-resume-front-ends nil))
         (setq drover--backends nil)
         (drover-claude-code-transcripts-install 'test)
         (let ((index drover-claude-code-transcripts--index))
           (ignore index)
           (unwind-protect
               (progn ,@body)
             (drover-claude-code-transcripts-uninstall 'test)))))))

(defun drover-claude-code-transcripts-test-scan ()
  "Look at the transcripts now, and follow the changes reported."
  (drover-transcript-scan drover-claude-code-transcripts--index)
  (drover-changed-now))

(defun drover-claude-code-transcripts-test-ids ()
  "Return the identifiers of the sessions drover lists, sorted."
  (sort (mapcar #'drover-session-id (drover-sessions)) #'string<))

(defun drover-claude-code-transcripts-test-at-point (ids)
  "Return the identifiers of the sessions at point on the lines of IDS in the list.
The list is drawn anew, its sessions of collapsed groups too, and
killed after."
  (let ((buffer (drover-list--buffer)))
    (unwind-protect
        (with-current-buffer buffer
          (revert-buffer)
          (drover-list--draw-deferred)
          (mapcar (lambda (id)
                    (goto-char (oref (drover-list--find-session (cons 'claude-code id)) start))
                    (drover-session-id (drover-session-at-point)))
                  ids))
      (kill-buffer buffer))))

(defmacro drover-claude-code-transcripts-test-counting-reads (&rest body)
  "Run BODY, and return the bytes of transcripts it read, as (BYTES . VALUE)."
  (declare (indent 0) (debug t))
  `(let ((bytes 0)
         (insert (symbol-function 'drover-transcript-insert)))
     (cl-letf (((symbol-function 'drover-transcript-insert)
                (lambda (file beg end)
                  (cl-incf bytes (- end beg))
                  (funcall insert file beg end))))
       (let ((value (progn ,@body)))
         (cons bytes value)))))

;;;; Reading transcripts

(ert-deftest drover-claude-code-transcripts-test-record ()
  "A transcript tells its conversation as the CLI's picker reads it."
  (drover-claude-code-transcripts-test-with
    (drover-test-write-claude-catalog)
    (let ((project (expand-file-name "work/app/" home)))
      (drover-fixture-claude "a1" project :ai-title "Keep the login page" :effort "xhigh"
                             :mode "plan" :branch "fix-login")
      (drover-fixture-claude "b2" project :prompt "Bump the SDK\nto 2.0" :model "claude-sonnet-5-5")
      (drover-claude-code-transcripts-test-scan)
      (let ((a (drover-find 'claude-code "a1"))
            (b (drover-find 'claude-code "b2")))
        (should (equal (list (drover-session-title a) (drover-session-directory a)
                             (drover-session-branch a) (drover-session-status a)
                             (drover-session-engine a) (drover-session-engine-id a)
                             (drover-session-model a) (drover-session-effort a) (drover-session-agent a)
                             (drover-session-created a) (drover-session-updated a))
                       (list "Keep the login page" project "fix-login" 'idle 'claude-code "a1"
                             "Opus 5.5" "xhigh" "plan" 1790000000.0 1790000002.0)))
        ;; Without a title, its first prompt's first line: not the
        ;; command note before it.
        (should (equal (drover-session-title b) "Bump the SDK"))
        (should (equal (drover-session-model b) "Sonnet 5.5"))
        (should-not (drover-session-agent b))
        (should-not (drover-session-buffer b))))))

(ert-deftest drover-claude-code-transcripts-test-not-prompts ()
  "Commands, their output and the note of an interruption title no conversation."
  (dolist (text '("<command-name>/plugin</command-name>" "<local-command-stdout>ok</local-command-stdout>"
                  "[Request interrupted by user]" "[Request interrupted by user for tool use]"))
    (should-not (drover-claude-code--prompt-p
                 `((type . "user") (message (content ((type . "text") (text . ,text))))))))
  (should (equal (drover-claude-code--prompt-p
                  '((type . "user") (message (content . "Why was the request interrupted?"))))
                 "Why was the request interrupted?"))
  ;; Nor the summary a compaction leaves.
  (should-not (drover-claude-code--prompt-p
               (json-parse-string (drover-fixture-claude-summary "s" "/work/" 1790000000.0)
                                  :object-type 'alist :null-object nil :false-object nil))))

(ert-deftest drover-claude-code-transcripts-test-pending-call ()
  "The call a conversation waits on is its newest call without a result: its tool, its arguments, what it acts on."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude "t1" project))
           (call (lambda (id name &rest input)
                   (drover-fixture-line :type "assistant" :sessionId "t1" :isSidechain :false
                                        :message (list :role "assistant"
                                                       :content (vector (list :type "text" :text "Let me do that.")
                                                                        (list :type "tool_use" :id id :name name
                                                                              :input input))))))
           (result (lambda (id)
                     (drover-fixture-line :type "user" :sessionId "t1" :isSidechain :false
                                          :message (list :role "user"
                                                         :content (vector (list :type "tool_result" :tool_use_id id
                                                                                :content "ok")))))))
      (drover-claude-code-transcripts-test-scan)
      ;; No call made: nothing.
      (should-not (drover-pending-call 'claude-code "t1"))
      ;; A call made, no result yet: the permission the terminal asks is for it.
      (drover-fixture-claude-append file (funcall call "toolu_1" "Bash" :command "rm -rf build" :description "Clean"
                                                  :timeout 5000 :run_in_background :false))
      (should (equal (drover-pending-call 'claude-code "t1")
                     '(:action "Bash"
                       :input (("command" . "rm -rf build") ("description" . "Clean") ("timeout" . 5000)
                               ("run_in_background" . :false))
                       :resources ("rm -rf build"))))
      ;; Its result recorded: nothing waits.
      (drover-fixture-claude-append file (funcall result "toolu_1"))
      (should-not (drover-pending-call 'claude-code "t1"))
      ;; Two calls made together, the first answered: the second waits.  A subagent's are not this conversation's.
      (drover-fixture-claude-append
       file
       (funcall call "toolu_2" "Read" :file_path "/work/a.el")
       (funcall call "toolu_3" "Edit" :file_path "/work/b.el" :old_string "a" :new_string (make-string 5000 ?b)
                :edits (vector (list :line 1 :text "x")))
       (drover-fixture-line :type "assistant" :sessionId "t1" :isSidechain t
                            :message (list :role "assistant"
                                           :content (vector (list :type "tool_use" :id "toolu_side" :name "Grep"
                                                                  :input (list :pattern "x")))))
       (funcall result "toolu_2"))
      (let ((waits (drover-pending-call 'claude-code "t1")))
        (should (equal (plist-get waits :action) "Edit"))
        (should (equal (plist-get waits :resources) '("/work/b.el")))
        (should (equal (mapcar #'car (plist-get waits :input)) '("file_path" "old_string" "new_string" "edits")))
        ;; An argument is bounded, and one that is no text travels as JSON.
        (should (length< (alist-get "new_string" (plist-get waits :input) nil nil #'equal)
                         (+ 2 drover-call-argument-limit)))
        (should (equal (alist-get "edits" (plist-get waits :input) nil nil #'equal) "[{\"line\":1,\"text\":\"x\"}]")))
      ;; A prompt of the user after it: its turn is another, and the call waits no more.
      (drover-fixture-claude-append file (drover-fixture-claude-user "t1" project 1790000100.0 "Never mind"))
      (should-not (drover-pending-call 'claude-code "t1"))
      ;; A conversation drover knows nothing of tells none.
      (should-not (drover-pending-call 'claude-code "nope")))))

(ert-deftest drover-claude-code-transcripts-test-titles ()
  "The title the user gave wins over the one the CLI generated, the newest of each."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude "t1" project :ai-title "Old title" :custom-title "Mine")))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-session-title (drover-find 'claude-code "t1")) "Mine"))
      (drover-fixture-claude-append file (drover-fixture-claude-meta "t1" "custom-title" :customTitle "Renamed"))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-session-title (drover-find 'claude-code "t1")) "Renamed")))))

(defun drover-claude-code-transcripts-test-approve (file id name)
  "Append to transcript FILE of conversation ID what the CLI records as a plan is approved.
NAME is the agent's name it gives the session: an ai-title, then the
agent's name, as at every turn after."
  (drover-fixture-claude-append file
                                (drover-fixture-claude-meta id "ai-title" :aiTitle name)
                                (drover-fixture-claude-meta id "agent-name" :agentName name)))

(defun drover-claude-code-transcripts-test-title (id)
  "Look at the transcripts, then return the title drover lists conversation ID under."
  (drover-claude-code-transcripts-test-scan)
  (drover-session-title (drover-find 'claude-code id)))

(defun drover-claude-code-transcripts-test-titles-read (&optional seconds)
  "Wait for the transcripts read whole for their titles, SECONDS at most.
Then follow the changes reported.  Return non-nil when none is left."
  (let ((deadline (+ (float-time) (or seconds 10))))
    (while (and (or drover-claude-code-transcripts--title-scan drover-claude-code-transcripts--title-queue)
                (< (float-time) deadline))
      (accept-process-output nil 0.005))
    (drover-changed-now)
    (not (or drover-claude-code-transcripts--title-scan drover-claude-code-transcripts--title-queue))))

(ert-deftest drover-claude-code-transcripts-test-plan-names ()
  "The name the CLI gives a session as its plan is approved is no title.
It records that name as an ai-title, then as the agent's name, at every
turn after: the title is the newest ai-title naming no agent, as Claude
Code's desktop app shows it; else that name, before the first prompt."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude "p1" project :ai-title "Login redirect")))
      (should (equal (drover-claude-code-transcripts-test-title "p1") "Login redirect"))
      (dotimes (_ 2)
        (drover-claude-code-transcripts-test-approve file "p1" "fix-login-redirect"))
      (should (equal (drover-claude-code-transcripts-test-title "p1") "Login redirect"))
      (should (equal (drover-recorded-title 'claude-code "p1") "Login redirect"))
      (should (equal (plist-get (drover-claude-code-transcripts--data "p1") :agent-names)
                     '("fix-login-redirect")))
      (should-not (plist-get (drover-claude-code-transcripts--data "p1") :title-unread))
      ;; Another plan approved: neither name is a title.
      (drover-claude-code-transcripts-test-approve file "p1" "redirect-tests")
      (should (equal (drover-claude-code-transcripts-test-title "p1") "Login redirect"))
      ;; The CLI titles the session anew.
      (drover-fixture-claude-append file (drover-fixture-claude-meta "p1" "ai-title" :aiTitle "Redirect tests"))
      (drover-claude-code-transcripts-test-approve file "p1" "redirect-tests")
      (should (equal (drover-claude-code-transcripts-test-title "p1") "Redirect tests"))
      ;; The title the user gave wins, as --name and /rename record it.
      (drover-fixture-claude-append file
                                    (drover-fixture-claude-meta "p1" "custom-title" :customTitle "Mine")
                                    (drover-fixture-claude-meta "p1" "agent-name" :agentName "Mine"))
      (should (equal (drover-claude-code-transcripts-test-title "p1") "Mine")))
    ;; Without a generated title, the agent's name.
    (let ((file (drover-fixture-claude "p2" (expand-file-name "work/" home) :prompt "Plan the client")))
      (should (equal (drover-claude-code-transcripts-test-title "p2") "Plan the client"))
      (drover-claude-code-transcripts-test-approve file "p2" "plan-the-client")
      (should (equal (drover-claude-code-transcripts-test-title "p2") "plan-the-client")))
    (should-not (drover-recorded-title 'claude-code "unknown"))))

(ert-deftest drover-claude-code-transcripts-test-plan-name-read-between ()
  "An ai-title read before the record of its agent's name is no title once that is read.
The CLI appends the two records apart: a look between them takes the
name for a generated title, the next one reads the transcript whole for
the title it hid."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           ;; Long enough to be read from where it ended, not anew.
           (file (drover-fixture-claude "g1" project :filler (* 3 drover-transcript-window)
                                        :ai-title "Login redirect")))
      (should (equal (drover-claude-code-transcripts-test-title "g1") "Login redirect"))
      (drover-fixture-claude-append file (drover-fixture-claude-meta "g1" "ai-title" :aiTitle "fix-login"))
      (should (equal (drover-claude-code-transcripts-test-title "g1") "fix-login"))
      (drover-fixture-claude-append file (drover-fixture-claude-meta "g1" "agent-name" :agentName "fix-login"))
      (drover-claude-code-transcripts-test-scan)
      (should (plist-get (drover-claude-code-transcripts--data "g1") :title-unread))
      (should (drover-claude-code-transcripts-test-titles-read))
      (should (equal (drover-session-title (drover-find 'claude-code "g1")) "Login redirect"))
      (should-not (plist-get (drover-claude-code-transcripts--data "g1") :title-unread)))))

(ert-deftest drover-claude-code-transcripts-test-title-far-back ()
  "A generated title further back than a read looks is found by reading the whole file.
Read in the background, in slices; until then the agent's name stands
for it, and the title is reported once found."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude "far" project :filler (* 2 drover-transcript-window)
                                        :ai-title "Session titles")))
      (drover-claude-code-transcripts-test-approve file "far" "match-titles")
      (apply #'drover-fixture-claude-append file
             (drover-fixture-claude-blob "far" (+ drover-transcript-look-back (* 4 drover-transcript-window))))
      (drover-claude-code-transcripts-test-approve file "far" "match-titles")
      (let ((drover-claude-code-transcripts--title-scan '(blocked))) ; Held, to look between.
        (should (equal (drover-claude-code-transcripts-test-title "far") "match-titles"))
        (should (plist-get (drover-claude-code-transcripts--data "far") :title-unread))
        (should (equal drover-claude-code-transcripts--title-queue (list file))))
      (drover-claude-code-transcripts--next-titles)
      (should (drover-claude-code-transcripts-test-titles-read))
      (should (equal (drover-session-title (drover-find 'claude-code "far")) "Session titles"))
      (should (equal (drover-recorded-title 'claude-code "far") "Session titles"))
      (should-not (plist-get (drover-claude-code-transcripts--data "far") :title-unread))
      ;; Kept between Emacs sessions, it is read again as the backend starts.
      (let ((entry (drover-transcript-entry index file)))
        (setf (drover-transcript-data entry)
              (plist-put (copy-sequence (drover-transcript-data entry)) :title-unread t)))
      (let ((drover-claude-code-transcripts--title-scan '(blocked)))
        (drover-claude-code-transcripts--queue-unread-titles)
        (should (equal drover-claude-code-transcripts--title-queue (list file)))
        ;; Stopping forgets them.
        (drover-claude-code-transcripts--stop-titles)
        (should-not drover-claude-code-transcripts--title-queue)
        (should-not drover-claude-code-transcripts--title-scan)))))

(ert-deftest drover-claude-code-transcripts-test-unlisted ()
  "A transcript of no message, as a session that ran a command and left, is not listed."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude-file "c3" project)))
      (make-directory project t)
      (drover-fixture-write file (list (drover-fixture-claude-meta "c3" "mode" :mode "normal")
                                       (drover-fixture-claude-user "c3" project 1790000000.0
                                                                   "<command-name>/model</command-name>"
                                                                   :meta t)))
      (drover-fixture-claude "d4" project)
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-claude-code-transcripts-test-ids) '("d4"))))))

(ert-deftest drover-claude-code-transcripts-test-large-file ()
  "A large transcript is read by its head and tail, then by what was appended."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude "big" project :filler 3000000 :ai-title "Big one"
                                        :prompt "Start the migration")))
      (should (> (file-attribute-size (file-attributes file)) 3000000))
      (let ((read (car (drover-claude-code-transcripts-test-counting-reads
                         (drover-claude-code-transcripts-test-scan)))))
        ;; Its tail holds no message: its last one is looked for before,
        ;; through the blobs, as far as the look back goes.
        (should (<= read (+ (* 2 drover-transcript-window) drover-transcript-look-back))))
      (let ((session (drover-find 'claude-code "big")))
        (should (equal (drover-session-title session) "Big one"))
        (should (eql (drover-session-updated session) 1790000002.0)))
      ;; A turn appended: only what was appended is read, and what the
      ;; head told stays.
      (drover-fixture-claude-append
       file
       (drover-fixture-claude-user "big" project 1790000100.0 "Go on")
       (drover-fixture-claude-assistant "big" project 1790000101.0 "Done." :model "claude-sonnet-5-5")
       (drover-fixture-claude-meta "big" "ai-title" :aiTitle "Migration done"))
      (let ((read (car (drover-claude-code-transcripts-test-counting-reads
                         (drover-claude-code-transcripts-test-scan)))))
        (should (< read 4096)))
      (let ((session (drover-find 'claude-code "big")))
        (should (equal (drover-session-title session) "Migration done"))
        (should (eql (drover-session-updated session) 1790000101.0))
        (should (equal (drover-session-model session) "claude-sonnet-5-5"))
        (should (eql (drover-session-created session) 1790000000.0)))
      ;; Nothing changed: nothing is read, a file status apiece.
      (should (zerop (car (drover-claude-code-transcripts-test-counting-reads
                            (drover-claude-code-transcripts-test-scan)))))
      ;; Replaced by a shorter one, it is read whole again.
      (delete-file file)
      (drover-fixture-claude "big" project :ai-title "Started over")
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-session-title (drover-find 'claude-code "big")) "Started over")))))

(ert-deftest drover-claude-code-transcripts-test-reopened ()
  "A conversation reopened is as old as its newest message, whatever the CLI appends.
The CLI appends records of its own as it resumes a conversation, some
with the time of now, and the file changes: its age and its place in the
sort stay those of its newest message, until a new one moves them."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (start 1790000000.0)
           (reopened (+ start (* 14 86400)))
           (file (drover-fixture-claude "r1" project :start start :ai-title "Keep the login page")))
      (drover-fixture-claude "r2" project :start (+ start 86400))
      (drover-claude-code-transcripts-test-scan)
      (drover-index)
      (apply #'drover-fixture-claude-append file (drover-fixture-claude-reopened "r1" project reopened))
      (set-file-times file (seconds-to-time reopened))
      (drover-claude-code-transcripts-test-scan)
      (cl-flet ((order () (mapcar #'drover-session-id (drover-sort (drover-index-sessions)))))
        (let ((session (drover-index-session '(claude-code . "r1"))))
          (should (eql (drover-session-updated session) (+ start 2)))
          (should (eql (drover-list--age-time session) (+ start 2)))
          (should (eql (drover--sort-time session) (+ start 2)))
          (should (equal (drover-session-title session) "Keep the login page")))
        (should (equal (order) '("r2" "r1")))
        ;; Read whole again, it tells the same.
        (should (eql (plist-get (drover-claude-code-transcripts--read file (file-attributes file) nil)
                                :updated)
                     (+ start 2)))
        ;; A new exchange is activity.
        (drover-fixture-claude-append file
                                      (drover-fixture-claude-user "r1" project (+ reopened 60) "Go on")
                                      (drover-fixture-claude-assistant "r1" project (+ reopened 61) "Done."))
        (drover-claude-code-transcripts-test-scan)
        (let ((session (drover-index-session '(claude-code . "r1"))))
          (should (eql (drover-session-updated session) (+ reopened 61)))
          (should (eql (drover--sort-time session) (+ reopened 61))))
        (should (equal (order) '("r1" "r2")))))))

(ert-deftest drover-claude-code-transcripts-test-reopened-large ()
  "The newest message is looked for before a tail the CLI's own records fill.
Records longer than the tail's window, as the attachments of a turn,
may follow it, read whole or appended."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (start 1790000000.0)
           (file (drover-fixture-claude "l1" project :start start :filler 200000)))
      (drover-fixture-claude-append file (drover-fixture-claude-user "l1" project (+ start 100) "More")
                                    (drover-fixture-claude-assistant "l1" project (+ start 101) "Here."))
      (apply #'drover-fixture-claude-append file
             (drover-fixture-line :type "attachment" :timestamp (drover-fixture-time (+ start 102))
                                  :attachment (list :content (make-string (* 2 drover-transcript-window) ?a)))
             (drover-fixture-claude-reopened "l1" project (+ start 86400)))
      (drover-claude-code-transcripts-test-scan)
      (should (eql (drover-session-updated (drover-find 'claude-code "l1")) (+ start 101)))
      ;; Appended to: what came after the size read is looked at, not before.
      (let ((read (car (drover-claude-code-transcripts-test-counting-reads
                         (apply #'drover-fixture-claude-append file
                                (drover-fixture-line :type "attachment"
                                                     :attachment (list :content (make-string 100000 ?b)))
                                (drover-fixture-claude-reopened "l1" project (+ start 90000)))
                         (drover-claude-code-transcripts-test-scan)))))
        (should (< read 200000)))
      (should (eql (drover-session-updated (drover-find 'claude-code "l1")) (+ start 101))))))

(ert-deftest drover-claude-code-transcripts-test-turn-before-tail ()
  "A transcript read anew tells the model of its newest turn, wherever it lies.
Records the readers skip after it, API requests Claude Code recorded,
push the turn out of the tail: it is looked for before, else in the
head."
  (drover-claude-code-transcripts-test-with
    (drover-test-write-claude-catalog)
    (let* ((project (expand-file-name "work/" home))
           (near (drover-fixture-claude "near" project :filler (* 4 drover-transcript-window))))
      (apply #'drover-fixture-claude-append near
             (drover-fixture-claude-user "near" project 1790000010.0 "Go on")
             (drover-fixture-claude-assistant "near" project 1790000011.0 "Done." :model "claude-sonnet-5-5"
                                              :effort "low"
                                              :usage (drover-fixture-claude-usage :input 10 :read 5000))
             (drover-fixture-claude-blob "near" (* 4 drover-transcript-window)))
      (drover-fixture-claude "far" project :filler (* 2 drover-transcript-look-back) :effort "xhigh")
      (drover-claude-code-transcripts-test-scan)
      (let ((near (drover-find 'claude-code "near"))
            (far (drover-find 'claude-code "far")))
        (should (equal (list (drover-session-model near) (drover-session-effort near)
                             (drover-session-provider-name near) (drover-session-context-tokens near))
                       '("Sonnet 5.5" "low" "Anthropic" 5010)))
        ;; Beyond the look back: the head's.
        (should (equal (list (drover-session-model far) (drover-session-effort far)
                             (drover-session-provider-name far))
                       '("Opus 5.5" "xhigh" "Anthropic")))))))

(ert-deftest drover-claude-code-transcripts-test-short-head-read-again ()
  "A transcript read before its first prompt was written is read whole once it grew."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude-file "new" project)))
      (make-directory project t)
      (drover-fixture-write file (list (drover-fixture-claude-meta "new" "mode" :mode "normal")))
      (drover-claude-code-transcripts-test-scan)
      (should-not (drover-claude-code-transcripts-test-ids))
      (drover-fixture-claude-append file (drover-fixture-claude-user "new" project 1790000000.0 "First words"))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-session-title (drover-find 'claude-code "new")) "First words")))))

(ert-deftest drover-claude-code-transcripts-test-subagents ()
  "Subagents' transcripts beside a conversation are its subagents."
  (drover-claude-code-transcripts-test-with
    (let ((project (expand-file-name "work/" home)))
      (drover-fixture-claude "p1" project :subagents '(("agent-a1" "Audit the parser" "Explore")))
      (drover-claude-code-transcripts-test-scan)
      (let ((subagent (drover-find 'claude-code "p1/agent-a1")))
        (should (equal (list (drover-session-title subagent) (drover-session-parent subagent)
                             (drover-session-agent subagent) (drover-session-directory subagent))
                       (list "Audit the parser" "p1" "Explore" project)))
        (should (equal (drover-session-parent (car (drover-subagents (drover-find 'claude-code "p1")
                                                                     (drover-sessions))))
                       "p1"))
        (should (drover-supports-p subagent :recap))
        (should-not (drover-supports-p subagent :delete))
        (should-not (drover-archivable-p subagent))
        (let (recap)
          (drover-recap subagent (lambda (value) (setq recap value)))
          (should (equal (plist-get recap :reply) "Found it."))
          (should (equal (plist-get recap :prompt) "Audit the parser")))))))

(ert-deftest drover-claude-code-transcripts-test-subagent-run ()
  "A subagent runs the model, effort and context its own transcript tells.
Its replies, all of a side chain, are read in its transcript, before
its tail when the tail holds none; in the conversation's transcript
they tell nothing of the conversation's model.  Excluding its provider
leaves out the conversation with its subagents."
  (drover-claude-code-transcripts-test-with
    (drover-test-write-claude-catalog)
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude "p1" project :effort "xhigh"
                                        :subagents `(("agent-a1" "Audit the parser" "Explore"
                                                      :model "claude-haiku-4-5-20251001" :effort "low"
                                                      :usage ,(drover-fixture-claude-usage :input 5 :read 1000))
                                                     ("agent-a2" "Plan the fix" "Plan"))))
           (transcript (expand-file-name "p1/subagents/agent-a1.jsonl" (file-name-directory file))))
      (apply #'drover-fixture-claude-append transcript
             (drover-fixture-claude-blob "p1" (* 4 drover-transcript-window)))
      (drover-fixture-claude-append file (drover-fixture-claude-assistant
                                          "p1" project 1790000004.0 "Sub" :sidechain t
                                          :model "claude-sonnet-5-5"))
      (drover-claude-code-transcripts-test-scan)
      (let ((explore (drover-find 'claude-code "p1/agent-a1"))
            (plan (drover-find 'claude-code "p1/agent-a2")))
        (should (equal (list (drover-session-model explore) (drover-session-effort explore)
                             (drover-session-provider-name explore) (drover-session-context-tokens explore)
                             (drover-session-context-limit explore))
                       '("Haiku 4.5" "low" "Anthropic" 1005 200000)))
        (should (equal (drover-session-provider explore)
                       (cdr (assoc "\\`anthropic\\'" opencode-provider-icons))))
        (should (equal (list (drover-session-model plan) (drover-session-provider-name plan)
                             (drover-session-context-tokens plan))
                       '("Opus 5.5" "Anthropic" nil))))
      (should (equal (drover-session-model (drover-find 'claude-code "p1")) "Opus 5.5"))
      (should-not (drover-filter-trees (drover-tree (drover-sessions)) '(:provider (:exclude "Anthropic"))))
      (should (= (length (drover-tree-sessions (drover-filter-trees (drover-tree (drover-sessions))
                                                                    '(:provider (:include "Anthropic")))))
                 3)))))

(ert-deftest drover-claude-code-transcripts-test-gone ()
  "A transcript deleted leaves the list, its backend told."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude "g1" project)))
      (drover-fixture-claude "g2" project)
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-claude-code-transcripts-test-ids) '("g1" "g2")))
      (delete-file file)
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-claude-code-transcripts-test-ids) '("g2")))
      (should-not (drover-claude-code-transcripts--file "g1")))))

(ert-deftest drover-claude-code-transcripts-test-kept-between-sessions ()
  "What was read is kept, and a new Emacs reads only the transcripts that changed."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude "k1" project :ai-title "Kept")))
      (drover-fixture-claude "k2" project)
      (drover-claude-code-transcripts-test-scan)
      (drover-transcript-save index t)
      (should (file-exists-p (drover-transcript-cache-file index)))
      ;; A new Emacs: nothing read but the kept file, until a look.
      (let ((drover-claude-code-transcripts--index (drover-claude-code-transcripts--make-index)))
        (drover-transcript-load drover-claude-code-transcripts--index)
        (should (equal (plist-get (drover-transcript-lookup drover-claude-code-transcripts--index file) :ai-title)
                       "Kept"))
        ;; Its conversations are found, and open from their lines.
        (drover-index-refresh)
        (should (equal (drover-claude-code-transcripts-test-ids) '("k1" "k2")))
        (should (equal (drover-session-title (drover-find 'claude-code "k1")) "Kept"))
        (should (equal (drover-claude-code-transcripts-test-at-point '("k1" "k2")) '("k1" "k2")))
        (drover-fixture-claude-append file (drover-fixture-claude-meta "k1" "ai-title" :aiTitle "Changed"))
        ;; Short, it is read whole again, the other not at all.
        (let ((read (car (drover-claude-code-transcripts-test-counting-reads
                           (drover-claude-code-transcripts-test-scan)))))
          (should (= read (file-attribute-size (file-attributes file)))))
        (should (equal (drover-claude-code-transcripts-test-ids) '("k1" "k2")))
        (should (equal (drover-session-title (drover-find 'claude-code "k1")) "Changed"))
        ;; The other, not read again, is still found, and stays listed as it changes.
        (should (drover-find 'claude-code "k2"))
        (drover-backend-changed 'claude-code "k2")
        (drover-changed-now)
        (should (equal (drover-claude-code-transcripts-test-ids) '("k1" "k2")))
        (should (equal (drover-claude-code-transcripts-test-at-point '("k1" "k2")) '("k1" "k2"))))
      ;; A kept file that does not read is ignored, once said.
      (drover-test-write (drover-transcript-cache-file index) "(:version 1 :files (garbage")
      (let ((index (drover-claude-code-transcripts--make-index))
            (warnings nil))
        (cl-letf (((symbol-function 'drover-warn)
                   (lambda (format &rest args) (push (apply #'format-message format args) warnings))))
          (drover-transcript-load index))
        (should (= (length warnings) 1))
        (should (zerop (hash-table-count (drover-transcript-index-entries index))))))))

(ert-deftest drover-claude-code-transcripts-test-check-first ()
  "A transcript a backend looks at is read before the others, once it changed."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude "f1" project)))
      (drover-claude-code-transcripts-test-scan)
      (should-not (drover-transcript-check index file))
      (drover-fixture-claude-append file (drover-fixture-claude-meta "f1" "custom-title" :customTitle "Now"))
      (should (drover-transcript-check index file))
      (should (equal (drover-transcript-index-queue index) (list file)))
      ;; The next slice reads it.
      (setf (drover-transcript-index-active index) t)
      (unwind-protect
          (drover-transcript--work index)
        (setf (drover-transcript-index-active index) nil)
        (when (timerp (drover-transcript-index-timer index))
          (cancel-timer (drover-transcript-index-timer index))))
      (should (equal (plist-get (drover-transcript-lookup index file) :custom-title) "Now")))))

(ert-deftest drover-claude-code-transcripts-test-history-days ()
  "With an age set, conversations idle longer are older sessions, listed on demand."
  (drover-claude-code-transcripts-test-with
    (let ((project (expand-file-name "work/" home))
          (now 1790864000.0))
      (drover-fixture-claude "old" project :start (- now (* 20 86400)))
      (drover-fixture-claude "new" project :start (- now 3600))
      (cl-letf* ((float-time (symbol-function 'float-time))
                 ((symbol-function 'float-time) (lambda (&optional time) (if time (funcall float-time time) now))))
        (drover-claude-code-transcripts-test-scan)
        (should (equal (drover-claude-code-transcripts-test-ids) '("new" "old")))
        (let ((drover-claude-code-history-days 7))
          (drover-index-refresh)
          (should (equal (drover-claude-code-transcripts-test-ids) '("new")))
          (should-not (drover-find 'claude-code "old"))
          (drover-set-show-history t)
          (unwind-protect
              (should (equal (sort (mapcar #'drover-session-id (drover-known-sessions)) #'string<)
                             '("new" "old")))
            (drover-set-show-history nil)))))))

;;;; Live front ends win

(defun drover-claude-code-transcripts-test-terminal (id)
  "Return a session of the front end `term' following conversation ID."
  (drover-session-create :backend 'term :id (concat "terminal-" id) :title (concat "Terminal " id)
                         :status 'working :engine 'claude-code :engine-id id))

(ert-deftest drover-claude-code-transcripts-test-front-end-wins ()
  "A conversation a front end follows is its session, listed once; closed, it is the transcript's."
  (drover-claude-code-transcripts-test-with
    (let ((project (expand-file-name "work/" home))
          (terminals nil))
      (drover-fixture-claude "x1" project :ai-title "Closed conversation")
      (drover-fixture-claude "x2" project)
      (drover-test-register-simple 'term (lambda () terminals)
                                   :session (lambda (id)
                                              (seq-find (lambda (session) (equal (drover-session-id session) id))
                                                        terminals)))
      (drover-claude-code-transcripts-test-scan)
      (drover-index)
      (should (equal (mapcar #'drover-session-key (drover-index-sessions))
                     '((claude-code . "x1") (claude-code . "x2"))))
      ;; A terminal resumes x1: its session stands for the conversation,
      ;; followed session by session, not drawn anew.
      (setq terminals (list (drover-claude-code-transcripts-test-terminal "x1")))
      (let ((changed nil))
        (add-hook 'drover-changed-hook (lambda () (setq changed drover-changed-sessions)))
        (drover-backend-changed 'term "terminal-x1")
        (drover-changed-now)
        (should (listp changed))
        (should (member '(claude-code . "x1") changed))
        (should (member '(term . "terminal-x1") changed))
        (should (drover-index-incremental-p))
        (should (equal (sort (mapcar #'drover-session-key (drover-index-sessions))
                             (lambda (a b) (string< (format "%s" a) (format "%s" b))))
                       '((claude-code . "x2") (term . "terminal-x1"))))
        (should (equal (sort (mapcar #'drover-session-key (drover-sessions))
                             (lambda (a b) (string< (format "%s" a) (format "%s" b))))
                       '((claude-code . "x2") (term . "terminal-x1"))))
        ;; The transcript changing as the terminal writes it changes nothing listed.
        (drover-backend-changed 'claude-code "x1")
        (drover-changed-now)
        (should-not (drover-index-session '(claude-code . "x1")))
        ;; Closed, the conversation is the transcript's again, idle.
        (setq terminals nil)
        (drover-backend-changed 'term "terminal-x1")
        (drover-changed-now)
        (should (listp changed))
        (should (member '(claude-code . "x1") changed))
        (should (eq (drover-session-status (drover-index-session '(claude-code . "x1"))) 'idle))
        ;; A relisting agrees.
        (drover-index-refresh)
        (should (equal (mapcar #'drover-session-key (drover-index-sessions))
                       '((claude-code . "x2") (claude-code . "x1"))))))))

;;;; Opening

(ert-deftest drover-claude-code-transcripts-test-front-end-reopens ()
  "A front end reopening a conversation shows it as old as its newest message.
Its own session began as of now, but the conversation began and was
last active when its transcript tells, until a turn of the front end;
the conversation's new messages, read as they are recorded, move it, the
front end's session taken again."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (start 1790000000.0)
           (opened (+ start (* 14 86400)))
           (file (drover-fixture-claude "y1" project :start start))
           (open nil)
           (activity nil))
      (drover-fixture-claude "y2" project :start (+ start 86400))
      (cl-flet ((terminal ()
                  (let ((times (drover-followed-times 'claude-code "y1" opened activity)))
                    (drover-session-create :backend 'term :id "terminal-y1" :title "Terminal y1"
                                           :status 'idle :engine 'claude-code :engine-id "y1"
                                           :created (car times) :updated (cdr times))))
                (order () (mapcar #'drover-session-id (drover-sort (drover-index-sessions)))))
        (drover-test-register-simple 'term (lambda () (and open (list (terminal))))
                                     :session (lambda (id) (and open (equal id "terminal-y1") (terminal))))
        (drover-claude-code-transcripts-test-scan)
        (drover-index)
        (setq open t)
        (drover-backend-changed 'term "terminal-y1")
        (drover-changed-now)
        (let ((session (drover-index-session '(term . "terminal-y1"))))
          (should (eql (drover-session-created session) start))
          (should (eql (drover-session-updated session) (+ start 2)))
          (should (eql (drover--sort-time session) (+ start 2))))
        (should (equal (order) '("y2" "terminal-y1")))
        ;; What the CLI appends as it resumes changes nothing.
        (apply #'drover-fixture-claude-append file (drover-fixture-claude-reopened "y1" project opened))
        (set-file-times file (seconds-to-time opened))
        (drover-claude-code-transcripts-test-scan)
        (should (eql (drover-session-updated (drover-index-session '(term . "terminal-y1"))) (+ start 2)))
        (should (equal (order) '("y2" "terminal-y1")))
        ;; A new exchange, recorded, moves it, the front end saying nothing.
        (drover-fixture-claude-append file
                                      (drover-fixture-claude-user "y1" project (+ opened 60) "Go on")
                                      (drover-fixture-claude-assistant "y1" project (+ opened 61) "Done."))
        (drover-claude-code-transcripts-test-scan)
        (let ((session (drover-index-session '(term . "terminal-y1"))))
          (should (eql (drover-session-updated session) (+ opened 61)))
          (should (eql (drover--sort-time session) (+ opened 61))))
        (should (equal (order) '("terminal-y1" "y2")))
        ;; The front end's turn, before its transcript tells it.
        (setq activity (+ opened 300))
        (drover-backend-changed 'term "terminal-y1")
        (drover-changed-now)
        (should (eql (drover-session-updated (drover-index-session '(term . "terminal-y1"))) (+ opened 300)))
        ;; A relisting agrees.
        (drover-index-refresh)
        (should (eql (drover-session-updated (drover-index-session '(term . "terminal-y1"))) (+ opened 300)))))))

(ert-deftest drover-claude-code-transcripts-test-open-resumes ()
  "Opening a closed conversation resumes it, in the front end it ran in first."
  (drover-claude-code-transcripts-test-with
    (let ((project (expand-file-name "work/" home))
          (resumed nil))
      (drover-fixture-claude "o1" project)
      (drover-fixture-claude "o2" project :entrypoint "sdk-ts")
      (drover-claude-code-transcripts-test-scan)
      (should-error (drover-open (drover-find 'claude-code "o1")) :type 'user-error)
      (drover-register-resumer 'claude-code 'claude-code-ide
                               (lambda (id directory) (push (list 'ide id directory) resumed)))
      (drover-register-resumer 'claude-code 'agent-shell
                               (lambda (id directory) (push (list 'shell id directory) resumed)))
      (drover-open (drover-find 'claude-code "o1"))
      (drover-open (drover-find 'claude-code "o2"))
      (should (equal (reverse resumed) `((ide "o1" ,project) (shell "o2" ,project))))
      ;; The user's preference wins.
      (setq resumed nil)
      (let ((drover-resume-front-ends '((claude-code agent-shell))))
        (drover-open (drover-find 'claude-code "o1")))
      (should (equal resumed `((shell "o1" ,project))))
      ;; A directory gone cannot be resumed in.
      (delete-directory project t)
      (should-error (drover-open (drover-find 'claude-code "o1")) :type 'user-error))))

(ert-deftest drover-claude-code-transcripts-test-open-followed ()
  "A conversation a front end follows already opens there rather than anew."
  (drover-claude-code-transcripts-test-with
    (let ((project (expand-file-name "work/" home))
          (terminal (drover-claude-code-transcripts-test-terminal "f1"))
          (opened nil))
      (drover-fixture-claude "f1" project)
      (drover-claude-code-transcripts-test-scan)
      (let ((record (drover-find 'claude-code "f1")))
        (drover-test-register-simple 'term (list terminal)
                                     :open (lambda (session _) (push (drover-session-id session) opened)))
        (drover-register-resumer 'claude-code 'claude-code-ide (lambda (&rest _) (ert-fail "Resumed")))
        (drover-open record)
        (should (equal opened '("terminal-f1")))))))

(ert-deftest drover-claude-code-transcripts-test-recap-and-preview ()
  "The recap and preview of a closed conversation come from its transcript."
  (drover-claude-code-transcripts-test-with
    (let ((project (expand-file-name "work/" home))
          (recap nil)
          (preview nil))
      (drover-fixture-claude "r1" project :prompt "Explain the cache" :reply "It keeps an hour.")
      (drover-claude-code-transcripts-test-scan)
      (let ((session (drover-find 'claude-code "r1")))
        (drover-recap session (lambda (value) (setq recap value)))
        (drover-preview session (lambda (value) (setq preview value)))
        (should (equal (plist-get recap :prompt) "Explain the cache"))
        (should (equal (plist-get recap :reply) "It keeps an hour."))
        (should (equal preview "It keeps an hour."))))))

;;;; Archiving and deleting

(ert-deftest drover-claude-code-transcripts-test-archive-and-restore ()
  "A closed conversation is archived by drover, and restored, listed again."
  (drover-claude-code-transcripts-test-with
    (drover-test-with-state
      (let ((project (expand-file-name "work/" home)))
        (drover-fixture-claude "z1" project :ai-title "Archive me")
        (drover-fixture-claude "z2" project)
        (drover-claude-code-transcripts-test-scan)
        (drover-index)
        (drover-archive (drover-find 'claude-code "z1"))
        (drover-changed-now)
        (should (equal (mapcar #'drover-session-id (drover-index-sessions)) '("z2")))
        (let ((drover-show-archived t))
          (let ((archived (drover-archived-sessions)))
            (should (equal (mapcar #'drover-session-key archived) '((claude-code . "z1"))))
            (should (drover-unarchivable-p (car archived)))
            (drover-unarchive (car archived))))
        (drover-changed-now)
        (should (equal (sort (mapcar #'drover-session-id (drover-index-sessions)) #'string<) '("z1" "z2")))
        (should-not (drover-session-archived-p (drover-find 'claude-code "z1")))))))

(ert-deftest drover-claude-code-transcripts-test-restore-terminal-gone ()
  "A terminal's conversation drover archived, its terminal gone, is restored from its transcript."
  (drover-claude-code-transcripts-test-with
    (drover-test-with-state
      (let ((project (expand-file-name "work/" home))
            (terminals nil))
        (drover-fixture-claude "w1" project :ai-title "Was in a terminal")
        (setq terminals (list (drover-claude-code-transcripts-test-terminal "w1")))
        (drover-test-register-simple 'term (lambda () terminals))
        (drover-claude-code-transcripts-test-scan)
        (drover-archive (drover-find 'term "terminal-w1"))
        (setq terminals nil)
        (drover-backend-changed 'term)
        (drover-changed-now)
        (let ((drover-show-archived t))
          (let ((archived (car (drover-archived-sessions))))
            ;; The transcript's record, which opens.
            (should (equal (drover-session-key archived) '(claude-code . "w1")))
            (should (drover-supports-p archived :open))
            (drover-unarchive archived)))
        (drover-changed-now)
        (should (equal (mapcar #'drover-session-key (drover-sessions)) '((claude-code . "w1"))))))))

(ert-deftest drover-claude-code-transcripts-test-archive-takes-subagents ()
  "A conversation drover archives through its terminal takes its subagents along.
They have no conversation of their own, and used to stay, at the top of
trees of their own.  They leave the sessions in use with it, stay out
as their transcripts grow, show under it among the archived sessions,
archived, and come back under it as it is restored."
  (drover-claude-code-transcripts-test-with
    (drover-test-with-state
      (let* ((project (expand-file-name "work/" home))
             (file (drover-fixture-claude "w1" project :subagents '(("agent-a1" "Explore the list" "Explore"))))
             (transcript (expand-file-name "w1/subagents/agent-a1.jsonl" (file-name-directory file)))
             (terminals (list (drover-claude-code-transcripts-test-terminal "w1"))))
        (drover-test-register-simple 'term (lambda () terminals)
                                     :session (lambda (id)
                                                (seq-find (lambda (session) (equal (drover-session-id session) id))
                                                          terminals)))
        (drover-claude-code-transcripts-test-scan)
        (drover-index)
        (should (equal (drover-index-parent '(claude-code . "w1/agent-a1")) '(term . "terminal-w1")))
        (drover-archive (drover-find 'term "terminal-w1"))
        (drover-changed-now)
        (should-not (drover-index-sessions))
        (should-not (drover-sessions))
        (drover-fixture-claude-append transcript (drover-fixture-claude-assistant "w1" project 1790000009.0
                                                                                  "Still looking" :sidechain t))
        (drover-claude-code-transcripts-test-scan)
        (should-not (drover-index-sessions))
        (let ((drover-show-archived t))
          (should (equal (drover-test-tree-shape (drover-tree (drover-archived-sessions)))
                         '(("terminal-w1" ("w1/agent-a1")))))
          (should (drover-session-archived (drover-find 'claude-code "w1/agent-a1"))))
        (drover-unarchive (drover-find 'term "terminal-w1"))
        (drover-changed-now)
        (should (equal (sort (mapcar #'drover-session-id (drover-index-sessions)) #'string<)
                       '("terminal-w1" "w1/agent-a1")))
        (should (equal (drover-index-parent '(claude-code . "w1/agent-a1")) '(term . "terminal-w1")))))))

(ert-deftest drover-claude-code-transcripts-test-delete ()
  "Deleting a closed conversation deletes its transcript and its directory."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude "00000000-0000-4000-8000-000000000001" project
                                        :subagents '(("agent-x" "Look around" "Explore"))))
           (directory (file-name-sans-extension file))
           (delete-by-moving-to-trash nil))
      (drover-claude-code-transcripts-test-scan)
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
        (drover-delete (drover-find 'claude-code "00000000-0000-4000-8000-000000000001")))
      (should-not (file-exists-p file))
      (should-not (file-exists-p directory))
      (drover-claude-code-transcripts-test-scan)
      (should-not (drover-sessions)))))

;;;; Sessions Claude Code runs elsewhere

(defconst drover-claude-code-transcripts-test-agents
  "[{\"id\":\"bg000001\",\"cwd\":\"/work\",\"kind\":\"background\",\"startedAt\":1781710972404,
     \"sessionId\":\"b1\",\"name\":\"Long job\",\"state\":\"blocked\"},
    {\"id\":\"it000002\",\"cwd\":\"/work\",\"kind\":\"interactive\",\"startedAt\":1781710972404,
     \"sessionId\":\"b2\",\"name\":\"In iTerm\",\"state\":\"working\"},
    {\"id\":\"bg000003\",\"cwd\":\"/work\",\"kind\":\"background\",\"startedAt\":1781710972404,
     \"sessionId\":\"b3\",\"name\":\"Finished\",\"state\":\"done\"}]"
  "The output of \"claude agents --json\", as Claude Code 2.1.316 prints it.")

(ert-deftest drover-claude-code-transcripts-test-agents ()
  "Sessions Claude Code runs elsewhere show as it says they stand."
  (drover-claude-code-transcripts-test-with
    (let ((project (expand-file-name "work/" home)))
      (dolist (id '("b1" "b2" "b3"))
        (drover-fixture-claude id project))
      (drover-claude-code-transcripts-test-scan)
      (drover-claude-code-transcripts--agents-listed
       (drover-claude-code-transcripts--parse-agents drover-claude-code-transcripts-test-agents))
      (drover-changed-now)
      (let ((b1 (drover-find 'claude-code "b1"))
            (b2 (drover-find 'claude-code "b2"))
            (b3 (drover-find 'claude-code "b3")))
        (should (eq (drover-session-status b1) 'waiting))
        (should (equal (drover-session-summary b1) "permit: waits in the background: claude attach bg000001"))
        (should (eq (drover-session-status b2) 'working))
        (should (equal (drover-session-detail b2) "working in another terminal"))
        ;; A turn running elsewhere is placed at its prompt, which the
        ;; events of its turn do not move; a wait at the newest message.
        (should (equal (drover-session-since b2) 1790000001.0))
        (should (equal (drover-session-since b1) 1790000002.0))
        (should (eq (drover-session-status b3) 'idle))
        ;; Running elsewhere, it is attached to there, not resumed here
        ;; nor deleted.
        (drover-register-resumer 'claude-code 'claude-code-ide (lambda (&rest _) (ert-fail "Resumed")))
        (let ((err (should-error (drover-open b1) :type 'user-error)))
          (should (string-match-p "claude attach bg000001" (cadr err))))
        (should-not (drover-supports-p b2 :delete))
        (should (drover-supports-p b3 :delete))))))

(defun drover-claude-code-transcripts-test-told (id project time origin text)
  "Return the record the CLI gives conversation ID in PROJECT at TIME, from ORIGIN.
A message of the user's side saying TEXT, ORIGIN a plist."
  (drover-fixture-line
   :parentUuid :null :isSidechain :false :type "user" :origin origin
   :message (list :role "user" :content text)
   :uuid (format "%s-n%d" id (truncate time)) :timestamp (drover-fixture-time time)
   :cwd project :sessionId id))

(ert-deftest drover-claude-code-transcripts-test-background-tasks ()
  "The transcript tells the work a conversation started in the background, until it ends.
A shell's call names it by its description, a subagent by its own; a
notification with a status, or a subagent's report handed back, ends
it, one without a status does not.  Work a process before the one now
running started is left out.  A session another terminal runs, busy,
whose turn ended with work left is done, the work its background."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (start 1790000100.0)
           (file (drover-fixture-claude "tasks" project)))
      (apply #'drover-fixture-claude-append file
             (append (list (drover-fixture-claude-user "tasks" project start "Serve and probe it"))
                     (drover-fixture-claude-launch
                      "tasks" project (+ start 1) "toolu_dev" :backgroundTaskId "bdev00001")
                     (list (drover-fixture-line
                            :parentUuid :null :isSidechain :false :type "user"
                            :message (list :role "user" :content (vector (list :tool_use_id "toolu_probe"
                                                                               :type "tool_result"
                                                                               :content "Async agent launched")))
                            :toolUseResult (list :status "async_launched" :agentId "aprobe00000000001"
                                                 :description "Probe the login")
                            :timestamp (drover-fixture-time (+ start 3)) :cwd project :sessionId "tasks")
                           (drover-fixture-claude-assistant "tasks" project (+ start 5) "Both run."))))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-claude-code-transcripts-background "tasks")
                     '("Start the dev server" "Probe the login")))
      (should (equal (drover-claude-code-transcripts-background "tasks" (+ start 2.5 10)) '("Probe the login")))
      (should-not (drover-claude-code-transcripts-background "tasks" (+ start 100)))
      ;; Another terminal runs it, busy as the subagent runs.
      (drover-claude-code-transcripts--agents-listed
       (drover-claude-code-transcripts--parse-agents
        (format "[{\"kind\":\"interactive\",\"sessionId\":\"tasks\",\"status\":\"busy\",\"startedAt\":%d}]"
                (truncate (* 1000 (- start 60))))))
      (drover-changed-now)
      (let ((session (drover-find 'claude-code "tasks")))
        (should (memq (drover-session-status session) '(done idle)))
        (should (equal (drover-session-background session) '("Start the dev server" "Probe the login")))
        (should (drover-session-busy-p session)))
      ;; Before the tail the index reads: requests the CLI records whole
      ;; follow, tens of kilobytes; the start is read all the same.
      (drover-fixture-claude-append file (drover-fixture-line :type "api-request-blob" :sessionId "tasks"
                                                              :blob (make-string 150000 ?x)))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-claude-code-transcripts-background "tasks")
                     '("Start the dev server" "Probe the login")))
      (clrhash drover-claude-code-transcripts--task-files)
      (should (equal (drover-claude-code-transcripts-background "tasks")
                     '("Start the dev server" "Probe the login")))
      ;; The subagent's end, and a shell's check-in, which tells none.
      (drover-fixture-claude-append
       file
       (drover-claude-code-transcripts-test-told
        "tasks" project (+ start 50) '(:kind "task-notification")
        "<task-notification>\n<task-id>aprobe00000000001</task-id>\n<status>completed</status>\n<result>Found <task-id>bdev00001</task-id></result>\n</task-notification>")
       (drover-claude-code-transcripts-test-told
        "tasks" project (+ start 51) '(:kind "task-notification")
        "<task-notification>\n<task-id>bdev00001</task-id>\n<summary>still running</summary>\n</task-notification>")
       (drover-fixture-claude-assistant "tasks" project (+ start 55) "The probe is done."))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-claude-code-transcripts-background "tasks") '("Start the dev server")))
      ;; Busy in a turn the transcript tells running: it works.
      (drover-fixture-claude-append file (drover-fixture-claude-user "tasks" project (+ start 60) "Again"))
      (drover-claude-code-transcripts-test-scan)
      (drover-changed-now)
      (should (eq (drover-session-status (drover-find 'claude-code "tasks")) 'working))
      ;; A report handed back ends the work too.
      (drover-fixture-claude-append
       file
       (drover-claude-code-transcripts-test-told
        "tasks" project (+ start 70) '(:kind "peer" :handback t :senderTaskId "bdev00001") "done")
       (drover-fixture-claude-assistant "tasks" project (+ start 75) "All done."))
      (drover-claude-code-transcripts-test-scan)
      (should-not (drover-claude-code-transcripts-background "tasks")))))

(ert-deftest drover-claude-code-transcripts-test-ended-tasks ()
  "The notifications of a text tell the tasks ended, each it names, however long its report."
  (cl-flet ((ended (&rest texts) (sort (drover-claude-code-transcripts--ended-tasks (apply #'concat texts)))))
    (should (equal (ended "<task-notification>\n<task-id>a1</task-id>\n<status>completed</status>\n<result>"
                          (make-string 1000000 ?x) "<task-id>b0</task-id></result>\n</task-notification>\n"
                          "<task-notification><task-id> a2 </task-id><task-id>a3</task-id><status>stopped</status></task-notification>")
                   '("a1" "a2" "a3")))
    (should-not (ended "<task-notification><task-id>a1</task-id><summary>still running</summary></task-notification>"))
    (should-not (ended "<task-notification><task-id>a1</task-id><status>completed</status>"))
    (should-not (ended ""))))

(defun drover-claude-code-transcripts-test-queued (operation time text)
  "Return the record of OPERATION on the CLI's queue at TIME, of a notification TEXT."
  (drover-fixture-line :type "queue-operation" :operation operation :timestamp (drover-fixture-time time)
                       :sessionId "tasks" :content text))

(ert-deftest drover-claude-code-transcripts-test-background-ends-mid-turn ()
  "Work ending while a turn runs, or stopped by the agent, runs no more.
The CLI queues the notification of its end, then gives it to the turn as
an attachment: no message of the user's side tells it, nor does one tell
a task the agent stopped."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (start 1790000100.0)
           (file (drover-fixture-claude "tasks" project)))
      (cl-flet ((result (time value)
                  (drover-fixture-line
                   :parentUuid :null :isSidechain :false :type "user"
                   :message (list :role "user" :content (vector (list :tool_use_id "toolu_other" :type "tool_result"
                                                                      :content "ok")))
                   :toolUseResult value :timestamp (drover-fixture-time time) :cwd project :sessionId "tasks"))
                (running () (length (drover-claude-code-transcripts-background "tasks"))))
        (apply #'drover-fixture-claude-append file
               (drover-fixture-claude-user "tasks" project start "Clean the registry")
               (seq-mapcat (lambda (n)
                             (drover-fixture-claude-launch "tasks" project (+ start n) (format "toolu_%d" n)
                                                           :backgroundTaskId (format "btask000%d" n)
                                                           :timedOutAfterMs 120000))
                           '(1 2 3 4)))
        (drover-claude-code-transcripts-test-scan)
        (should (= (running) 4))
        ;; Asked about, a task that runs on; so does one a report quotes.
        (drover-fixture-claude-append
         file
         (result (+ start 10) '(:retrieval_status "timeout" :task (:task_id "btask0001" :status "running")))
         (drover-claude-code-transcripts-test-queued
          "enqueue" (+ start 11) "Why <task-notification><task-id>btask0001</task-id><status>completed</status></task-notification>?"))
        (should (= (running) 4))
        (let ((text "<task-notification>\n<task-id>btask0001</task-id>\n<tool-use-id>toolu_1</tool-use-id>\n<status>completed</status>\n<summary>Background command completed (exit code 0)</summary>\n</task-notification>"))
          (drover-fixture-claude-append
           file
           (drover-claude-code-transcripts-test-queued "enqueue" (+ start 20) text)
           (drover-claude-code-transcripts-test-queued "remove" (+ start 21) text)
           (drover-fixture-line :type "attachment" :isSidechain :false
                                :attachment (list :type "queued_command" :prompt text :commandMode "task-notification")
                                :timestamp (drover-fixture-time (+ start 21)) :sessionId "tasks")))
        (should (= (running) 3))
        ;; Stopped by the agent.
        (drover-fixture-claude-append
         file
         (result (+ start 30) '(:message "Successfully stopped task: btask0002 (npm run dev)" :task_id "btask0002"
                                         :task_type "local_bash" :command "npm run dev")))
        (should (= (running) 2))
        ;; Gone with a process before, several told at once.
        (drover-fixture-claude-append
         file
         (drover-claude-code-transcripts-test-queued
          "enqueue" (+ start 40)
          "<task-notification>\n<task-id>btask0003</task-id>\n<task-id>btask0004</task-id>\n<task-id>__orphan_summary__:shell</task-id>\n<status>stopped</status>\n<summary>2 tasks have no completion record.</summary>\n</task-notification>"))
        (should (= (running) 0))
        ;; Ending as it moves to the background: queued before its start is told.
        (let ((text "<task-notification>\n<task-id>btask0005</task-id>\n<status>completed</status>\n</task-notification>")
              (launch (drover-fixture-claude-launch "tasks" project (+ start 50) "toolu_5"
                                                    :backgroundTaskId "btask0005" :timedOutAfterMs 120000)))
          (drover-fixture-claude-append
           file (car launch) (drover-claude-code-transcripts-test-queued "enqueue" (+ start 51) text) (cadr launch)
           (drover-claude-code-transcripts-test-queued "remove" (+ start 52) text)))
        (should (= (running) 0))))))

(ert-deftest drover-claude-code-transcripts-test-background-named-late ()
  "A command moved to the background as its timeout passed keeps its call's name.
Its call was read minutes before the result telling the move, behind the
requests the CLI records whole."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (start 1790000100.0)
           (file (drover-fixture-claude "tasks" project))
           (records (drover-fixture-claude-launch "tasks" project (+ start 1) "toolu_dev"
                                                  :backgroundTaskId "bdev00001" :timedOutAfterMs 120000)))
      (drover-fixture-claude-append file (drover-fixture-claude-user "tasks" project start "Serve it")
                                    (car records))
      (drover-claude-code-transcripts-test-scan)
      (should-not (drover-claude-code-transcripts-background "tasks"))
      (drover-fixture-claude-append
       file
       (drover-fixture-line :type "api-request-blob" :sessionId "tasks" :blob (make-string 150000 ?x)))
      (should-not (drover-claude-code-transcripts-background "tasks"))
      (drover-fixture-claude-append file (cadr records))
      (should (equal (drover-claude-code-transcripts-background "tasks") '("Start the dev server"))))))

(ert-deftest drover-claude-code-transcripts-test-retry-and-wait-kind ()
  "A turn the CLI retries a request of retries, as its transcript tells, until it goes on.
A session waiting in another terminal asks what its live record tells,
a permission or a question, as the CLI sorts its waits."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (start 1790000100.0)
           (file (drover-fixture-claude "retry" project))
           (records nil))
      (drover-fixture-claude "asks" project)
      (drover-fixture-claude-append
       file
       (drover-fixture-claude-user "retry" project start "Go on")
       (drover-fixture-line :type "system" :subtype "api_error" :level "error" :isSidechain :false
                            :error (list :message "429 rate" :formatted "429 Rate limited" :status 429)
                            :retryInMs 60000 :retryAttempt 2 :maxRetries 10
                            :timestamp (drover-fixture-time (+ start 5)) :sessionId "retry"))
      (drover-claude-code-transcripts-test-scan)
      (cl-letf (((symbol-function 'drover-claude-code-pid-session)
                 (lambda (pid) (alist-get pid records))))
        (setq records '((4242 (waitingFor . "input needed")) (4343 (waitingFor . "permission prompt"))))
        (drover-claude-code-transcripts--agents-listed
         (drover-claude-code-transcripts--parse-agents
          "[{\"kind\":\"interactive\",\"sessionId\":\"retry\",\"status\":\"busy\",\"pid\":4141,\"id\":\"r1\"},
            {\"kind\":\"interactive\",\"sessionId\":\"asks\",\"status\":\"waiting\",\"pid\":4242,\"id\":\"a1\"}]"))
        (drover-changed-now)
        (let ((session (drover-find 'claude-code "retry")))
          (should (eq (drover-session-status session) 'retrying))
          (should (equal (drover-session-detail session)
                         (format "retry 2 at %s: 429 Rate limited"
                                 (format-time-string "%H:%M" (+ start 65))))))
        (let ((session (drover-find 'claude-code "asks")))
          (should (eq (drover-session-status session) 'waiting))
          (should (equal (drover-session-requests session)
                         '((:kind question :summary "input needed in another terminal: claude attach a1")))))
        ;; The retry went: a reply came after it.
        (drover-fixture-claude-append file (drover-fixture-claude-assistant "retry" project (+ start 70) "Done."))
        (drover-claude-code-transcripts-test-scan)
        (drover-changed-now)
        (should (eq (drover-session-status (drover-find 'claude-code "retry")) 'working))))))

(ert-deftest drover-claude-code-transcripts-test-first-prompt ()
  "A conversation's first prompt is what started it, not its last."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude "first" project :prompt "Work on [[id:T1][Fix]]")))
      (drover-fixture-claude-append file (drover-fixture-claude-user "first" project 1790000500.0
                                                                     "Then [[id:T2][Other]]"))
      (drover-claude-code-transcripts-test-scan)
      (let ((session (drover-find 'claude-code "first")))
        (should (equal (drover-session-first-prompt session) "Work on [[id:T1][Fix]]"))))))

(ert-deftest drover-claude-code-transcripts-test-interactive-agent-status ()
  "Interactive sessions report status; a shell left running ends the turn, its work told."
  (drover-claude-code-transcripts-test-with
    (let ((project (expand-file-name "work/" home)))
      (dolist (id '("busy" "shell" "waiting" "idle" "legacy"))
        (drover-fixture-claude id project))
      (drover-claude-code-transcripts-test-scan)
      (drover-claude-code-transcripts--agents-listed
       (drover-claude-code-transcripts--parse-agents
        "[{\"kind\":\"interactive\",\"sessionId\":\"busy\",\"status\":\"busy\"},
          {\"kind\":\"interactive\",\"sessionId\":\"shell\",\"status\":\"shell\"},
          {\"kind\":\"interactive\",\"sessionId\":\"waiting\",\"status\":\"waiting\"},
          {\"kind\":\"interactive\",\"sessionId\":\"idle\",\"status\":\"idle\"},
          {\"kind\":\"background\",\"sessionId\":\"legacy\",\"state\":\"working\"}]"))
      (drover-changed-now)
      (dolist (id '("busy" "legacy"))
        (should (eq (drover-session-status (drover-find 'claude-code id)) 'working))
        (should-not (drover-session-background (drover-find 'claude-code id))))
      ;; The CLI tells a shell only once no turn runs: its turn ended, seen.
      (let ((shell (drover-find 'claude-code "shell")))
        (should (eq (drover-session-status shell) 'idle))
        (should (equal (drover-session-background shell) '("background shell")))
        (should (equal (drover-session-detail shell) "Waiting for a task in the background: background shell"))
        (should (drover-session-busy-p shell)))
      (should (eq (drover-session-status (drover-find 'claude-code "waiting")) 'waiting))
      (should (eq (drover-session-status (drover-find 'claude-code "idle")) 'idle)))))

(ert-deftest drover-claude-code-transcripts-test-agents-command ()
  "\"claude agents --json\" runs without waiting, while a list shows, and its answer is followed."
  (drover-claude-code-transcripts-test-with
    (let* ((drover-claude-code-program
            (drover-test-program (expand-file-name "claude" home)
                                 (concat "[ \"$1 $2\" = \"agents --json\" ] || exit 2\ncat <<'EOF'\n"
                                         drover-claude-code-transcripts-test-agents "\nEOF\n")))
           (drover-claude-code-agents-interval 30)
           (drover-claude-code-transcripts--agents-time 0)
           (drover-claude-code-transcripts--agents-job nil))
      ;; No list shows: nothing runs.
      (drover-claude-code-transcripts--ask-agents)
      (should-not drover-claude-code-transcripts--agents-job)
      (cl-letf (((symbol-function 'drover-claude-code-transcripts--list-shown-p) (lambda () t)))
        (drover-claude-code-transcripts--ask-agents)
        (should (drover-command-live-p drover-claude-code-transcripts--agents-job))
        ;; One at a time.
        (let ((job drover-claude-code-transcripts--agents-job))
          (drover-claude-code-transcripts--ask-agents)
          (should (eq job drover-claude-code-transcripts--agents-job))
          (should (drover-test-wait-commands)))
        (should (equal (plist-get (gethash "b1" drover-claude-code-transcripts--agents) :short) "bg000001"))
        ;; Not again before the interval.
        (drover-claude-code-transcripts--ask-agents)
        (should-not (drover-command-live-p drover-claude-code-transcripts--agents-job))))))

(ert-deftest drover-claude-code-transcripts-test-agents-slow ()
  "A slow \"claude agents\" never makes Emacs wait, nor piles up; its answer updates sessions.
Not even where starting a process takes a second, as on a managed Mac,
the runner starting commands; without one, as on Windows, Emacs waits
for each start (see `drover-command-shell')."
  (drover-claude-code-transcripts-test-with
    (let* ((count (expand-file-name "runs" home))
           (drover-claude-code-program
            (drover-test-program (expand-file-name "bin/claude" home)
                                 (format "echo run >> %s\nsleep 2\ncat <<'EOF'\n%s\nEOF\n"
                                         (shell-quote-argument count)
                                         drover-claude-code-transcripts-test-agents)))
           (drover-claude-code-agents-interval 0)
           (drover-claude-code-transcripts--agents-time 0)
           (drover-claude-code-transcripts--agents-job nil))
      (drover-fixture-claude "b1" (expand-file-name "work/" home))
      (drover-claude-code-transcripts-test-scan)
      (should (eq (drover-session-status (drover-find 'claude-code "b1")) 'idle))
      (cl-letf (((symbol-function 'drover-claude-code-transcripts--list-shown-p) (lambda () t)))
        (cl-flet ((ask ()
                    (drover-claude-code-transcripts--ask-agents)
                    ;; Asked again and again while it runs: still one run.
                    (dotimes (_ 5) (drover-claude-code-transcripts--ask-agents))
                    (should (drover-command-live-p drover-claude-code-transcripts--agents-job))
                    (let ((deadline (+ (float-time) 1)))
                      (while (< (float-time) deadline)
                        (drover-claude-code-transcripts--ask-agents)
                        (accept-process-output nil 0.01)))
                    (should (drover-command-live-p drover-claude-code-transcripts--agents-job))
                    (should (drover-test-wait-commands))))
          (if (not (and drover-command-shell (file-executable-p drover-command-shell)))
              (ask)
            (drover-test-with-slow-starts
              ;; The runner's start takes its second, untimed.
              (drover-command-run "warming" (list "/bin/echo") #'ignore)
              (should (drover-test-wait-commands))
              ;; The time Emacs ran in a gap: a busy machine keeps it waiting.
              (should (< (drover-test-lag #'ask t) 0.05)))))
        (should (equal (with-temp-buffer (insert-file-contents count) (buffer-string)) "run\n"))
        (drover-changed-now)
        (should (eq (drover-session-status (drover-find 'claude-code "b1")) 'waiting))))))

;;;; Encoding directories

(ert-deftest drover-claude-code-transcripts-test-encode-windows ()
  "Directories encode as the CLI encodes them, Windows ones as Node reports them."
  ;; The drive's letter as Emacs writes it, then as a terminal does.
  (should (equal (drover-claude-code-native-directories "C:/Users/val/my.proj/")
                 '("c:\\Users\\val\\my.proj" "C:\\Users\\val\\my.proj")))
  (should (equal (drover-claude-code-native-directory "C:/Users/val/my.proj/") "c:\\Users\\val\\my.proj"))
  (should (equal (drover-claude-code-native-directories "/home/val/proj/") '("/home/val/proj")))
  (should (equal (drover-claude-code--encode (drover-claude-code-native-directory "c:/Users/val/my.proj"))
                 "c--Users-val-my-proj"))
  (should (equal (drover-claude-code--encode "/Users/val/.emacs.d") "-Users-val--emacs-d"))
  ;; A character beyond the Basic Multilingual Plane is two UTF-16 units.
  (should (equal (drover-claude-code--encode "/tmp/a😀b") "-tmp-a--b"))
  (should (equal (drover-claude-code--encode "/tmp/é") "-tmp--"))
  ;; Past 200 characters, cut and hashed as JavaScript hashes strings.
  (let ((long (concat "/" (make-string 250 ?a))))
    (should (equal (drover-claude-code--hash long) "feo44x"))
    (should (equal (drover-claude-code--encode long)
                   (concat "-" (make-string 199 ?a) "-feo44x"))))
  (should (equal (drover-claude-code--hash "") "0"))
  (should (equal (drover-claude-code--hash "C:\\Users\\val") "686f3c"))
  ;; Past 200 characters the two spellings of a drive hash apart.
  (let ((names (mapcar #'drover-claude-code--encode
                       (drover-claude-code-native-directories (concat "c:/" (make-string 250 ?a))))))
    (should (equal (mapcar (lambda (name) (substring name 0 201)) names)
                   (list (concat "c--" (make-string 197 ?a) "-") (concat "C--" (make-string 197 ?a) "-"))))
    (should-not (string-equal-ignore-case (car names) (cadr names)))))

(ert-deftest drover-claude-code-transcripts-test-drive-spellings ()
  "A session's transcript is found in the bucket of whichever spelling of its drive started the CLI."
  (when (eq system-type 'windows-nt)
    ;; Short, a directory's two spellings are one bucket to Windows.
    (should (equal (drover-claude-code-encode-directories "C:/work/short/") '("c--work-short")))
    (should (= (length (drover-claude-code-encode-directories (concat "c:/" (make-string 210 ?p) "/"))) 2)))
  ;; Long, they are two, under which Emacs cannot open a transcript on
  ;; Windows, past MAX_PATH: two short names stand for them.
  (drover-test-with-homes
    (let ((project (file-name-as-directory (file-truename (expand-file-name "project" home))))
          (projects (drover-claude-code-projects-directory)))
      (make-directory project t)
      (cl-letf (((symbol-function 'drover-claude-code-encode-directories)
                 (lambda (directory)
                   (should (equal directory project))
                   '("from-emacs" "from-terminal"))))
        (let ((emacs (expand-file-name "from-emacs" projects))
              (terminal (expand-file-name "from-terminal" projects)))
          (should (equal (drover-claude-code-buckets project) (list emacs terminal)))
          (should-not (drover-claude-code-newest-session-id project))
          ;; Emacs's spelling first, where a new transcript goes.
          (should (equal (drover-claude-code-transcript "id-a" project) (expand-file-name "id-a.jsonl" emacs)))
          ;; A session a terminal started, in the other bucket.
          (drover-test-write (expand-file-name "id-t.jsonl" terminal) "{}\n")
          (should (equal (drover-claude-code-transcript "id-t" project) (expand-file-name "id-t.jsonl" terminal)))
          (should (equal (drover-claude-code-newest-session-id project) "id-t"))
          (drover-test-write (expand-file-name "id-e.jsonl" emacs) "{}\n")
          (set-file-times (expand-file-name "id-t.jsonl" terminal) (seconds-to-time 1000000))
          (should (equal (drover-claude-code-newest-session-id project) "id-e")))))))

;;;; Turns ended, context and cache

(defun drover-claude-code-transcripts-test-since (time)
  "Make TIME when drover first read Claude Code's transcripts.
Replies after it are unseen until seen."
  (puthash (list drover-claude-code-transcripts--name) (float time) (drover-transcript--seen-table)))

(defun drover-claude-code-transcripts-test-state (id)
  "Return (STATUS SINCE DETAIL) of conversation ID as listed."
  (let ((session (drover-find 'claude-code id)))
    (list (drover-session-status session) (drover-session-since session) (drover-session-detail session))))

(ert-deftest drover-claude-code-transcripts-test-turn-ended ()
  "A turn that ended in a reply the user did not see is done until seen, as OpenCode's.
One ending in an error of the API failed; one the user interrupted or
left with /exit, or a reply cut in the middle, is idle; seen, done or
failed idles, for good, until the next turn ends."
  (drover-claude-code-transcripts-test-with
    ;; Its replies dated ahead, as by a clock ahead of this one: seen as
    ;; they show, not as of now.
    (let* ((start (+ (ffloor (float-time)) 10000))
           (project (expand-file-name "work/" home))
           (file (drover-fixture-claude "d1" project :start start)))
      (drover-claude-code-transcripts-test-since (- start 100))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-claude-code-transcripts-test-state "d1") (list 'done (+ start 2) nil)))
      (should (drover-session-attention-p (drover-find 'claude-code "d1")))
      (should (drover-supports-p (drover-find 'claude-code "d1") :mark-seen))
      ;; Marked seen, it idles, and stays so for drover read anew.
      (drover-mark-seen (drover-find 'claude-code "d1"))
      (drover-changed-now)
      (should (equal (drover-claude-code-transcripts-test-state "d1") '(idle nil nil)))
      (drover-transcript-seen-save)
      (setq drover-transcript--seen nil)
      (should (equal (drover-claude-code-transcripts-test-state "d1") '(idle nil nil)))
      ;; The next turn ends: done again.
      (drover-fixture-claude-append file
                                    (drover-fixture-claude-user "d1" project (+ start 100) "Go on")
                                    (drover-fixture-claude-assistant "d1" project (+ start 101) "Done."))
      ;; Seen at a time of its own, before the CLI wrote it.
      (drover-transcript-mark-seen drover-claude-code-transcripts--name "d1" (+ start 50))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-claude-code-transcripts-test-state "d1") (list 'done (+ start 101) nil)))
      ;; A turn ending in an error of the API failed, its error told.
      (drover-fixture-claude-append file
                                    (drover-fixture-claude-user "d1" project (+ start 200) "Again")
                                    (drover-fixture-claude-api-error
                                     "d1" project (+ start 201) "API Error: 500 capture. This is a server-side issue."))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-claude-code-transcripts-test-state "d1")
                     (list 'failed (+ start 201) "API Error: 500 capture. This is a server-side issue.")))
      (should (equal (drover-session-summary (drover-find 'claude-code "d1"))
                     "API Error: 500 capture. This is a server-side issue."))
      ;; The reply after it ends the next turn: done, no error.
      (drover-fixture-claude-append file
                                    (drover-fixture-claude-user "d1" project (+ start 300) "Retry")
                                    (drover-fixture-claude-assistant "d1" project (+ start 301) "Now done."))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-claude-code-transcripts-test-state "d1") (list 'done (+ start 301) nil)))
      ;; Left with /exit: the user saw it.
      (apply #'drover-fixture-claude-append file (drover-fixture-claude-exit "d1" project (+ start 302)))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-claude-code-transcripts-test-state "d1") '(idle nil nil)))
      ;; Interrupted: the user was there.
      (drover-fixture-claude-append file
                                    (drover-fixture-claude-user "d1" project (+ start 400) "Once more")
                                    (drover-fixture-claude-assistant "d1" project (+ start 401) "Calling."
                                                                     :stop "tool_use")
                                    (drover-fixture-claude-user "d1" project (+ start 402)
                                                                "[Request interrupted by user for tool use]"))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-claude-code-transcripts-test-state "d1") '(idle nil nil)))
      ;; A turn cut in the middle, its terminal gone: nothing to see.
      (drover-fixture-claude-append file
                                    (drover-fixture-claude-user "d1" project (+ start 500) "Last")
                                    (drover-fixture-claude-assistant "d1" project (+ start 501) "Calling."
                                                                     :stop "tool_use")
                                    (drover-fixture-claude-tool-result "d1" project (+ start 502))
                                    (drover-fixture-claude-assistant "d1" project (+ start 503) "Writing"
                                                                     :stop nil))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-claude-code-transcripts-test-state "d1") '(idle nil nil)))
      ;; The same read whole, not appended to.
      (let ((data (drover-claude-code-transcripts--read file (file-attributes file) nil)))
        (should (eq (plist-get data :outcome) 'idle))
        (should (eql (plist-get data :ended) (+ start 503)))))))

(ert-deftest drover-claude-code-transcripts-test-batch-turns ()
  "A turn of \"claude -p\" or an SDK's program is idle: its reply went to the program.
Such conversations are listed only as `drover-show-program-sessions' says."
  (drover-claude-code-transcripts-test-with
    (drover-claude-code-transcripts-test-since 1789990000)
    (let ((project (expand-file-name "work/" home)))
      (drover-fixture-claude "p1" project :entrypoint "sdk-cli")
      (drover-fixture-claude "p2" project :entrypoint "sdk-py")
      (drover-fixture-claude "p3" project :entrypoint "sdk-ts")
      (drover-fixture-claude "p4" project :entrypoint "claude-desktop")
      (drover-claude-code-transcripts-test-scan)
      ;; A program's conversations are left out, as Codex's are.
      (should-not (drover-find 'claude-code "p1"))
      (should-not (drover-find 'claude-code "p2"))
      (let ((drover-show-program-sessions t))
        (drover-backend-changed 'claude-code)
        (drover-changed-now)
        (should (equal (mapcar (lambda (id) (drover-session-status (drover-find 'claude-code id)))
                               '("p1" "p2" "p3" "p4"))
                       '(idle idle done done)))))))

(ert-deftest drover-claude-code-transcripts-test-flood-guard ()
  "Replies before drover first read the transcripts count as seen.
So that a first look at hundreds of conversations asks the user to see
none: only a reply since, or a conversation coming since, is done.  When
that was is kept with what the user saw, bounded to the conversations
recorded."
  (drover-claude-code-transcripts-test-with
    (let ((project (expand-file-name "work/" home))
          (now (float-time)))
      (dotimes (i 30)
        (drover-fixture-claude (format "old%02d" i) project :start (- now 86400 (* 60 i))))
      (drover-claude-code-transcripts--start)
      (drover-transcript-stop index)
      (drover-claude-code-transcripts-test-scan)
      (let ((since (drover-transcript-seen-since drover-claude-code-transcripts--name)))
        (should (<= now since (float-time)))
        (should (seq-every-p (lambda (session) (eq (drover-session-status session) 'idle)) (drover-sessions)))
        (should-not (drover-attention-sessions))
        ;; A reply since is unseen.
        (drover-fixture-claude-append (drover-fixture-claude-file "old03" project)
                                      (drover-fixture-claude-user "old03" project (+ (ffloor since) 1) "Go on")
                                      (drover-fixture-claude-assistant "old03" project (+ (ffloor since) 2) "Done."))
        (drover-fixture-claude "new" project :start (+ (ffloor since) 10))
        (drover-claude-code-transcripts-test-scan)
        (should (equal (sort (mapcar #'drover-session-id (drover-attention-sessions)) #'string<)
                       '("new" "old03")))
        ;; Kept: the next Emacs reads the same time, and does not move it.
        (drover-transcript-seen-save)
        (setq drover-transcript--seen nil)
        (drover-claude-code-transcripts--start)
        (drover-transcript-stop index)
        (should (eql (drover-transcript-seen-since drover-claude-code-transcripts--name) since))
        (should (equal (drover-claude-code-transcripts-test-state "new") (list 'done (+ (ffloor since) 12) nil)))
        ;; Seen, then gone: forgotten after the next full look.
        (drover-mark-seen (drover-find 'claude-code "new"))
        (should (gethash (cons drover-claude-code-transcripts--name "new") (drover-transcript--seen-table)))
        (delete-file (drover-fixture-claude-file "new" project))
        (drover-claude-code-transcripts-test-scan)
        (should-not (gethash (cons drover-claude-code-transcripts--name "new") (drover-transcript--seen-table)))
        (should (gethash (list drover-claude-code-transcripts--name) (drover-transcript--seen-table)))
        ;; Its file holds one entry per conversation seen, and the time.
        (drover-mark-seen (drover-find 'claude-code "old03"))
        (drover-transcript-seen-save)
        (should (equal (drover-read-data (drover-transcript-seen-file) 1 :seen)
                       `((claude-code-transcripts nil ,since)
                         (claude-code-transcripts "old03"
                                                  ,(gethash (cons drover-claude-code-transcripts--name "old03")
                                                            (drover-transcript--seen-table))))))))))

(ert-deftest drover-claude-code-transcripts-test-seen-bounded ()
  "What the user saw is kept for `drover-transcript-seen-limit' conversations at most.
Those seen longest ago go; another Emacs's times are merged in."
  (drover-claude-code-transcripts-test-with
    (let ((drover-transcript-seen-limit 5))
      (drover-claude-code-transcripts-test-since 1000)
      (dotimes (i 8)
        (drover-transcript-mark-seen drover-claude-code-transcripts--name (format "c%d" i) (+ 2000 i)))
      (drover-transcript-seen-save)
      (should (equal (mapcar #'cadr (drover-read-data (drover-transcript-seen-file) 1 :seen))
                     '(nil "c3" "c4" "c5" "c6" "c7")))
      ;; Another Emacs saw c3 later, and c9.
      (drover-write-data (drover-transcript-seen-file) "test" 1 :seen
                         '((claude-code-transcripts nil 1000.0) (claude-code-transcripts "c3" 3000.0)
                           (claude-code-transcripts "c9" 2500.0)))
      (drover-transcript-mark-seen drover-claude-code-transcripts--name "c8" 2008)
      (drover-transcript-seen-save)
      (should (equal (drover-read-data (drover-transcript-seen-file) 1 :seen)
                     '((claude-code-transcripts nil 1000.0) (claude-code-transcripts "c3" 3000.0)
                       (claude-code-transcripts "c6" 2006.0) (claude-code-transcripts "c7" 2007.0)
                       (claude-code-transcripts "c8" 2008.0) (claude-code-transcripts "c9" 2500.0))))
      ;; A file that does not read is told once, and every reply counts as seen.
      (with-temp-file (drover-transcript-seen-file) (insert "(:version 1 :seen (oops"))
      (setq drover-transcript--seen nil
            drover-transcript--seen-warned nil)
      (let ((warnings nil))
        (cl-letf (((symbol-function 'drover-warn) (lambda (&rest args) (push args warnings))))
          (should (>= (drover-transcript-seen-since drover-claude-code-transcripts--name) (- (float-time) 5)))
          (drover-transcript-seen-time drover-claude-code-transcripts--name "c3"))
        (should (= (length warnings) 1))))))

(ert-deftest drover-claude-code-transcripts-test-front-end-saw ()
  "A turn the user saw in a front end is seen once the front end lets it go.
A front end following the conversation reports it idle once its turn
was seen; one closed while its turn ended unseen leaves it done."
  (drover-claude-code-transcripts-test-with
    (drover-claude-code-transcripts-test-since 1789990000)
    (let ((project (expand-file-name "work/" home))
          (terminals nil)
          (status 'idle))
      (drover-fixture-claude "s1" project)
      (drover-fixture-claude "s2" project)
      (cl-flet ((terminal (id) (drover-session-create :backend 'term :id (concat "terminal-" id)
                                                      :status status :engine 'claude-code :engine-id id)))
        (drover-test-register-simple 'term (lambda () (mapcar #'terminal terminals))
                                     :session (lambda (id)
                                                (seq-some (lambda (conversation)
                                                            (and (equal id (concat "terminal-" conversation))
                                                                 (terminal conversation)))
                                                          terminals)))
        (drover-claude-code-transcripts-test-scan)
        (drover-index)
        (should (eq (drover-session-status (drover-index-session '(claude-code . "s1"))) 'done))
        ;; A terminal resumes s1, its turn seen; s2, its turn unseen.
        (setq terminals '("s1"))
        (drover-backend-changed 'term "terminal-s1")
        (drover-changed-now)
        (setq status 'done
              terminals '("s1" "s2"))
        (drover-backend-changed 'term "terminal-s2")
        (drover-changed-now)
        ;; Both closed.
        (setq terminals nil)
        (drover-backend-changed 'term "terminal-s1")
        (drover-backend-changed 'term "terminal-s2")
        (drover-changed-now)
        (should (eq (drover-session-status (drover-index-session '(claude-code . "s1"))) 'idle))
        (should (eq (drover-session-status (drover-index-session '(claude-code . "s2"))) 'done))
        ;; Records of another host tell nothing of this one's conversations.
        (should-not (progn (drover--note-followed
                            (drover-session-create :backend 'remote:core :id '(term . "t") :host "core"
                                                   :status 'idle :engine 'claude-code :engine-id "s2"))
                           (gethash (cons drover-claude-code-transcripts--name "s2")
                                    (drover-transcript--seen-table))))))))

(ert-deftest drover-claude-code-transcripts-test-open-marks-seen ()
  "Opening a closed conversation resumes it, its turn shown: seen."
  (drover-claude-code-transcripts-test-with
    (drover-claude-code-transcripts-test-since 1789990000)
    (let ((project (expand-file-name "work/" home)))
      (drover-fixture-claude "o1" project)
      (drover-claude-code-transcripts-test-scan)
      (should (eq (drover-session-status (drover-find 'claude-code "o1")) 'done))
      (drover-register-resumer 'claude-code 'claude-code-ide #'ignore)
      (drover-open (drover-find 'claude-code "o1"))
      (drover-changed-now)
      (should (eq (drover-session-status (drover-find 'claude-code "o1")) 'idle)))))

(defun drover-claude-code-transcripts-test-turn (file id project time usage &optional model)
  "Append to FILE a turn of conversation ID in PROJECT at TIME, its reply counting USAGE.
The reply of MODEL comes in two records of one message, its thinking a
second after the prompt, its text a minute after."
  (drover-fixture-claude-append
   file
   (drover-fixture-claude-user id project time "Go on")
   (drover-fixture-claude-assistant id project (+ time 1) "Thinking" :stop nil :usage usage
                                    :model (or model "claude-opus-5-5")
                                    :parent (format "%s-u%d" id (truncate time))
                                    :message (format "msg_%d" (truncate time)))
   (drover-fixture-claude-assistant id project (+ time 60) "Done." :usage usage
                                    :model (or model "claude-opus-5-5")
                                    :parent (format "%s-a%d" id (1+ (truncate time)))
                                    :message (format "msg_%d" (truncate time)))))

(ert-deftest drover-claude-code-transcripts-test-context ()
  "The context is the prompt of the newest reply, as the API counted it, against its model's size.
Uncached, written into the cache and read from it; the model's size is
the table's, else the catalog's, else the default, and a million once
the context passed it.  The provider is Anthropic, as OpenCode shows it."
  (drover-claude-code-transcripts-test-with
    (drover-test-write-claude-catalog)
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude "k1" project))
           (start 1790000100.0))
      (drover-claude-code-transcripts-test-scan)
      ;; A reply without usage tells no context.
      (let ((session (drover-find 'claude-code "k1")))
        (should-not (drover-session-context-tokens session))
        (should (equal (drover-session-provider-name session) "Anthropic"))
        (should (equal (drover-session-provider session) (cdr (assoc "\\`anthropic\\'" opencode-provider-icons)))))
      (drover-claude-code-transcripts-test-turn file "k1" project start
                                                (drover-fixture-claude-usage :input 10 :hour 2000 :read 48000))
      (drover-claude-code-transcripts-test-scan)
      (let ((session (drover-find 'claude-code "k1")))
        (should (equal (list (drover-session-context-tokens session) (drover-session-context-limit session))
                       '(50010 1000000)))
        (should (= (drover-session-context-fraction session) 0.05001)))
      ;; Of a model the catalog gives no size: the default.
      (drover-claude-code-transcripts-test-turn file "k1" project (+ start 100)
                                                (drover-fixture-claude-usage :input 10 :read 150000)
                                                "claude-sonnet-5-5")
      (drover-claude-code-transcripts-test-scan)
      (should (eql (drover-session-context-limit (drover-find 'claude-code "k1")) 200000))
      ;; Past it: a million.
      (drover-claude-code-transcripts-test-turn file "k1" project (+ start 200)
                                                (drover-fixture-claude-usage :input 10 :read 250000)
                                                "claude-sonnet-5-5")
      (drover-claude-code-transcripts-test-scan)
      (should (eql (drover-session-context-limit (drover-find 'claude-code "k1")) 1000000))
      ;; The table first: a [1m] model, and the user's own.
      (should (eql (drover-claude-code-transcripts--context-limit "claude-sonnet-5-5[1m]" 10 nil) 1000000))
      (let ((drover-claude-code-context-limits '(("opus" . 500000))))
        (should (eql (drover-claude-code-transcripts--context-limit "claude-opus-5-5" 10
                                                                    (drover-claude-code-catalog))
                     500000)))
      ;; A subagent's reply tells nothing of the conversation's context.
      (drover-fixture-claude-append file (drover-fixture-claude-assistant
                                          "k1" project (+ start 300) "Sub" :sidechain t
                                          :usage (drover-fixture-claude-usage :input 5)))
      (drover-claude-code-transcripts-test-scan)
      (should (eql (drover-session-context-tokens (drover-find 'claude-code "k1")) 250010)))))

(ert-deftest drover-claude-code-transcripts-test-cache ()
  "The prompt cache expires its lifetime after its last request was sent.
An hour when the request wrote into the hour's cache, five minutes when
into the five minutes' alone; a request reading the cache without
writing keeps the lifetime of the newest write."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude "h1" project))
           (start 1790000100.0))
      (cl-flet ((cache ()
                  (drover-claude-code-transcripts-test-scan)
                  (let ((session (drover-find 'claude-code "h1")))
                    (list (drover-session-cache-expires session) (drover-session-cache-ttl session)
                          (drover-session-cache-tokens session) (drover-session-cache-prompt-tokens session)))))
        (should (equal (cache) '(nil nil nil nil)))
        ;; Written into the hour's: an hour from the prompt it answers.
        (drover-claude-code-transcripts-test-turn file "h1" project start
                                                  (drover-fixture-claude-usage :input 10 :hour 2000 :read 8000))
        (should (equal (cache) (list (+ start 3600) 3600 10000 10010)))
        ;; Read alone, an hour still, from the new prompt.
        (drover-claude-code-transcripts-test-turn file "h1" project (+ start 1000)
                                                  (drover-fixture-claude-usage :input 10 :read 10000))
        (should (equal (cache) (list (+ start 1000 3600) 3600 10000 10010)))
        ;; Written into the five minutes' alone: five minutes.
        (drover-claude-code-transcripts-test-turn file "h1" project (+ start 2000)
                                                  (drover-fixture-claude-usage :input 10 :minutes 500 :read 10000))
        (should (equal (cache) (list (+ start 2000 300) 300 10500 10510)))
        (drover-claude-code-transcripts-test-turn file "h1" project (+ start 3000)
                                                  (drover-fixture-claude-usage :input 10 :read 10500))
        (should (equal (cache) (list (+ start 3000 300) 300 10500 10510)))
        ;; Both: the hour's holds the start of the prompt.
        (drover-claude-code-transcripts-test-turn file "h1" project (+ start 4000)
                                                  (drover-fixture-claude-usage :input 10 :hour 100 :minutes 500
                                                                               :read 10000))
        (should (equal (cache) (list (+ start 4000 3600) 3600 10600 10610)))
        ;; Nothing cached: no cache.
        (drover-claude-code-transcripts-test-turn file "h1" project (+ start 5000)
                                                  (drover-fixture-claude-usage :input 900))
        (should (equal (cache) '(nil nil nil nil))))
      ;; Live, the list shows its bar, as for an OpenCode session.
      (let ((session (drover-find 'claude-code "h1")))
        (setf (drover-session-cache-expires session) (+ (float-time) 1800)
              (drover-session-cache-ttl session) 3600)
        (should (< 0.49 (drover-session-shown-cache-fraction session) 0.51))
        (should (drover-backend-caches-p 'claude-code))))))

(defun drover-claude-code-transcripts-test-run (id)
  "Return the context and cache conversation ID shows, as listed.
Its context's tokens and whether estimated, then its cache's expiry,
lifetime, tokens and prompt tokens."
  (let ((session (drover-find 'claude-code id)))
    (list (drover-session-context-tokens session) (drover-session-context-estimated session)
          (drover-session-cache-expires session) (drover-session-cache-ttl session)
          (drover-session-cache-tokens session) (drover-session-cache-prompt-tokens session))))

(ert-deftest drover-claude-code-transcripts-test-compacted ()
  "A compaction newer than the newest reply leaves the size of its summary, estimated, and no cache.
The next request sends the summary, which nothing cached begins with.
The summary is no message: compacting a conversation that sat idle
leaves it as its last turn did, done until seen, as old.  The next
reply measures the context again, and caches anew."
  (drover-claude-code-transcripts-test-with
    (drover-test-write-claude-catalog)
    (drover-claude-code-transcripts-test-since 1789990000)
    (let* ((start 1790000100.0)
           (compacted (+ start 3306))
           (project (expand-file-name "work/" home))
           (file (drover-fixture-claude "m1" project)))
      (drover-claude-code-transcripts-test-turn file "m1" project start
                                                (drover-fixture-claude-usage :input 2 :hour 825 :read 302933))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-claude-code-transcripts-test-run "m1")
                     (list 303760 nil (+ start 3600) 3600 303758 303760)))
      (apply #'drover-fixture-claude-append file
             (drover-fixture-claude-compaction "m1" project compacted :idle t))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-claude-code-transcripts-test-run "m1") '(18467 t nil nil nil nil)))
      (should (equal (drover-session-updated (drover-find 'claude-code "m1")) (+ start 60)))
      (should (equal (drover-claude-code-transcripts-test-state "m1") (list 'done (+ start 60) nil)))
      ;; Read whole, as by another Emacs: the same, and the compaction told.
      (let ((data (drover-claude-code-transcripts--read file (file-attributes file) nil)))
        (should (equal (mapcar (lambda (key) (plist-get data key))
                               '(:context :context-estimated :cache-tokens :requested :updated :ended :outcome))
                       (list 18467 t nil nil (+ start 60) (+ start 60) 'done)))
        (should (equal (plist-get data :compacted) (list :start (- compacted 66.0) :end compacted :own t))))
      ;; The next turn measures it, and writes the summary into the cache.
      (drover-claude-code-transcripts-test-turn file "m1" project (+ compacted 600)
                                                (drover-fixture-claude-usage :input 2 :hour 20000 :read 32000))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-claude-code-transcripts-test-run "m1")
                     (list 52002 nil (+ compacted 600 3600) 3600 52000 52002)))
      (should-not (plist-get (drover-claude-code-transcripts--data "m1") :compacted)))))

(ert-deftest drover-claude-code-transcripts-test-compacted-far-back ()
  "A compaction is found past a tail its attachments fill, as is the reply before it.
Claude Code attaches the files it read again, hundreds of kilobytes, to
the summary: whether the transcript is read anew or grown, its last
activity stays the reply's."
  (drover-claude-code-transcripts-test-with
    (let* ((start 1790000100.0)
           (project (expand-file-name "work/" home))
           ;; Past the head: read anew, only the look behind the tail finds them.
           (file (drover-fixture-claude "m2" project :filler (* 2 drover-transcript-window))))
      (drover-claude-code-transcripts-test-turn file "m2" project start
                                                (drover-fixture-claude-usage :input 2 :hour 825 :read 302933))
      (drover-claude-code-transcripts-test-scan)
      (apply #'drover-fixture-claude-append file
             (append (drover-fixture-claude-compaction "m2" project (+ start 3306) :idle t)
                     (drover-fixture-claude-blob "m2" (* 3 drover-transcript-window))))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (drover-claude-code-transcripts-test-run "m2") '(18467 t nil nil nil nil)))
      (should (equal (drover-session-updated (drover-find 'claude-code "m2")) (+ start 60)))
      (let ((data (drover-claude-code-transcripts--read file (file-attributes file) nil)))
        (should (equal (list (plist-get data :context) (plist-get data :context-estimated)
                             (plist-get data :updated))
                       (list 18467 t (+ start 60))))))))

(ert-deftest drover-claude-code-transcripts-test-compacted-without-size ()
  "A compaction telling no size leaves the context unknown, not the size before it.
Neither is the reply before it looked for behind the tail."
  (drover-claude-code-transcripts-test-with
    (let* ((start 1790000100.0)
           (project (expand-file-name "work/" home))
           (file (drover-fixture-claude "m3" project :filler (* 2 drover-transcript-window))))
      (drover-claude-code-transcripts-test-turn file "m3" project start
                                                (drover-fixture-claude-usage :input 2 :hour 825 :read 302933))
      (apply #'drover-fixture-claude-append file
             (append (drover-fixture-claude-blob "m3" (* 3 drover-transcript-window))
                     (drover-fixture-claude-compaction "m3" project (+ start 3306) :post nil)))
      (dolist (data (list (drover-claude-code-transcripts--read file (file-attributes file) nil)
                          (progn (drover-claude-code-transcripts-test-scan)
                                 (drover-claude-code-transcripts--data "m3"))))
        (should (equal (list (plist-get data :context) (plist-get data :context-estimated)
                             (plist-get data :cache-tokens))
                       '(nil nil nil))))
      (should (equal (drover-claude-code-transcripts-test-run "m3") '(nil nil nil nil nil nil))))))

(ert-deftest drover-claude-code-transcripts-test-compacted-in-turn-or-by-hand ()
  "A compaction within a turn is followed by replies telling their usage; the user's own is activity.
The context full, Claude Code compacts it between a tool's result and
the next reply, which measures it.  The user's /compact is the newest
activity, its conversation idle, and not the CLI's own."
  (drover-claude-code-transcripts-test-with
    (let* ((start 1790000100.0)
           (project (expand-file-name "work/" home))
           (turn (drover-fixture-claude "m4" project))
           (manual (drover-fixture-claude "m5" project)))
      (drover-fixture-claude-append
       turn
       (drover-fixture-claude-user "m4" project start "Go on")
       (drover-fixture-claude-assistant "m4" project (+ start 1) "Reading" :stop "tool_use"
                                        :usage (drover-fixture-claude-usage :input 2 :hour 900 :read 960000)))
      (apply #'drover-fixture-claude-append turn
             (append (list (drover-fixture-claude-tool-result "m4" project (+ start 2)))
                     (drover-fixture-claude-compaction "m4" project (+ start 70) :pre 967698 :post 31636)
                     (list (drover-fixture-claude-assistant
                            "m4" project (+ start 90) "Done." :parent (format "m4-c%d" (truncate (+ start 70)))
                            :usage (drover-fixture-claude-usage :input 2 :hour 9000 :read 31000)))))
      (drover-claude-code-transcripts-test-turn manual "m5" project start
                                                (drover-fixture-claude-usage :input 2 :hour 825 :read 302933))
      (apply #'drover-fixture-claude-append manual
             (drover-fixture-claude-compaction "m5" project (+ start 600) :trigger "manual" :duration 50))
      (drover-claude-code-transcripts-test-scan)
      (should (equal (car (drover-claude-code-transcripts-test-run "m4")) 40002))
      (should-not (cadr (drover-claude-code-transcripts-test-run "m4")))
      (should (equal (drover-claude-code-transcripts-test-run "m5") '(18467 t nil nil nil nil)))
      (should (equal (drover-session-updated (drover-find 'claude-code "m5")) (+ start 600)))
      (should (eq (drover-session-status (drover-find 'claude-code "m5")) 'idle))
      (should-not (plist-get (plist-get (drover-claude-code-transcripts--data "m5") :compacted) :own)))))

(ert-deftest drover-claude-code-transcripts-test-work-between ()
  "The transcript tells what a front end saw the CLI work at: a turn, its own compaction, or not yet.
A turn records a message as it starts; a compaction the CLI ran of its
own records none, and ends during the work; the user's /compact is a
turn.  The times allow for clocks apart."
  (drover-claude-code-transcripts-test-with
    (let* ((start 1790000100.0)
           (end (+ start 3306))
           (project (expand-file-name "work/" home))
           (idle (drover-fixture-claude "w1" project))
           (manual (drover-fixture-claude "w2" project)))
      (dolist (file (list idle manual))
        (drover-claude-code-transcripts-test-turn file (file-name-base file) project start
                                                  (drover-fixture-claude-usage :input 2 :hour 825 :read 302933)))
      (apply #'drover-fixture-claude-append idle (drover-fixture-claude-compaction "w1" project end :idle t))
      (apply #'drover-fixture-claude-append manual
             (drover-fixture-claude-compaction "w2" project end :trigger "manual"))
      (drover-claude-code-transcripts-test-scan)
      (should (eq (drover-claude-code-transcripts-work-between "w1" (- end 66) end) 'compaction))
      ;; Seen a few seconds off, as by a clock ahead.
      (should (eq (drover-claude-code-transcripts-work-between "w1" (- end 60) (- end 5)) 'compaction))
      (should (eq (drover-claude-code-transcripts-work-between "w2" (- end 66) end) 'turn))
      ;; Work the compaction does not account for.
      (should (eq (drover-claude-code-transcripts-work-between "w1" (+ end 100) (+ end 160)) 'quiet))
      ;; The turn itself.
      (should (eq (drover-claude-code-transcripts-work-between "w1" start (+ start 60)) 'turn))
      (should-not (drover-claude-code-transcripts-work-between "unknown" start end)))))

(ert-deftest drover-claude-code-transcripts-test-recap-after-compaction ()
  "The recap of a compacted conversation is its last turn, not the summary, however far back.
Claude Code attaches the files it read again to the summary, past the
end of the transcript the recap reads first; the model of the last turn
is found as far back."
  (drover-claude-code-transcripts-test-with
    (let* ((project (expand-file-name "work/" home))
           (near (drover-fixture-claude "c1" project :prompt "Explain the cache" :reply "It keeps an hour."))
           (far (drover-fixture-claude "c2" project :prompt "Explain the cache" :reply "It keeps an hour.")))
      (apply #'drover-fixture-claude-append near
             (drover-fixture-claude-compaction "c1" project 1790003306.0 :idle t))
      (apply #'drover-fixture-claude-append far
             (append (drover-fixture-claude-compaction "c2" project 1790003306.0 :idle t)
                     (drover-fixture-claude-blob "c2" (* 2 drover-claude-code--transcript-tail))))
      (dolist (file (list near far))
        (let ((recap (drover-claude-code-recap file)))
          (should (equal (plist-get recap :prompt) "Explain the cache"))
          (should (equal (plist-get recap :reply) "It keeps an hour.")))
        (should (equal (drover-claude-code-last-turn file) '("claude-opus-5-5")))))))

(ert-deftest drover-claude-code-transcripts-test-front-end-run ()
  "A front end following a conversation takes its provider, context and cache from the transcript."
  (drover-claude-code-transcripts-test-with
    (drover-test-write-claude-catalog)
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude "u1" project)))
      (drover-claude-code-transcripts-test-turn file "u1" project 1790000100.0
                                                (drover-fixture-claude-usage :input 10 :hour 2000 :read 8000))
      (drover-claude-code-transcripts-test-scan)
      (let ((run (drover-recorded-run 'claude-code "u1"))
            (record (drover-find 'claude-code "u1")))
        (should (equal (plist-get run :context-tokens) 10010))
        (should (equal (plist-get run :context-limit) 1000000))
        (should (equal (plist-get run :cache-expires) (+ 1790000100.0 3600)))
        (should (equal (plist-get run :provider-name) "Anthropic"))
        (let ((terminal (apply #'drover-session-create :backend 'term :id "t" :status 'working
                               :engine 'claude-code :engine-id "u1" run)))
          (dolist (slot '(provider provider-name context-tokens context-estimated context-limit
                                   cache-expires cache-ttl cache-tokens cache-prompt-tokens))
            (should (equal (cl-struct-slot-value 'drover-session slot terminal)
                           (cl-struct-slot-value 'drover-session slot record))))))
      ;; Compacted: the size it left, estimated, and no cache.
      (apply #'drover-fixture-claude-append file
             (drover-fixture-claude-compaction "u1" project 1790003406.0 :idle t))
      (drover-claude-code-transcripts-test-scan)
      (let ((run (drover-recorded-run 'claude-code "u1")))
        (should (equal (list (plist-get run :context-tokens) (plist-get run :context-estimated)
                             (plist-get run :cache-expires) (plist-get run :cache-tokens))
                       '(18467 t nil nil)))
        (should (drover-session-context-estimated
                 (apply #'drover-session-create :backend 'term :id "t" :status 'idle
                        :engine 'claude-code :engine-id "u1" run))))
      (should-not (drover-recorded-run 'claude-code "unknown"))
      (should-not (drover-recorded-run 'opencode "u1")))))

(defun drover-claude-code-transcripts-test-row (session)
  "Return what the list's line of SESSION shows, field by field, without its title.
Its status glyph, its title's faces, and each field's text with its
faces, the prompt cache's bar and the time it tells, as drawn at a time
of its own."
  (let* ((now 1790000200.0)
         (metrics (list :now now :char 8)))
    (append
     (list (drover-session-status session)
           (get-text-property 0 'face (drover-list--title-text session 0 nil))
           (drover-list--cache-fraction session now))
     (mapcar (lambda (field)
               (let ((text (drover-list--text field session nil metrics)))
                 (cons field (and (stringp text) (substring-no-properties text)))))
             '(model provider context age summary)))))

(ert-deftest drover-claude-code-transcripts-test-rows-as-opencode ()
  "A conversation of a transcript shows as an OpenCode session telling the same.
Its status, title's faces, model, provider, context, cache, age and
summary, done or idle, and so does the same record of another host."
  (drover-claude-code-transcripts-test-with
    (drover-test-write-claude-catalog)
    (drover-claude-code-transcripts-test-since 1789990000)
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude "v1" project :ai-title "Keep the page")))
      (drover-claude-code-transcripts-test-turn file "v1" project 1790000100.0
                                                (drover-fixture-claude-usage :input 10 :hour 2000 :read 48000))
      (drover-claude-code-transcripts-test-scan)
      (dolist (seen '(nil t))
        (when seen
          (drover-mark-seen (drover-find 'claude-code "v1"))
          (drover-changed-now))
        (let* ((record (drover-find 'claude-code "v1"))
               (opencode (drover-session-create
                          :backend 'opencode :id "ses_v1" :engine 'opencode :engine-id "ses_v1"
                          :title "Keep the page" :directory project
                          :status (if seen 'idle 'done) :since (and (not seen) 1790000160.0)
                          :updated 1790000160.0 :created 1790000000.0
                          :model "Opus 5.5"
                          :provider (cdr (assoc "\\`anthropic\\'" opencode-provider-icons))
                          :provider-name "Anthropic"
                          :context-tokens 50010 :context-limit 1000000
                          :cache-expires (+ 1790000100.0 3600) :cache-ttl 3600
                          :cache-tokens 50000 :cache-prompt-tokens 50010)))
          (should (eq (drover-session-status record) (if seen 'idle 'done)))
          (should (equal (drover-claude-code-transcripts-test-row record)
                         (drover-claude-code-transcripts-test-row opencode)))
          (should (equal (memq 'drover-dim (ensure-list (get-text-property
                                                         0 'face (drover-list--title-text record 0 nil))))
                         (and seen '(drover-dim)))))))))

(ert-deftest drover-claude-code-transcripts-test-compacted-row ()
  "A compacted conversation shows as an OpenCode session after a compaction.
Its context the size the compaction left, estimated, and no cache; done
still, as its last turn left it."
  (drover-claude-code-transcripts-test-with
    (drover-test-write-claude-catalog)
    (drover-claude-code-transcripts-test-since 1789990000)
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude "v2" project :ai-title "Keep the page")))
      (drover-claude-code-transcripts-test-turn file "v2" project 1790000100.0
                                                (drover-fixture-claude-usage :input 10 :hour 2000 :read 48000))
      (apply #'drover-fixture-claude-append file
             (drover-fixture-claude-compaction "v2" project 1790003406.0 :idle t))
      (drover-claude-code-transcripts-test-scan)
      (let* ((record (drover-find 'claude-code "v2"))
             (opencode (drover-session-create
                        :backend 'opencode :id "ses_v2" :engine 'opencode :engine-id "ses_v2"
                        :title "Keep the page" :directory project
                        :status 'done :since 1790000160.0 :updated 1790000160.0 :created 1790000000.0
                        :model "Opus 5.5"
                        :provider (cdr (assoc "\\`anthropic\\'" opencode-provider-icons))
                        :provider-name "Anthropic"
                        :context-tokens 18467 :context-estimated t :context-limit 1000000))
             (row (drover-claude-code-transcripts-test-row record)))
        (should (equal row (drover-claude-code-transcripts-test-row opencode)))
        (should-not (nth 2 row))
        (should (string-match-p "~" (cdr (assq 'context (nthcdr 3 row)))))))))

(ert-deftest drover-claude-code-transcripts-test-remote-rows ()
  "A conversation of another host's transcript shows as this host's does.
Its owner reads its status, context and cache, and sends them with the
record: they show alike, the cache's expiry by the owner's clock."
  (skip-unless (and (require 'spyglass nil t) (fboundp 'spyglass-channel-encode)
                    (require 'drover-remote nil t)))
  (drover-claude-code-transcripts-test-with
    (drover-test-write-claude-catalog)
    (drover-claude-code-transcripts-test-since 1789990000)
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-claude "w1" project :ai-title "On Core")))
      (drover-claude-code-transcripts-test-turn file "w1" project 1790000100.0
                                                (drover-fixture-claude-usage :input 10 :hour 2000 :read 48000))
      (drover-claude-code-transcripts-test-scan)
      (dolist (offset '(0 30))
        (let* ((record (drover-find 'claude-code "w1"))
               (received (drover-remote-decode-record
                          (spyglass-channel-decode
                           (spyglass-channel-encode
                            (drover-remote-encode-record (drover-session-key record) record)))
                          "core" 'remote:core offset)))
          (should (eq (drover-session-status received) 'done))
          (should (equal (drover-session-host received) "core"))
          (dolist (slot '(status provider provider-name context-tokens context-limit cache-ttl
                                 cache-tokens cache-prompt-tokens model title))
            (should (equal (cl-struct-slot-value 'drover-session slot received)
                           (cl-struct-slot-value 'drover-session slot record))))
          (should (= (drover-session-cache-expires received) (- (drover-session-cache-expires record) offset)))
          (when (zerop offset)
            (should (equal (drover-claude-code-transcripts-test-row received)
                           (drover-claude-code-transcripts-test-row record)))))))))


(ert-deftest drover-claude-code-transcripts-test-reader-version ()
  "What an older reader read and kept is read again, in slices, as a look goes.
Its entries lack how turns ended and what they ran on."
  (drover-claude-code-transcripts-test-with
    (let ((project (expand-file-name "work/" home)))
      (dotimes (i 3)
        (drover-fixture-claude (format "v%d" i) project))
      (drover-claude-code-transcripts-test-scan)
      (should (eql (plist-get (drover-claude-code-transcripts--data "v0") :reader)
                   drover-claude-code-transcripts--reader-version))
      (should (eq (plist-get (drover-claude-code-transcripts--data "v0") :outcome) 'done))
      ;; Kept by the reader before.
      (maphash (lambda (_ entry)
                 (let ((data (copy-sequence (drover-transcript-data entry))))
                   (dolist (key '(:outcome :ended :error :context :cache-tokens :cache-prompt-tokens
                                           :requested :cache-ttl))
                     (setq data (map-delete data key)))
                   (setf (drover-transcript-data entry)
                         (plist-put data :reader (1- drover-claude-code-transcripts--reader-version)))))
               (drover-transcript-index-entries index))
      (setf (drover-transcript-index-dirty index) t)
      (drover-transcript-save index t)
      (let* ((again (drover-claude-code-transcripts--make-index))
             (read (car (cl-letf (((symbol-function 'drover-backend-changed) #'ignore))
                          (drover-claude-code-transcripts-test-counting-reads
                            (drover-transcript-load again)
                            (should (zerop (hash-table-count (drover-transcript-index-entries again))))
                            (drover-transcript--begin again)
                            ;; A slice reads what it has time for.
                            (let ((drover-transcript-slice 0))
                              (setf (drover-transcript-index-active again) t)
                              (drover-transcript--work again)
                              (should (< (hash-table-count (drover-transcript-index-entries again)) 3))
                              (drover-transcript-stop again))
                            (drover-transcript-scan again))))))
        (should (> read 0))
        (should (= (hash-table-count (drover-transcript-index-entries again)) 3))
        (drover-transcript-map (lambda (_ data)
                                 (should (eq (plist-get data :outcome) 'done))
                                 (should (eql (plist-get data :reader)
                                              drover-claude-code-transcripts--reader-version)))
                               again))
      ;; The reader loaded anew over a running index: its entries stay,
      ;; listed, until read again, whole, by the next look, a full one.
      (maphash (lambda (_ entry)
                 (setf (drover-transcript-data entry)
                       (plist-put (map-delete (copy-sequence (drover-transcript-data entry)) :outcome)
                                  :reader (1- drover-claude-code-transcripts--reader-version))))
               (drover-transcript-index-entries index))
      (setf (drover-transcript-index-version index) (1- drover-claude-code-transcripts--reader-version)
            (drover-transcript-index-looks index) 3)
      (let ((olds nil)
            (read (symbol-function 'drover-claude-code-transcripts--read)))
        (cl-letf (((symbol-function 'drover-claude-code-transcripts--read)
                   (lambda (file attributes old)
                     (push old olds)
                     (funcall read file attributes old))))
          (should (eq (drover-claude-code-transcripts--current-index) index))
          (should (eql (drover-transcript-index-version index) drover-claude-code-transcripts--reader-version))
          (should (= (length (drover-claude-code-transcripts--sessions)) 3))
          (drover-transcript--begin index)
          (should (drover-transcript-index-full index))
          (while (drover-transcript--step index))
          (should (equal olds '(nil nil nil)))))
      (drover-transcript-map (lambda (_ data) (should (eq (plist-get data :outcome) 'done))) index))))

(ert-deftest drover-claude-code-transcripts-test-prints-in-proportion ()
  "The index of transcripts prints in proportion to the conversations it read.
Emacs prints a value whole in an error's data, or as `format' does: an
entry or a record leading back to the index would print it all again."
  (drover-claude-code-transcripts-test-with
    (drover-test-write-claude-catalog)
    (dotimes (i 100)
      (drover-fixture-claude (format "c%03d" i) (expand-file-name (format "work/p%d/" (% i 7)) home)
                             :prompt (format "Prompt %d" i)
                             :subagents (and (zerop (% i 10)) '(("agent-a1" "Look around" "Explore")))))
    (drover-claude-code-transcripts-test-scan)
    (should (>= (length (drover-sessions)) 100))
    ;; What the user saw is kept a time a conversation.
    (dolist (session (drover-sessions))
      (drover-transcript-mark-seen drover-claude-code-transcripts--name (drover-session-id session)))
    (drover-test-prints-in-proportion
     100 (list (cons "an entry" (car (hash-table-values (drover-transcript-index-entries index))))
               (cons "a record" (drover-find 'claude-code "c001"))))))

(ert-deftest drover-claude-code-transcripts-test-registered-anew ()
  "Installed again, or its file loaded again, the backend takes this file's properties.
A registration an older drover made, without :recorded-times, stayed
until registered by hand."
  (drover-claude-code-transcripts-test-with
    (let ((stale (lambda ()
                   (drover-register-backend 'claude-code :label "Claude Code" :recorded '(claude-code)
                                            :sessions #'drover-claude-code-transcripts--sessions))))
      (funcall stale)
      (should-not (drover-backend-property 'claude-code :recorded-times))
      ;; A front end installing it again, as it loads anew.
      (drover-claude-code-transcripts-install 'other)
      (should (eq (drover-backend-property 'claude-code :recorded-times)
                  #'drover-claude-code-transcripts--times))
      ;; A conversation no front end shows gets its notices through Claude Code's hooks.
      (should (eq (drover-backend-property 'claude-code :notice) #'drover-claude-code-notice))
      (should (equal drover-claude-code-transcripts--users '(other test)))
      (should (eq drover-claude-code-transcripts--index index))
      (drover-claude-code-transcripts-uninstall 'other)
      ;; Its file loaded anew.
      (funcall stale)
      (load "drover-claude-code-transcripts" nil t)
      (should (eq (drover-backend-property 'claude-code :recorded-times)
                  #'drover-claude-code-transcripts--times))
      (should (eq drover-claude-code-transcripts--index index))
      ;; Another package's backend of that name is not replaced.
      (drover-register-backend 'claude-code :label "Mine" :sessions #'ignore)
      (load "drover-claude-code-transcripts" nil t)
      (should (equal (drover-backend-label 'claude-code) "Mine"))
      (drover-claude-code-transcripts--register))))

(provide 'drover-claude-code-transcripts-test)
;;; drover-claude-code-transcripts-test.el ends here
