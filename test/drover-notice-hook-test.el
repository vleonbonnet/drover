;;; drover-notice-hook-test.el --- Tests for Claude Code's notice hook  -*- lexical-binding: t; -*-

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

;; The hook program giving Claude Code its notices,
;; etc/drover-notice-hook.mjs, run by Node.js as Claude Code runs it:
;; the hook's JSON on its standard input, the directory of the notices
;; its argument.  Skipped where node is not found.  The files are
;; those drover writes (see `drover-claude-code-notice'), in a state
;; directory of the test's.

;;; Code:

(require 'ert)
(require 'drover-test-helpers)
(require 'drover-claude-code)
(require 'json)

(defconst drover-notice-hook-test-program
  (expand-file-name "../etc/drover-notice-hook.mjs"
                    (file-name-directory (or load-file-name buffer-file-name default-directory)))
  "The hook program tested.")

(defconst drover-notice-hook-test-session "0f1e2d3c-aaaa-bbbb-cccc-00000000000a"
  "The conversation the tests give notices to.")

(defmacro drover-notice-hook-test-with (&rest body)
  "Run BODY where node runs, with `directory' a fresh directory of notices."
  (declare (indent 0) (debug t))
  `(progn
     (skip-unless (executable-find "node"))
     (let ((directory (file-name-as-directory (make-temp-file "drover-notice-hook" t))))
       (unwind-protect
           (progn ,@body)
         (delete-directory directory t)))))

(defun drover-notice-hook-test-run (input &rest arguments)
  "Run the hook program on INPUT, its standard input, with ARGUMENTS.
INPUT is a string, or an alist written as JSON.  Return (STATUS
. OUTPUT), OUTPUT what it printed, standard error included."
  (let ((file (make-temp-file "drover-notice-hook-input")))
    (unwind-protect
        (with-temp-buffer
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region (if (stringp input) input (decode-coding-string (json-serialize input) 'utf-8))
                          nil file nil 'silent))
          (let* ((coding-system-for-read 'utf-8)
                 (status (apply #'call-process "node" file t nil drover-notice-hook-test-program arguments)))
            (cons status (buffer-string))))
      (delete-file file))))

(defun drover-notice-hook-test-input (event &rest more)
  "Return the input Claude Code gives a hook of EVENT for the tests' session.
MORE are other members, as an alist."
  `((session_id . ,drover-notice-hook-test-session)
    (hook_event_name . ,event)
    (cwd . "/tmp")
    ,@more))

(defun drover-notice-hook-test-write (directory texts &optional session)
  "Write the notices TEXTS for SESSION in DIRECTORY, as drover writes them.
SESSION is the tests' by default.  Return the file."
  (let* ((session (or session drover-notice-hook-test-session))
         (file (expand-file-name (concat session ".json") directory))
         (at 1800000000.5))
    (drover-claude-code--write-notices
     file session
     (mapcar (lambda (text) (list :id (format "n-%d" (cl-incf at)) :text text :at at)) texts))
    file))

(defun drover-notice-hook-test-context (output)
  "Return (EVENT . CONTEXT) of OUTPUT, what the hook program printed."
  (let* ((data (json-parse-string output :object-type 'alist))
         (specific (alist-get 'hookSpecificOutput data)))
    (should (equal (mapcar #'car data) '(hookSpecificOutput)))
    (should (equal (sort (mapcar #'car specific) #'string<) '(additionalContext hookEventName)))
    (cons (alist-get 'hookEventName specific) (alist-get 'additionalContext specific))))

(ert-deftest drover-notice-hook-test-one-notice ()
  "A notice pending goes with the prompt typed, under the event's own name, and its file goes."
  (drover-notice-hook-test-with
    (let ((file (drover-notice-hook-test-write directory '("The user handed item 7 off: “café”."))))
      (pcase-let ((`(,status . ,output)
                   (drover-notice-hook-test-run (drover-notice-hook-test-input "UserPromptSubmit" '(prompt . "Go"))
                                                directory)))
        (should (eql status 0))
        (should (equal (drover-notice-hook-test-context output)
                       '("UserPromptSubmit" . "The user handed item 7 off: “café”."))))
      (should-not (file-exists-p file))
      ;; Nothing is left of it.
      (should-not (directory-files directory nil "\\`[^.]")))))

(ert-deftest drover-notice-hook-test-several-notices ()
  "Several notices go together, between two steps of a turn too."
  (drover-notice-hook-test-with
    (drover-notice-hook-test-write directory '("Fact one." "Fact two.\nOn two lines." "Fact three."))
    (pcase-let ((`(,status . ,output)
                 (drover-notice-hook-test-run (drover-notice-hook-test-input "PostToolBatch") directory)))
      (should (eql status 0))
      (should (equal (drover-notice-hook-test-context output)
                     '("PostToolBatch" . "Fact one.\n\nFact two.\nOn two lines.\n\nFact three."))))
    ;; One string holds 10,000 characters at most.
    (drover-notice-hook-test-write directory (list (make-string 9000 ?a) (make-string 9000 ?b)))
    (let ((context (cdr (drover-notice-hook-test-context
                         (cdr (drover-notice-hook-test-run (drover-notice-hook-test-input "UserPromptSubmit")
                                                           directory))))))
      (should (length= context 10000)))))

(ert-deftest drover-notice-hook-test-taken-once ()
  "A second call, after the first took the file, returns nothing."
  (drover-notice-hook-test-with
    (drover-notice-hook-test-write directory '("Fact one."))
    (should (equal (drover-notice-hook-test-context
                    (cdr (drover-notice-hook-test-run (drover-notice-hook-test-input "PostToolBatch") directory)))
                   '("PostToolBatch" . "Fact one.")))
    (should (equal (drover-notice-hook-test-run (drover-notice-hook-test-input "PostToolBatch") directory)
                   '(0 . "")))
    (should (equal (drover-notice-hook-test-run (drover-notice-hook-test-input "UserPromptSubmit") directory)
                   '(0 . "")))))

(ert-deftest drover-notice-hook-test-returns-nothing ()
  "A subagent's call, a session without a file and an event adding no context return nothing."
  (drover-notice-hook-test-with
    (let ((file (drover-notice-hook-test-write directory '("Fact one."))))
      ;; A subagent's hook: the notice is its parent's, and stays.
      (should (equal (drover-notice-hook-test-run
                      (drover-notice-hook-test-input "PostToolBatch" '(agent_id . "agent-abc"))
                      directory)
                     '(0 . "")))
      (should (file-exists-p file))
      ;; Another event adds nothing to what the model reads.
      (should (equal (drover-notice-hook-test-run (drover-notice-hook-test-input "Stop") directory) '(0 . "")))
      (should (file-exists-p file))
      ;; Another session has no file.
      (should (equal (drover-notice-hook-test-run
                      '((session_id . "0f1e2d3c-aaaa-bbbb-cccc-00000000000b") (hook_event_name . "UserPromptSubmit"))
                      directory)
                     '(0 . "")))
      ;; A session's identifier names a file, and nothing else.
      (let ((outside (expand-file-name "outside.json" directory))
            (inner (expand-file-name "inner" directory)))
        (make-directory inner)
        (drover-test-write outside "{\"version\":1,\"notices\":[{\"text\":\"Out\"}]}")
        (should (equal (drover-notice-hook-test-run
                        '((session_id . "../outside") (hook_event_name . "UserPromptSubmit")) inner)
                       '(0 . "")))
        (should (file-exists-p outside))
        ;; Named by its own name, it is a file of notices as any.
        (should (equal (drover-notice-hook-test-context
                        (cdr (drover-notice-hook-test-run
                              '((session_id . "outside") (hook_event_name . "UserPromptSubmit")) directory)))
                       '("UserPromptSubmit" . "Out"))))
      ;; No directory, one that does not exist, and no input at all.
      (should (equal (drover-notice-hook-test-run (drover-notice-hook-test-input "UserPromptSubmit")) '(0 . "")))
      (should (equal (drover-notice-hook-test-run (drover-notice-hook-test-input "UserPromptSubmit")
                                                  (expand-file-name "none" directory))
                     '(0 . "")))
      (should (equal (drover-notice-hook-test-run "" directory) '(0 . "")))
      (should (equal (drover-notice-hook-test-run "not JSON {" directory) '(0 . "")))
      (should (equal (drover-notice-hook-test-run "[1, 2]" directory) '(0 . "")))
      (should (file-exists-p file)))))

(ert-deftest drover-notice-hook-test-malformed-file ()
  "A file that does not read fails nothing: it is set aside, for drover to find."
  (drover-notice-hook-test-with
    (let ((file (expand-file-name (concat drover-notice-hook-test-session ".json") directory)))
      (dolist (text '("{\"version\": 1, \"notices\": [" "{\"version\": 1}" "null" "" "{\"notices\": \"x\"}"))
        (ert-info (text :prefix "File: ")
          (drover-test-write file text)
          (should (equal (drover-notice-hook-test-run (drover-notice-hook-test-input "UserPromptSubmit") directory)
                         '(0 . "")))
          (should-not (file-exists-p file))
          (should (file-exists-p (concat file ".bad")))
          (delete-file (concat file ".bad"))))
      ;; Notices that tell nothing return nothing.
      (drover-test-write file "{\"version\": 1, \"notices\": [{\"text\": \"  \"}, {\"id\": \"x\"}, 3]}")
      (should (equal (drover-notice-hook-test-run (drover-notice-hook-test-input "UserPromptSubmit") directory)
                     '(0 . "")))
      (should-not (directory-files directory nil "\\`[^.]")))))

(ert-deftest drover-notice-hook-test-directory ()
  "The directory comes as an argument or from the environment, named as each platform names it."
  (drover-notice-hook-test-with
    (drover-notice-hook-test-write directory '("Fact one."))
    (let ((process-environment (cons (concat "DROVER_NOTICES_DIRECTORY=" directory) process-environment)))
      (should (equal (drover-notice-hook-test-context
                      (cdr (drover-notice-hook-test-run (drover-notice-hook-test-input "UserPromptSubmit"))))
                     '("UserPromptSubmit" . "Fact one."))))
    (cl-flet ((native (name platform)
                (with-temp-buffer
                  (should (eql (call-process "node" nil t nil drover-notice-hook-test-program
                                             "--native-directory" name platform)
                               0))
                  (string-trim-right (buffer-string) "\n"))))
      ;; MSYS2's and Cygwin's paths are the drive's for a native node.
      (should (equal (native "/c/Users/val/.emacs.d/drover/claude-code-notices" "win32")
                     "C:\\Users\\val\\.emacs.d\\drover\\claude-code-notices"))
      (should (equal (native "/cygdrive/d/state/notices" "win32") "D:\\state\\notices"))
      (should (equal (native "/c" "win32") "C:\\"))
      ;; Native ones stay.
      (should (equal (native "C:/Users/val/notices" "win32") "C:/Users/val/notices"))
      (should (equal (native "C:\\Users\\val\\notices" "win32") "C:\\Users\\val\\notices"))
      (should (equal (native "/Users/val/notices" "darwin") "/Users/val/notices"))
      (should (equal (native "/c/notices" "darwin") "/c/notices"))
      ;; The home node knows, which on Windows Emacs writes otherwise, as c:/Users/….
      (should (equal (native "~/notices" "darwin")
                     (with-temp-buffer
                       (should (eql (call-process "node" nil t nil "-e"
                                                  "process.stdout.write(require('node:os').homedir() + '/notices')")
                                    0))
                       (buffer-string)))))))

(ert-deftest drover-notice-hook-test-with-drover ()
  "A notice drover gives a Claude Code session reaches the hook once, and leaves drover's store."
  (drover-notice-hook-test-with
    (ignore directory)
    (drover-test-with-backend (list (drover-test-session "t" :engine 'claude-code
                                                         :engine-id drover-notice-hook-test-session))
      (drover-test-with-state
        (let ((drover-claude-code-notice-hooks t)
              (session (car drover-test-sessions))
              (key (cons 'claude-code drover-notice-hook-test-session)))
          (apply #'drover-register-backend 'fake :notice #'drover-claude-code-notice
                 (alist-get 'fake drover--backends))
          (drover-notice session "The user handed item 2 of this session's list off.")
          (drover-notice session "The user handed item 5 of this session's list off.")
          (let ((directory (directory-file-name (drover-claude-code-notices-directory))))
            (should (equal (drover-notice-hook-test-context
                            (cdr (drover-notice-hook-test-run (drover-notice-hook-test-input "PostToolBatch")
                                                              directory)))
                           (cons "PostToolBatch"
                                 (concat "The user handed item 2 of this session's list off.\n\n"
                                         "The user handed item 5 of this session's list off."))))
            ;; The next prompt drover sends carries none of them: the hook took them.
            (funcall (drover-backend-property 'fake :send) session "Go" nil)
            (should (equal (car drover-test-calls) '(:send "t" "Go" nil)))
            (should-not (drover-notices-pending key))
            (should (equal (drover-notice-hook-test-run (drover-notice-hook-test-input "UserPromptSubmit")
                                                        directory)
                           '(0 . "")))))))))

;;;; Prompts approving drafts

(ert-deftest drover-notice-hook-test-approvals-noted ()
  "A prompt whose first line may approve drafts is written down for drover, with no notice pending too.
Drover decides what it approves, as it does of a prompt typed anywhere."
  (drover-notice-hook-test-with
    (dolist (prompt '("send #3\nand thanks" "Write it shorter" "go ahead" "send #4, and tell me once it went"
                      "sending it later" "Apply #5"))
      (should (equal (car (drover-notice-hook-test-run
                           (drover-notice-hook-test-input "UserPromptSubmit" (cons 'prompt prompt))
                           directory))
                     0)))
    ;; Not between two steps of a turn.
    (drover-notice-hook-test-run (drover-notice-hook-test-input "PostToolBatch" '(prompt . "send #9")) directory)
    (let* ((file (expand-file-name (concat "prompts/" drover-notice-hook-test-session ".jsonl") directory))
           (lines (with-temp-buffer (insert-file-contents file) (split-string (buffer-string) "\n" t)))
           (entries (mapcar (lambda (line) (json-parse-string line :object-type 'plist)) lines)))
      (should (equal (mapcar (lambda (entry) (plist-get entry :prompt)) entries)
                     '("send #3" "go ahead" "send #4, and tell me once it went" "Apply #5")))
      (should (seq-every-p (lambda (entry) (> (plist-get entry :at) 1.7e9)) entries))
      ;; Beside the notices, where drover reads them.
      (let ((drover-state-directory directory))
        (require 'drover-drafts)
        (should (equal (drover-drafts-prompts-directory)
                       (expand-file-name "prompts/" (drover-claude-code-notices-directory))))))))

;;;; The drafts hook

(defconst drover-notice-hook-test-drafts-program
  (expand-file-name "../etc/drover-drafts-hook.mjs"
                    (file-name-directory (or load-file-name buffer-file-name default-directory)))
  "The hook program showing drafts in Claude Code's terminal.")

(ert-deftest drover-notice-hook-test-draft-shown ()
  "A draft written in Claude Code's terminal shows there, with how to act on it."
  (drover-notice-hook-test-with
    (let* ((drover-notice-hook-test-program drover-notice-hook-test-drafts-program)
           (answer (json-serialize '((outcome . "created") (number . 3) (kind . "slack")
                                     (to . ((channel . "C1") (link . "https://x.slack.com/archives/C1")))
                                     (text . "Hi there\nsecond line") (status . "draft"))))
           (input (drover-notice-hook-test-input
                   "PostToolUse" '(tool_name . "mcp__anvil-tools__drover-draft-create")
                   (cons 'tool_response (vector `((type . "text") (text . ,answer))))))
           (result (drover-notice-hook-test-run input))
           (message (plist-get (json-parse-string (cdr result) :object-type 'plist) :systemMessage)))
      (should (equal (car result) 0))
      (should (string-prefix-p "drover keeps draft #3 · Slack, https://x.slack.com/archives/C1:" message))
      (should (string-search "\n  Hi there\n  second line\n" message))
      (should (string-search "send #3" message))
      (should-not (string-search "C-c C-d" message))
      ;; The files it carries, named, with their size.
      (let* ((answer (json-serialize '((outcome . "created") (number . 4) (kind . "slack")
                                       (to . ((channel . "C1")))
                                       (text . "See attached") (status . "draft")
                                       (files . [((path . "/tmp/a/notes.txt") (name . "notes.txt") (size . 1229))
                                                 ((path . "/tmp/a/shot.png") (name . "shot.png") (size . 12))]))))
             (message (plist-get (json-parse-string
                                  (cdr (drover-notice-hook-test-run
                                        (drover-notice-hook-test-input
                                         "PostToolUse" '(tool_name . "mcp__anvil-tools__drover-draft-create")
                                         (cons 'tool_response (vector `((type . "text") (text . ,answer)))))))
                                  :object-type 'plist)
                                 :systemMessage)))
        (should (string-search "With 2 files:\n  + notes.txt (1.2 KiB), /tmp/a/notes.txt\n  + shot.png (12 B), /tmp/a/shot.png\n"
                               message))
        (should (string-search "C-c C-d removes a file" message)))
      ;; A plan of Terraform, one longer than the terminal shows saying so first.
      (cl-flet ((plan (text)
                  (plist-get
                   (json-parse-string
                    (cdr (drover-notice-hook-test-run
                          (drover-notice-hook-test-input
                           "PostToolUse" '(tool_name . "mcp__anvil-tools__drover-plan-create")
                           (cons 'tool_response
                                 (json-serialize `((number . 5) (kind . "terraform") (text . ,text)
                                                   (to . ((directory . "/srv/dns") (host . "citadel")
                                                          (arguments . ["-destroy"]) (secrets . ["TOKEN=aiur/token"])))))))))
                    :object-type 'plist)
                   :systemMessage)))
        (let ((shown (plan "Plan: 1 to add\n\n  + it")))
          (should (string-prefix-p "drover keeps plan #5 · Terraform, citadel:/srv/dns -destroy:\nWith TOKEN from pass aiur/token\n" shown))
          (should (string-search "apply #5" shown))
          (should (string-search "\n  Plan: 1 to add\n  \n    + it" shown))
          (should-not (string-search "not the whole plan" shown)))
        (should (string-search "This is not the whole plan" (plan (make-string 30000 ?+)))))
      ;; Not for another tool, nor a subagent's call.
      (should (equal (cdr (drover-notice-hook-test-run
                           (cons '(agent_id . "a1") input)))
                     ""))
      (should (equal (cdr (drover-notice-hook-test-run
                           (drover-notice-hook-test-input "PostToolUse" '(tool_name . "Bash")
                                                          '(tool_response . "x"))))
                     "")))))

(provide 'drover-notice-hook-test)
;;; drover-notice-hook-test.el ends here
