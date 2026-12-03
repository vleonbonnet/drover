;;; drover-codex-rollouts-test.el --- Tests of Codex's conversations  -*- lexical-binding: t; -*-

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

;; The `codex' backend over rollouts of the fixtures, in the throwaway
;; homes of `drover-test-with-homes'; its index is looked at
;; synchronously, and the Codex CLI is a script of the test's.

;;; Code:

(require 'drover-test-helpers)
(require 'drover-transcript-fixtures)
(require 'drover-list)

(defmacro drover-codex-rollouts-test-with (&rest body)
  "Run BODY with the `codex' backend alone, over the fixtures' homes.
`home' is the homes' directory; the Codex CLI is not found."
  (declare (indent 0) (debug t))
  `(drover-test-with-homes
     (drover-test-with-backend nil
       (let ((drover-codex-rollouts--users nil)
             (drover-codex-rollouts--index nil)
             (drover-codex-rollouts--names nil)
             (drover-codex-program (expand-file-name "no-codex" home))
             (drover-codex-include-non-interactive nil)
             (drover-codex-history-days nil)
             (drover--resumers nil)
             (drover--resumer-properties nil)
             (drover-resume-front-ends nil))
         (setq drover--backends nil)
         (drover-codex-rollouts-install 'test)
         (unwind-protect
             (progn ,@body)
           (drover-codex-rollouts-uninstall 'test))))))

(defun drover-codex-rollouts-test-scan ()
  "Look at the rollouts now, and follow the changes reported."
  (drover-transcript-scan drover-codex-rollouts--index)
  (drover-changed-now))

(defun drover-codex-rollouts-test-ids ()
  "Return the identifiers of the sessions drover lists, sorted."
  (sort (mapcar #'drover-session-id (drover-sessions)) #'string<))

(defconst drover-codex-rollouts-test-a "019f0000-0000-7000-8000-00000000000a"
  "A conversation.")

(defconst drover-codex-rollouts-test-b "019f0000-0000-7000-8000-00000000000b"
  "Another conversation.")

(ert-deftest drover-codex-rollouts-test-record ()
  "A rollout tells its conversation: directory, prompt, model and effort, times."
  (drover-codex-rollouts-test-with
    (drover-test-write (expand-file-name "models_cache.json" drover-codex-home)
                       drover-test-codex-models-cache)
    (let ((project (expand-file-name "work/" home)))
      (drover-fixture-codex drover-codex-rollouts-test-a project)
      (drover-codex-rollouts-test-scan)
      (let ((session (drover-find 'codex drover-codex-rollouts-test-a)))
        (should (equal (list (drover-session-title session) (drover-session-directory session)
                             (drover-session-branch session) (drover-session-model session)
                             (drover-session-effort session) (drover-session-engine session)
                             (drover-session-engine-id session) (drover-session-status session)
                             (drover-session-created session) (drover-session-updated session))
                       (list "Add the export command" project "feature" "GPT-5.5" "high" 'codex
                             ;; Its last activity is its reply's, not the
                             ;; tokens counted after.
                             drover-codex-rollouts-test-a 'idle 1790000000.0 1790000005.0)))))))

(ert-deftest drover-codex-rollouts-test-pending-call ()
  "The call a conversation waits on is its newest call without an output, as its rollout records it."
  (drover-codex-rollouts-test-with
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-codex drover-codex-rollouts-test-a project :start 1790000000.0))
           (item (lambda (&rest payload) (drover-fixture-line :type "response_item" :payload payload))))
      (drover-codex-rollouts-test-scan)
      (should-not (drover-pending-call 'codex drover-codex-rollouts-test-a))
      ;; A function's call: its arguments are JSON text.
      (drover-fixture-write file (list (funcall item :type "function_call" :name "shell" :call_id "call_1"
                                                :arguments "{\"command\":[\"bash\",\"-lc\",\"rm -rf build\"],\"workdir\":\"/work\"}"))
                            t)
      (should (equal (drover-pending-call 'codex drover-codex-rollouts-test-a)
                     '(:action "shell"
                       :input (("command" . "[\"bash\",\"-lc\",\"rm -rf build\"]") ("workdir" . "/work"))
                       :resources ("bash -lc rm -rf build"))))
      (drover-fixture-write file (list (funcall item :type "function_call_output" :call_id "call_1" :output "ok")) t)
      (should-not (drover-pending-call 'codex drover-codex-rollouts-test-a))
      ;; A custom tool's call: its input is its one argument.
      (drover-fixture-write file (list (funcall item :type "custom_tool_call" :name "apply_patch" :call_id "call_2"
                                                :input "*** Begin Patch\n*** End Patch"))
                            t)
      (should (equal (drover-pending-call 'codex drover-codex-rollouts-test-a)
                     '(:action "apply_patch" :input (("input" . "*** Begin Patch\n*** End Patch")))))
      ;; A message of the user: its turn is another.
      (drover-fixture-write file (list (funcall item :type "message" :role "user"
                                                :content (vector (list :type "input_text" :text "Stop"))))
                            t)
      (should-not (drover-pending-call 'codex drover-codex-rollouts-test-a)))))

(ert-deftest drover-codex-rollouts-test-reopened ()
  "A conversation reopened is as old as its newest event of a turn.
Codex records of its own, with the time of now, the session's metadata,
the next turn's context, the settings applied, the tokens counted: its
age and place in the sort stay those of its reply, until a new prompt.
Read whole, with a tail of such records longer than its window, the
same."
  (drover-codex-rollouts-test-with
    (let* ((project (expand-file-name "work/" home))
           (start 1790000000.0)
           (reopened (+ start (* 14 86400)))
           (file (drover-fixture-codex drover-codex-rollouts-test-a project :start start)))
      (drover-fixture-codex drover-codex-rollouts-test-b project :start (+ start 86400) :prompt "Other")
      (drover-codex-rollouts-test-scan)
      (drover-index)
      (cl-flet ((session () (drover-index-session (cons 'codex drover-codex-rollouts-test-a)))
                (order () (mapcar #'drover-session-id (drover-sort (drover-index-sessions)))))
        (should (eql (drover-session-updated (session)) (+ start 5)))
        (drover-fixture-write file (drover-fixture-codex-reopened drover-codex-rollouts-test-a project reopened)
                              t)
        (set-file-times file (seconds-to-time reopened))
        (drover-codex-rollouts-test-scan)
        (should (eql (drover-session-updated (session)) (+ start 5)))
        (should (eql (drover-list--age-time (session)) (+ start 5)))
        (should (eql (drover--sort-time (session)) (+ start 5)))
        (should (equal (order) (list drover-codex-rollouts-test-b drover-codex-rollouts-test-a)))
        ;; Read whole, its records of its own filling more than a tail.
        (dotimes (_ 250)
          (drover-fixture-write file (drover-fixture-codex-reopened drover-codex-rollouts-test-a project
                                                                    reopened)
                                t))
        (should (> (file-attribute-size (file-attributes file)) (* 2 drover-transcript-window)))
        (should (eql (plist-get (drover-codex-rollouts--read file (file-attributes file) nil) :updated)
                     (+ start 5)))
        ;; A new prompt is activity.
        (drover-fixture-write file (list (drover-fixture-line
                                          :timestamp (drover-fixture-time (+ reopened 60)) :type "event_msg"
                                          :payload (list :type "user_message" :message "Go on" :images []))
                                         (drover-fixture-line
                                          :timestamp (drover-fixture-time (+ reopened 61)) :type "event_msg"
                                          :payload (list :type "token_count" :info :null)))
                              t)
        (drover-codex-rollouts-test-scan)
        (should (eql (drover-session-updated (session)) (+ reopened 60)))
        (should (eql (drover--sort-time (session)) (+ reopened 60)))
        (should (equal (order) (list drover-codex-rollouts-test-a drover-codex-rollouts-test-b)))))))

(ert-deftest drover-codex-rollouts-test-long-session-meta ()
  "A first record longer than the window still tells the session's directory."
  (drover-codex-rollouts-test-with
    (let ((project (expand-file-name "work/" home)))
      (drover-fixture-codex drover-codex-rollouts-test-a project
                            :instructions (* 2 drover-transcript-window))
      (drover-codex-rollouts-test-scan)
      (let ((session (drover-find 'codex drover-codex-rollouts-test-a)))
        (should (equal (drover-session-directory session) project))
        (should (eql (drover-session-created session) 1790000000.0))
        ;; Its git branch, past the instructions, is out of the window.
        (should-not (drover-session-branch session))))))

(ert-deftest drover-codex-rollouts-test-names ()
  "The name Codex gave a conversation last is its title, read as it is appended."
  (drover-codex-rollouts-test-with
    (let ((project (expand-file-name "work/" home)))
      (drover-fixture-codex drover-codex-rollouts-test-a project)
      (drover-fixture-codex drover-codex-rollouts-test-b project :prompt "Other")
      (drover-fixture-codex-name drover-codex-rollouts-test-a "Export to CSV")
      (drover-codex-rollouts-test-scan)
      (should (equal (drover-session-title (drover-find 'codex drover-codex-rollouts-test-a)) "Export to CSV"))
      (should (equal (drover-session-title (drover-find 'codex drover-codex-rollouts-test-b)) "Other"))
      (let ((changes nil))
        (cl-letf* ((changed (symbol-function 'drover-backend-changed))
                   ((symbol-function 'drover-backend-changed)
                    (lambda (&rest arguments) (push arguments changes) (apply changed arguments))))
          (drover-fixture-codex-name drover-codex-rollouts-test-a "CSV export")
          (drover-codex-rollouts-test-scan))
        ;; Only the conversation renamed is told.
        (should (equal changes `((codex ,drover-codex-rollouts-test-a)))))
      (should (equal (drover-session-title (drover-find 'codex drover-codex-rollouts-test-a)) "CSV export")))))

(ert-deftest drover-codex-rollouts-test-archived ()
  "Rollouts Codex archived are the archived sessions, not listed live."
  (drover-codex-rollouts-test-with
    (let ((project (expand-file-name "work/" home)))
      (drover-fixture-codex drover-codex-rollouts-test-a project)
      (drover-fixture-codex drover-codex-rollouts-test-b project :archived t)
      (drover-codex-rollouts-test-scan)
      (should (equal (drover-codex-rollouts-test-ids) (list drover-codex-rollouts-test-a)))
      (drover-set-show-archived t)
      (unwind-protect
          (let ((archived (drover-archived-sessions)))
            (should (equal (mapcar #'drover-session-id archived) (list drover-codex-rollouts-test-b)))
            (should (drover-session-archived (car archived))))
        (drover-set-show-archived nil)))))

(ert-deftest drover-codex-rollouts-test-kept-between-sessions ()
  "A new Emacs finds the conversations it kept, read again or not."
  (drover-codex-rollouts-test-with
    (let ((project (expand-file-name "work/" home)))
      (drover-fixture-codex drover-codex-rollouts-test-a project)
      (drover-codex-rollouts-test-scan)
      (drover-transcript-save drover-codex-rollouts--index t)
      (let ((drover-codex-rollouts--index (drover-codex-rollouts--make-index)))
        (drover-transcript-load drover-codex-rollouts--index)
        (drover-index-refresh)
        (should (equal (drover-codex-rollouts-test-ids) (list drover-codex-rollouts-test-a)))
        (should (drover-find 'codex drover-codex-rollouts-test-a))
        (drover-codex-rollouts--recap (drover-find 'codex drover-codex-rollouts-test-a)
                                      (lambda (recap) (should-not (plist-get recap :failure))))
        (drover-codex-rollouts-test-scan)
        (should (drover-find 'codex drover-codex-rollouts-test-a))))))

(ert-deftest drover-codex-rollouts-test-first-reply ()
  "The reply to the first prompt is the agent's last message before the second prompt."
  (drover-codex-rollouts-test-with
    (let* ((project (expand-file-name "work/" home))
           (file (drover-fixture-codex drover-codex-rollouts-test-a project :reply "Sam asks which stopgap.")))
      ;; A single prompt yet: its turn tells the reply.
      (should-not (drover-codex-first-reply file))
      (drover-fixture-write file (list (drover-fixture-codex-event 1790000100.0 "user_message" :message "post it" :images [])
                                       (drover-fixture-codex-message 1790000100.0 "user" "post it")
                                       (drover-fixture-codex-message 1790000110.0 "assistant" "Posted."))
                            t)
      (should (equal (drover-codex-first-reply file) "Sam asks which stopgap."))
      (drover-codex-rollouts-test-scan)
      (should (equal (drover-codex-rollouts--first-reply (drover-find 'codex drover-codex-rollouts-test-a))
                     "Sam asks which stopgap."))
      ;; A second prompt past what is read: none, for good.
      (let ((drover-codex--first-turn-head 600))
        (should (eq (drover-codex-first-reply file) 'none))))))

(ert-deftest drover-codex-rollouts-test-non-interactive-and-subagents ()
  "Sessions `codex exec' ran are left out unless asked; subagents name their parent."
  (drover-codex-rollouts-test-with
    (let ((project (expand-file-name "work/" home))
          (exec "019f0000-0000-7000-8000-0000000000e0")
          (child "019f0000-0000-7000-8000-0000000000c0"))
      (drover-fixture-codex drover-codex-rollouts-test-a project)
      (drover-fixture-codex exec project :source "exec")
      (drover-fixture-codex child project :parent drover-codex-rollouts-test-a)
      (drover-codex-rollouts-test-scan)
      (should (equal (drover-codex-rollouts-test-ids) (list drover-codex-rollouts-test-a child)))
      (should (equal (drover-session-parent (drover-find 'codex child)) drover-codex-rollouts-test-a))
      (let ((drover-codex-include-non-interactive t))
        (drover-index-refresh)
        (should (member exec (drover-codex-rollouts-test-ids)))))))

(ert-deftest drover-codex-rollouts-test-recap ()
  "The recap of a Codex conversation tells its prompt, reply and patches."
  (drover-codex-rollouts-test-with
    (let ((project (expand-file-name "work/" home))
          (recap nil))
      (drover-fixture-codex drover-codex-rollouts-test-a project)
      (drover-codex-rollouts-test-scan)
      (drover-recap (drover-find 'codex drover-codex-rollouts-test-a) (lambda (value) (setq recap value)))
      (should (equal recap '(:prompt "Add the export command" :reply "The export command writes CSV."
                                     :changes (("src/export.rs" 2 1) ("src/csv.rs" 1 0)) :error nil))))))

(ert-deftest drover-codex-rollouts-test-front-end-wins ()
  "A Codex conversation an agent-shell shell follows is the shell's; it opens there."
  (drover-codex-rollouts-test-with
    (let* ((project (expand-file-name "work/" home))
           (shell (drover-session-create :backend 'shell :id "shell-1" :title "Shell"
                                         :engine 'codex :engine-id drover-codex-rollouts-test-a))
           (shells nil)
           (opened nil))
      (drover-fixture-codex drover-codex-rollouts-test-a project)
      (drover-fixture-codex drover-codex-rollouts-test-b project)
      (drover-test-register-simple 'shell (lambda () shells)
                                   :open (lambda (session _) (push (drover-session-id session) opened)))
      (drover-codex-rollouts-test-scan)
      (let ((record (drover-find 'codex drover-codex-rollouts-test-a)))
        (drover-index)
        (setq shells (list shell))
        (drover-backend-changed 'shell)
        (drover-changed-now)
        (should (drover-index-incremental-p))
        (should (equal (sort (mapcar #'drover-session-id (drover-index-sessions)) #'string<)
                       (list drover-codex-rollouts-test-b "shell-1")))
        (drover-open record)
        (should (equal opened '("shell-1")))))))

(ert-deftest drover-codex-rollouts-test-open-resumes ()
  "Opening a closed Codex conversation resumes it in its directory."
  (drover-codex-rollouts-test-with
    (let ((project (expand-file-name "work/" home))
          (resumed nil))
      (drover-fixture-codex drover-codex-rollouts-test-a project)
      (drover-codex-rollouts-test-scan)
      (drover-register-resumer 'codex 'agent-shell (lambda (id directory) (push (list id directory) resumed)))
      (drover-open (drover-find 'codex drover-codex-rollouts-test-a))
      (should (equal resumed `((,drover-codex-rollouts-test-a ,project)))))))

(ert-deftest drover-codex-rollouts-test-archive-without-cli ()
  "Without the Codex CLI, drover archives Codex conversations itself, and cannot delete them."
  (drover-codex-rollouts-test-with
    (drover-test-with-state
      (let ((project (expand-file-name "work/" home)))
        (drover-fixture-codex drover-codex-rollouts-test-a project)
        (drover-codex-rollouts-test-scan)
        (let ((session (drover-find 'codex drover-codex-rollouts-test-a)))
          (should-not (drover-supports-p session :archive))
          (should-not (drover-supports-p session :delete))
          (should (drover-archivable-p session))
          (drover-archive session)
          (should (assoc (cons 'codex drover-codex-rollouts-test-a) (drover--archive)))
          (should-not (drover-sessions))
          (drover-unarchive (drover-find 'codex drover-codex-rollouts-test-a))
          (should (equal (drover-codex-rollouts-test-ids) (list drover-codex-rollouts-test-a))))))))

(ert-deftest drover-codex-rollouts-test-archive-with-cli ()
  "With the Codex CLI, archiving, restoring and deleting are its commands, run without waiting.
Deleting forces it: drover asked already, and the CLI refuses to delete
without a terminal to ask in otherwise, as its version 0.166 does."
  (drover-codex-rollouts-test-with
    (let* ((project (expand-file-name "work/" home))
           (log (expand-file-name "codex.log" home))
           (script (drover-test-program (expand-file-name "bin/codex" home)
                                        (format "echo \"$@\" >> %s\n[ \"$1\" != unarchive ]\n"
                                                (shell-quote-argument log))))
           (drover-codex-program script))
      (drover-fixture-codex drover-codex-rollouts-test-a project)
      (drover-codex-rollouts-test-scan)
      (let ((session (drover-find 'codex drover-codex-rollouts-test-a))
            (warnings nil))
        (should (equal (drover-codex-rollouts-command "archive" drover-codex-rollouts-test-a)
                       (list script "archive" drover-codex-rollouts-test-a)))
        (should (equal (drover-codex-rollouts-command "delete" drover-codex-rollouts-test-a "--force")
                       (list script "delete" "--force" drover-codex-rollouts-test-a)))
        (should (drover-supports-p session :archive))
        (cl-letf (((symbol-function 'drover-warn)
                   (lambda (format &rest args) (push (apply #'format-message format args) warnings))))
          (drover-archive session)
          (drover-codex-rollouts--unarchive session)
          (drover-codex-rollouts--delete session)
          (should (drover-test-wait-commands)))
        ;; Not in drover's archive: Codex's.
        (should-not (drover--archive))
        ;; The three ran at once, in any order.
        (should (equal (sort (split-string (with-temp-buffer (insert-file-contents log) (buffer-string))
                                           "\n" t)
                             #'string<)
                       (mapcar (lambda (command) (concat command " " drover-codex-rollouts-test-a))
                               '("archive" "delete --force" "unarchive"))))
        (should (equal (length warnings) 1))
        (should (string-match-p "\\`Codex could not unarchive" (car warnings)))))))

(ert-deftest drover-codex-rollouts-test-delete-older-cli ()
  "A Codex CLI too old to know --force deletes without it; another refusal is told.
The deletion is confirmed once the CLI ran, a refusal with what it said."
  (drover-codex-rollouts-test-with
    (let* ((project (expand-file-name "work/" home))
           (log (expand-file-name "codex.log" home))
           (drover-codex-program
            (drover-test-program (expand-file-name "bin/codex" home)
                                 (format (concat "echo \"$@\" >> %s\n"
                                                 "if [ \"$2\" = --force ]; then\n"
                                                 "  echo \"error: unexpected argument '--force' found\" >&2; exit 2\nfi\n"
                                                 "[ \"$2\" != %s ]\n")
                                         (shell-quote-argument log) drover-codex-rollouts-test-b)))
           (warnings nil)
           (outcomes nil))
      (drover-fixture-codex drover-codex-rollouts-test-a project)
      (drover-fixture-codex drover-codex-rollouts-test-b project :start 1790000100.0)
      (drover-codex-rollouts-test-scan)
      (cl-letf (((symbol-function 'drover-warn)
                 (lambda (format &rest args) (push (apply #'format-message format args) warnings))))
        (drover-codex-rollouts--delete (drover-find 'codex drover-codex-rollouts-test-a)
                                       (lambda () (push 'deleted outcomes))
                                       (lambda (message) (push message outcomes)))
        (should-not outcomes)
        (should (drover-test-wait-commands))
        (should (equal (split-string (with-temp-buffer (insert-file-contents log) (buffer-string)) "\n" t)
                       (list (concat "delete --force " drover-codex-rollouts-test-a)
                             (concat "delete " drover-codex-rollouts-test-a))))
        (should-not warnings)
        (should (equal outcomes '(deleted)))
        ;; Refused once run without --force, it is told, and not run again.
        (delete-file log)
        (setq outcomes nil)
        (drover-codex-rollouts--delete (drover-find 'codex drover-codex-rollouts-test-b)
                                       (lambda () (push 'deleted outcomes))
                                       (lambda (message) (push message outcomes)))
        (should (drover-test-wait-commands))
        (should (equal (split-string (with-temp-buffer (insert-file-contents log) (buffer-string)) "\n" t)
                       (list (concat "delete --force " drover-codex-rollouts-test-b)
                             (concat "delete " drover-codex-rollouts-test-b))))
        (should-not warnings)
        (should (equal outcomes '("exit status 1")))
        ;; Asked with no one to tell, it warns.
        (drover-codex-rollouts--delete (drover-find 'codex drover-codex-rollouts-test-b))
        (should (drover-test-wait-commands))
        (should (equal (length warnings) 1))
        (should (string-match-p "\\`Codex could not delete" (car warnings)))))))

(ert-deftest drover-codex-rollouts-test-delete-subagents ()
  "Deleting a conversation deletes its subagents' conversations then, and theirs.
Guardian's reviews among them, one after the other, once it is gone;
another conversation's stay.  As any session of Codex deleted does,
whatever its front end (see `drover-recorded-deleted').  A refusal is
told, and without the CLI they stay, which is told."
  (drover-codex-rollouts-test-with
    (let* ((project (expand-file-name "work/" home))
           (log (expand-file-name "codex.log" home))
           (a drover-codex-rollouts-test-a)
           (b drover-codex-rollouts-test-b)
           (spawned "019f0000-0000-7000-8000-0000000000c1")
           (review "019f0000-0000-7000-8000-0000000000c2")
           (nested "019f0000-0000-7000-8000-0000000000c3")
           (refused "019f0000-0000-7000-8000-0000000000c4")
           (taken "019f0000-0000-7000-8000-0000000000c5")
           (drover-codex-program
            (drover-test-program (expand-file-name "bin/codex" home)
                                 (format "echo \"$@\" >> %s\n[ \"$3\" != %s ]\n"
                                         (shell-quote-argument log) refused)))
           (warnings nil)
           (messages nil))
      (drover-fixture-codex a project :prompt "Parent A")
      (drover-fixture-codex spawned project :parent a :start 1790000010.0)
      (drover-fixture-codex review project :parent a :guardian t :start 1790000020.0)
      (drover-fixture-codex nested project :parent spawned :guardian t :start 1790000030.0)
      (drover-fixture-codex b project :prompt "Parent B" :start 1790000100.0)
      (drover-fixture-codex refused project :parent b :guardian t :start 1790000110.0)
      (drover-fixture-codex taken project :parent b :guardian t :start 1790000120.0)
      (drover-codex-rollouts-test-scan)
      (should (equal (drover-session-parent (drover-find 'codex review)) a))
      (should (equal (sort (drover-codex-rollouts-descendants a) #'string<) (list spawned review nested)))
      (cl-letf (((symbol-function 'drover-warn)
                 (lambda (format &rest args) (push (apply #'format-message format args) warnings)))
                ((symbol-function 'drover-message)
                 (lambda (format &rest args) (push (apply #'format-message format args) messages))))
        (drover-delete-session (drover-find 'codex a))
        (should (drover-test-wait-commands))
        (let ((deleted (mapcar (lambda (line) (car (last (split-string line))))
                               (split-string (with-temp-buffer (insert-file-contents log) (buffer-string))
                                             "\n" t))))
          ;; The conversation first, then each under it, below its parent.
          (should (equal (car deleted) a))
          (should (equal (sort (copy-sequence (cdr deleted)) #'string<) (list spawned review nested)))
          (should (< (seq-position deleted spawned) (seq-position deleted nested))))
        (should-not warnings)
        (should (equal messages '("Codex deleted the 3 subagent conversations of Parent A")))
        ;; One refused: told, with what went wrong.
        (delete-file log)
        (setq messages nil)
        (drover-delete-session (drover-find 'codex b))
        (should (drover-test-wait-commands))
        (should-not messages)
        (should (equal warnings
                       '("Codex could not delete 1 of the 2 subagent conversations of Parent B: exit status 1")))
        ;; Without the CLI, they stay, and it is told, its quotes as the
        ;; echo area shows them, curved or not.
        (setq warnings nil)
        (let ((drover-codex-program (expand-file-name "no-codex" home)))
          (drover-codex-rollouts-delete-subagents a "Parent A"))
        (should (equal warnings
                       (list (format-message "The 3 subagent conversations of Parent A stay: the Codex CLI, `drover-codex-program', deletes them, and is not found"))))))))

;;;; Turns ended and context

(defun drover-codex-rollouts-test-since (time)
  "Make TIME when drover first read Codex's rollouts."
  (puthash (list drover-codex-rollouts--name) (float time) (drover-transcript--seen-table)))

(defun drover-codex-rollouts-test-state (id)
  "Return (STATUS SINCE DETAIL) of conversation ID as listed."
  (let ((session (drover-find 'codex id)))
    (list (drover-session-status session) (drover-session-since session) (drover-session-detail session))))

(ert-deftest drover-codex-rollouts-test-front-end-saw ()
  "A turn the user saw in a front end is seen once the front end lets it go.
As for Claude Code's conversations: a front end following the
conversation reports it idle once its turn was seen."
  (drover-codex-rollouts-test-with
    (let* ((start (+ (ffloor (float-time)) 10000))
           (project (expand-file-name "work/" home))
           (id drover-codex-rollouts-test-a)
           (following nil))
      (drover-fixture-codex id project :start start)
      (drover-codex-rollouts-test-since (- start 100))
      (drover-codex-rollouts-test-scan)
      (cl-flet ((shell () (drover-session-create :backend 'shell :id "shell-1" :status 'idle
                                                 :engine 'codex :engine-id id)))
        (drover-test-register-simple 'shell (lambda () (and following (list (shell))))
                                     :session (lambda (_id) (and following (shell))))
        (drover-index)
        (should (eq (drover-session-status (drover-index-session (cons 'codex id))) 'done))
        ;; A shell follows it, its turn seen, then lets it go.
        (setq following t)
        (drover-backend-changed 'shell "shell-1")
        (drover-changed-now)
        (setq following nil)
        (drover-backend-changed 'shell "shell-1")
        (drover-changed-now)
        (should (eq (drover-session-status (drover-index-session (cons 'codex id))) 'idle))))))

(ert-deftest drover-codex-rollouts-test-turn-ended ()
  "A turn that completed unseen is done, one ending in an error failed, until seen.
One the user interrupted, or cut in the middle, is idle; a turn of
`codex exec' is idle too, its reply gone to its program."
  (drover-codex-rollouts-test-with
    (let* ((start (+ (ffloor (float-time)) 10000))
           (project (expand-file-name "work/" home))
           (id drover-codex-rollouts-test-a)
           (file (drover-fixture-codex id project :start start)))
      (drover-codex-rollouts-test-since (- start 100))
      (drover-codex-rollouts-test-scan)
      ;; Its newest event is the agent's message: done.
      (should (equal (drover-codex-rollouts-test-state id) (list 'done (+ start 5) nil)))
      (drover-mark-seen (drover-find 'codex id))
      (drover-changed-now)
      (should (equal (drover-codex-rollouts-test-state id) '(idle nil nil)))
      (cl-flet ((turn (time &rest events)
                  (drover-fixture-write file (cons (drover-fixture-codex-event time "user_message" :message "Go on")
                                                   events)
                                        t)
                  (drover-codex-rollouts-test-scan)
                  (drover-codex-rollouts-test-state id)))
        (should (equal (turn (+ start 100)
                             (drover-fixture-codex-event (+ start 101) "agent_message" :message "Done.")
                             (drover-fixture-codex-tokens (+ start 101))
                             (drover-fixture-codex-event (+ start 102) "task_complete" :last_agent_message "Done."))
                       (list 'done (+ start 102) nil)))
        (should (equal (turn (+ start 200)
                             (drover-fixture-codex-event (+ start 201) "error" :message "stream disconnected"))
                       (list 'failed (+ start 201) "stream disconnected")))
        (should (equal (turn (+ start 300)
                             (drover-fixture-codex-event (+ start 301) "turn_aborted" :reason "interrupted"))
                       '(idle nil nil)))
        (should (equal (turn (+ start 400)
                             (drover-fixture-line :timestamp (drover-fixture-time (+ start 401))
                                                  :type "response_item"
                                                  :payload (list :type "function_call" :name "shell"
                                                                 :arguments "{}" :call_id "c1")))
                       '(idle nil nil)))
        ;; As a newer Codex records an agent's message, completed.
        (should (equal (turn (+ start 500)
                             (drover-fixture-codex-event (+ start 501) "item_completed"
                                                         :item (list :type "AgentMessage" :id "m1")))
                       (list 'done (+ start 501) nil))))
      ;; A turn of `codex exec': idle.
      (let ((drover-codex-include-non-interactive t))
        (drover-fixture-codex drover-codex-rollouts-test-b project :start start :source "exec")
        (drover-codex-rollouts-test-scan)
        (should (eq (drover-session-status (drover-find 'codex drover-codex-rollouts-test-b)) 'idle))))))

(ert-deftest drover-codex-rollouts-test-flood-guard ()
  "Turns ended before drover first read the rollouts count as seen."
  (drover-codex-rollouts-test-with
    (drover-fixture-codex drover-codex-rollouts-test-a (expand-file-name "work/" home))
    (drover-codex-rollouts--start)
    (drover-transcript-stop drover-codex-rollouts--index)
    (drover-codex-rollouts-test-scan)
    (should (eq (drover-session-status (drover-find 'codex drover-codex-rollouts-test-a)) 'idle))
    (should (<= (- (float-time) 60) (drover-transcript-seen-since drover-codex-rollouts--name) (float-time)))))

(ert-deftest drover-codex-rollouts-test-context ()
  "The context is the newest count of tokens' last request, against the window Codex gives the model.
The window the count tells, else the models cache's, the share Codex
fills of it; the provider is the one the session names, OpenAI as
OpenCode shows it; and no prompt cache, OpenAI telling no lifetime."
  (drover-codex-rollouts-test-with
    (drover-test-write (expand-file-name "models_cache.json" drover-codex-home)
                       (replace-regexp-in-string
                        "\"display_name\": \"GPT-5.5\","
                        "\"display_name\": \"GPT-5.5\", \"context_window\": 272000, \"effective_context_window_percent\": 95,"
                        drover-test-codex-models-cache t t))
    (let* ((project (expand-file-name "work/" home))
           (id drover-codex-rollouts-test-a)
           (file (drover-fixture-codex id project)))
      (drover-codex-rollouts-test-scan)
      (let ((session (drover-find 'codex id)))
        (should-not (drover-session-context-tokens session))
        (should (equal (drover-session-provider-name session) "OpenAI"))
        (should (equal (drover-session-provider session) (cdr (assoc "\\`openai\\'" opencode-provider-icons)))))
      (drover-fixture-write file (list (drover-fixture-codex-tokens 1790000010.0 :input 30000 :output 400)) t)
      (drover-codex-rollouts-test-scan)
      (let ((session (drover-find 'codex id)))
        (should (equal (list (drover-session-context-tokens session) (drover-session-context-limit session))
                       '(30400 258400)))
        (should-not (drover-session-cache-expires session))
        (should-not (drover-session-shown-cache-fraction session)))
      (drover-fixture-write file (list (drover-fixture-codex-tokens 1790000020.0 :input 50000 :output 100
                                                                   :window 300000))
                            t)
      (drover-codex-rollouts-test-scan)
      (should (equal (drover-session-context-limit (drover-find 'codex id)) 300000))
      (should (equal (drover-session-context-tokens (drover-find 'codex id)) 50100))
      (should (equal (plist-get (drover-recorded-run 'codex id) :context-tokens) 50100))
      ;; Read whole, the same.
      (let ((data (drover-codex-rollouts--read file (file-attributes file) nil)))
        (should (equal (list (plist-get data :context) (plist-get data :context-window)
                             (plist-get data :provider-id))
                       '(50100 300000 "openai")))))))

(ert-deftest drover-codex-rollouts-test-prints-in-proportion ()
  "The index of rollouts prints in proportion to the conversations it read.
Emacs prints a value whole in an error's data, or as `format' does: an
entry or a record leading back to the index would print it all again."
  (drover-codex-rollouts-test-with
    (dotimes (i 100)
      (drover-fixture-codex (format "019f0000-0000-7000-8000-%012d" i)
                            (expand-file-name (format "work/p%d/" (% i 7)) home)
                            :prompt (format "Prompt %d" i)))
    (drover-codex-rollouts-test-scan)
    (should (= (length (drover-sessions)) 100))
    (dolist (session (drover-sessions))
      (drover-transcript-mark-seen drover-codex-rollouts--name (drover-session-id session)))
    (drover-test-prints-in-proportion
     100 (list (cons "an entry" (car (hash-table-values (drover-transcript-index-entries
                                                          drover-codex-rollouts--index))))
               (cons "a record" (drover-find 'codex "019f0000-0000-7000-8000-000000000001"))))))

(ert-deftest drover-codex-rollouts-test-registered-anew ()
  "Installed again, or its file loaded again, the backend takes this file's properties."
  (drover-codex-rollouts-test-with
    (let ((index drover-codex-rollouts--index)
          (stale (lambda ()
                   (drover-register-backend 'codex :label "Codex" :recorded '(codex)
                                            :sessions #'drover-codex-rollouts--sessions))))
      (funcall stale)
      (should-not (drover-backend-property 'codex :recorded-times))
      (drover-codex-rollouts-install 'other)
      (should (eq (drover-backend-property 'codex :recorded-times) #'drover-codex-rollouts--times))
      (should (equal drover-codex-rollouts--users '(other test)))
      (should (eq drover-codex-rollouts--index index))
      (drover-codex-rollouts-uninstall 'other)
      (funcall stale)
      (load "drover-codex-rollouts" nil t)
      (should (eq (drover-backend-property 'codex :recorded-times) #'drover-codex-rollouts--times))
      (should (eq drover-codex-rollouts--index index)))))

(provide 'drover-codex-rollouts-test)
;;; drover-codex-rollouts-test.el ends here
