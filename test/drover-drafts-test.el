;;; drover-drafts-test.el --- Tests for the drafts of messages agents write  -*- lexical-binding: t; -*-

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

;; The drafts of `drover-drafts' on the fake backend: written and
;; changed through the tools of `drover-anvil', kept across a restart,
;; locked by the user's approval, given in Emacs or by a prompt, edited
;; by the user in a buffer of their own, and sent by the user or by the
;; agent, through senders the tests stand in for, the session told how
;; a draft the user sent went.

;;; Code:

(require 'ert)
(require 'drover-test-helpers)
;; Its fixtures: the caller of the tools.
(require 'drover-anvil-test)
(require 'drover-drafts)

;;;; Fixtures

(defvar drover-drafts-test-sent nil
  "The drafts the test's sender was given, newest first.")

(defvar drover-drafts-test-outcome '(:link "https://x.slack.com/archives/C1/p1795000000000001")
  "What the test's sender answers, or a function of the draft returning it.")

(defun drover-drafts-test-sender (draft callback)
  "Send DRAFT as the tests do: note it, and call CALLBACK with the outcome."
  (push draft drover-drafts-test-sent)
  (funcall callback (if (functionp drover-drafts-test-outcome)
                        (funcall drover-drafts-test-outcome draft)
                      drover-drafts-test-outcome)))

(defmacro drover-drafts-test-with (&rest body)
  "Run BODY with the tools called by the fake session me, whose drafts are fresh.
me's conversation is conv-me; other is a session drover knows."
  (declare (indent 0) (debug t))
  `(drover-anvil-test-with (list (drover-test-session "me" :engine 'fake :engine-id "conv-me" :status 'working)
                                 (drover-test-session "other" :engine 'fake :engine-id "conv-other"))
                           "me"
     (let ((drover-drafts--table nil)
           (drover-drafts--submitted nil)
           (drover-drafts-hosts nil)
           (drover-drafts-senders '((slack . drover-drafts-test-sender) (email . drover-drafts-test-sender)))
           (drover-drafts-test-sent nil)
           (drover-drafts-test-outcome drover-drafts-test-outcome)
           (drover-drafts-changed-hook (default-value 'drover-drafts-changed-hook)))
       ,@body)))

(defun drover-drafts-test-me ()
  "Return the key of the drafts of the session me."
  (drover-drafts--key (drover-index-session '(fake . "me"))))

(defun drover-drafts-test-create (&rest arguments)
  "Return the answer of drover-draft-create given ARGUMENTS, a Slack message by default."
  (drover-anvil-test-json
   (apply #'drover-anvil--tool-draft-create
          (or arguments (list "slack" "Hi there\n- one\n- two" "https://x.slack.com/archives/C1/p1795000000000001")))))

(defun drover-drafts-test-refusal (function &rest arguments)
  "Return why FUNCTION, a tool, given ARGUMENTS is refused."
  (cadr (should-error (apply function arguments))))

(defun drover-drafts-test-notices ()
  "Return the texts of the notices pending for the session me."
  (mapcar (lambda (notice) (plist-get notice :text)) (drover-notices-pending '(fake . "conv-me"))))

(defun drover-drafts-test-answer (text)
  "Return the answer of a job of a tool, TEXT, settled at once."
  (if (stringp text) (drover-anvil-test-json text) (ert-fail (format "Not settled: %S" text))))

;;;; Writing drafts

(ert-deftest drover-drafts-test-create-and-keep ()
  "A draft is numbered, kept for its conversation, told whole, and read again after a restart."
  (drover-drafts-test-with
    (let ((first (drover-drafts-test-create))
          (second (drover-drafts-test-create "email" "Hello Ann" nil nil nil "ann@example.com" nil nil "Lunch")))
      (should (equal (alist-get 'number first) 1))
      (should (equal (alist-get 'status first) "draft"))
      (should (equal (alist-get 'to first) '((channel . "C1") (thread_ts . "1795000000.000001")
                                              (link . "https://x.slack.com/archives/C1/p1795000000000001"))))
      (should (equal (alist-get 'text first) "Hi there\n- one\n- two"))
      (should (string-match-p "write nothing of its text" (alist-get 'note first)))
      (should (equal (alist-get 'number second) 2))
      (should (equal (alist-get 'to second) '((to . "ann@example.com") (subject . "Lunch")))))
    (let ((key (drover-drafts-test-me)))
      (should (equal key '(fake . "conv-me")))
      (should (file-exists-p (drover-drafts-file)))
      ;; Being sent as Emacs stopped: approved again, with what may have happened.
      (drover-drafts--put key 1 :status 'sending)
      (drover-drafts--save)
      (setq drover-drafts--table nil)
      (let ((draft (drover-drafts-get key 1)))
        (should (eq (plist-get draft :status) 'approved))
        (should (string-match-p "look whether it went" (plist-get draft :error))))
      (should (equal (plist-get (drover-drafts-get key 2) :text) "Hello Ann"))
      ;; The list read, by the tool.
      (let ((answer (drover-anvil-test-json (drover-anvil--tool-draft-list))))
        (should (equal (alist-get 'count answer) 2))))))

(ert-deftest drover-drafts-test-where-it-goes ()
  "Where a draft goes is checked, and read from Slack's links."
  (should (equal (drover-drafts-slack-link "https://x.slack.com/archives/C0CJD4DCZQT/p1794960733900739?thread_ts=1794941100.534689&cid=C0CJD4DCZQT")
                 '(:channel "C0CJD4DCZQT" :thread "1794941100.534689")))
  (should (equal (drover-drafts-slack-link "https://x.slack.com/archives/D0AQZK0THM1")
                 '(:channel "D0AQZK0THM1" :thread nil)))
  (should (equal (drover-drafts-slack-link "https://mongodb.slack.com/team/U05UV3PP2UW")
                 '(:channel "U05UV3PP2UW")))
  (should-not (drover-drafts-slack-link "https://example.com/archives/C1"))
  (should (plist-get (drover-drafts-check-to 'slack '(:link "https://x.slack.com/team/U05UV3PP2UW")) :dm))
  (should-not (plist-get (drover-drafts-check-to 'slack '(:channel "#general")) :dm))
  (should (equal (plist-get (drover-drafts-check-to 'email '(:reply "<abc@x.com>")) :reply) "abc@x.com"))
  (drover-drafts-test-with
    (should (string-match-p "Name where it goes" (drover-drafts-test-refusal #'drover-anvil--tool-draft-create "slack" "Hi")))
    (should (string-match-p "no link to a Slack" (drover-drafts-test-refusal #'drover-anvil--tool-draft-create "slack" "Hi" "https://example.com/x")))
    (should (string-match-p "needs a subject" (drover-drafts-test-refusal #'drover-anvil--tool-draft-create "email" "Hi" nil nil nil "a@b.c")))
    (should (string-match-p "kind must be" (drover-drafts-test-refusal #'drover-anvil--tool-draft-create "fax" "Hi")))
    (should (string-match-p "needs a text" (drover-drafts-test-refusal #'drover-anvil--tool-draft-create "slack" " " nil "C1")))
    ;; A caller its client does not name has no drafts.
    (let ((anvil-server-request-meta nil))
      (should (string-match-p "names no session" (drover-drafts-test-refusal #'drover-anvil--tool-draft-list))))))

;;;; Who changes a draft

(ert-deftest drover-drafts-test-agent-changes ()
  "The agent changes its draft until the user approves it, edits it, or is editing it."
  (drover-drafts-test-with
    (drover-drafts-test-create)
    (let ((key (drover-drafts-test-me)))
      (let ((answer (drover-anvil-test-json (drover-anvil--tool-draft-update 1 "Shorter"))))
        (should (equal (alist-get 'text answer) "Shorter"))
        (should (equal (alist-get 'revision answer) 2)))
      ;; Where it goes alone, the text kept.
      (let ((answer (drover-anvil-test-json (drover-anvil--tool-draft-update "#1" nil nil "C9"))))
        (should (equal (alist-get 'to answer) '((channel . "C9"))))
        (should (equal (alist-get 'text answer) "Shorter")))
      ;; The user edits it: told once, and the agent's next change is refused with the text.
      (drover-drafts-edit-text key 1 "Shorter, by me")
      (drover-drafts-edit-text key 1 "Shorter, by me again")
      (should (equal (seq-count (lambda (text) (string-match-p "The user edited draft #1" text))
                                (drover-drafts-test-notices))
                     1))
      (let ((why (drover-drafts-test-refusal #'drover-anvil--tool-draft-update 1 "Mine")))
        (should (string-match-p "changed draft #1 since you read it" why))
        (should (string-search "as JSON: \"Shorter, by me again\"" why)))
      ;; Refused once, it reads as seen: the agent changes the text as it is.
      (should (equal (alist-get 'text (drover-anvil-test-json (drover-anvil--tool-draft-update 1 "Mine, merged")))
                     "Mine, merged"))
      ;; Someone editing it: refused.
      (drover-drafts-editing key 1 "reaver:edit" t)
      (should (string-match-p "editing draft #1 now" (drover-drafts-test-refusal #'drover-anvil--tool-draft-update 1 "No")))
      (drover-drafts-editing key 1 "reaver:edit" nil)
      ;; Approved: locked, for the agent, not for the user.
      (drover-drafts-approve key 1 t)
      (should (seq-some (lambda (text) (string-match-p "approved draft #1" text)) (drover-drafts-test-notices)))
      (should (string-match-p "locks it" (drover-drafts-test-refusal #'drover-anvil--tool-draft-update 1 "No")))
      (drover-drafts-edit-text key 1 "Final words")
      (should (eq (plist-get (drover-drafts-get key 1) :status) 'approved))
      ;; Discarded by the agent.
      (drover-drafts-test-create)
      (should (equal (alist-get 'status (drover-anvil-test-json (drover-anvil--tool-draft-discard 2))) "discarded"))
      (should (string-match-p "was discarded" (drover-drafts-test-refusal #'drover-anvil--tool-draft-update 2 "x"))))))

;;;; Approval by a prompt

(ert-deftest drover-drafts-test-prompt-grammar ()
  "A prompt approves drafts when its first line says only that."
  (should (equal (drover-drafts-prompt-approves "send #3") '(3)))
  (should (equal (drover-drafts-prompt-approves "Post #3 and #4.") '(3 4)))
  (should (equal (drover-drafts-prompt-approves "send #3, #5 & #6\nthen stop") '(3 5 6)))
  (should (eq (drover-drafts-prompt-approves "send") 'one))
  (should (eq (drover-drafts-prompt-approves "send it now!") 'one))
  (should (eq (drover-drafts-prompt-approves "Go ahead") 'one))
  (should-not (drover-drafts-prompt-approves "send #3 but shorter"))
  (should-not (drover-drafts-prompt-approves "send it to Ann"))
  (should-not (drover-drafts-prompt-approves "don't send")))

(ert-deftest drover-drafts-test-approved-by-prompt ()
  "The user's prompt approves the drafts it names; what drover submits for an agent does not."
  (drover-drafts-test-with
    (drover-drafts-test-create)
    (drover-drafts-test-create)
    (let ((key (drover-drafts-test-me))
          (session (drover-index-session '(fake . "me"))))
      ;; Two wait: a prompt naming none approves none.
      (drover-note-sent-text session "go ahead")
      (should (eq (plist-get (drover-drafts-get key 1) :status) 'draft))
      ;; Named: approved, and told as by a prompt.
      (drover-note-sent-text session "send #2")
      (should (eq (plist-get (drover-drafts-get key 2) :status) 'approved))
      (should (eq (plist-get (drover-drafts-get key 2) :approval) 'prompt))
      (should-not (seq-some (lambda (text) (string-match-p "approved draft" text)) (drover-drafts-test-notices)))
      ;; One waits now: the bare word names it.
      (drover-note-sent-text session "send")
      (should (eq (plist-get (drover-drafts-get key 1) :status) 'approved))
      ;; Not the user's: an agent's prompt, delivered by drover.
      (drover-drafts-test-create)
      (let ((inhibit-interaction t))
        (drover-note-sent-text session "send #3"))
      (should (eq (plist-get (drover-drafts-get key 3) :status) 'draft)))))

(ert-deftest drover-drafts-test-approved-in-claude-code ()
  "A prompt typed in Claude Code's terminal approves through its hook's file, not one drover submitted."
  (drover-drafts-test-with
    (let* ((session (drover-test-session "cc" :engine 'claude-code :engine-id "abc-123"))
           (key (drover-drafts--key session))
           (file (expand-file-name "abc-123.jsonl" (drover-drafts-prompts-directory))))
      (drover-drafts-create session 'slack '(:channel "C1") "One")
      (drover-drafts-create session 'slack '(:channel "C1") "Two")
      (make-directory (drover-drafts-prompts-directory) t)
      ;; drover typed send #1 for an agent; the user typed send #2.
      (drover-drafts--note-submitted session "send #1")
      (with-temp-file file
        (insert (json-serialize `((prompt . "send #1") (at . ,(float-time)))) "\n"
                (json-serialize `((prompt . "send #2") (at . ,(float-time)))) "\n"))
      (drover-drafts-take-prompts session)
      (should (eq (plist-get (drover-drafts-get key 1) :status) 'draft))
      (should (eq (plist-get (drover-drafts-get key 2) :status) 'approved))
      (should-not (file-exists-p file)))))

;;;; Sending

(ert-deftest drover-drafts-test-agent-sends-what-was-approved ()
  "The agent sends a draft once approved, as it stands, and gets its link."
  (drover-drafts-test-with
    (drover-drafts-test-create)
    (let ((key (drover-drafts-test-me)))
      (should (string-match-p "has not approved draft #1"
                              (drover-drafts-test-refusal #'drover-anvil--tool-draft-send 1)))
      (should-not drover-drafts-test-sent)
      (drover-drafts-approve key 1 t)
      ;; The user's last edit goes with it.
      (drover-drafts-edit-text key 1 "Edited by the user")
      (let ((answer (drover-drafts-test-answer (drover-anvil--tool-draft-send 1))))
        (should (equal (alist-get 'outcome answer) "sent"))
        (should (equal (alist-get 'link answer) "https://x.slack.com/archives/C1/p1795000000000001")))
      (should (equal (plist-get (car drover-drafts-test-sent) :text) "Edited by the user"))
      (should (eq (plist-get (drover-drafts-get key 1) :status) 'sent))
      ;; Sent: locked, and not sent twice.
      (should (string-match-p "was sent" (drover-drafts-test-refusal #'drover-anvil--tool-draft-update 1 "x")))
      (should (string-match-p "was sent" (drover-drafts-test-refusal #'drover-anvil--tool-draft-send 1)))
      (should (length= drover-drafts-test-sent 1))
      ;; No notice of what the agent sent itself.
      (should-not (seq-some (lambda (text) (string-match-p "sent draft" text)) (drover-drafts-test-notices))))))

(ert-deftest drover-drafts-test-user-sends ()
  "The user sends a draft from Emacs: the session is told how it went."
  (drover-drafts-test-with
    (drover-drafts-test-create)
    (drover-drafts-test-create)
    (let ((key (drover-drafts-test-me))
          (results nil))
      (drover-drafts-act key 1 "send" nil (lambda (result) (push result results)))
      (should (eq (plist-get (car results) :status) 'sent))
      (should (seq-some (lambda (text) (string-match-p "The user sent draft #1: https://x.slack.com" text))
                        (drover-drafts-test-notices)))
      ;; A failure leaves it approved, its error told, to send again.
      (setq drover-drafts-test-outcome '(:failure "channel_not_found"))
      (let ((inhibit-message t))
        (drover-drafts-act key 2 "send" nil (lambda (result) (push result results))))
      (should (equal (car results) '(:failure "channel_not_found")))
      (let ((draft (drover-drafts-get key 2)))
        (should (eq (plist-get draft :status) 'approved))
        (should (equal (plist-get draft :error) "channel_not_found")))
      (should (seq-some (lambda (text) (string-match-p "Draft #2 did not go: channel_not_found" text))
                        (drover-drafts-test-notices))))))

(ert-deftest drover-drafts-test-sent-from-its-host ()
  "A draft goes from the host its kind goes from; without the remote layer, it says so."
  (drover-drafts-test-with
    (let ((drover-drafts-hosts '((slack . "Reaver")))
          (drover-host "core"))
      (drover-drafts-test-create)
      (let ((key (drover-drafts-test-me)))
        (should (equal (plist-get (drover-drafts-get key 1) :host) "reaver"))
        (cl-letf (((symbol-function 'featurep)
                   (let ((featurep (symbol-function 'featurep)))
                     (lambda (feature &rest more) (and (not (eq feature 'drover-remote)) (apply featurep feature more))))))
          (let ((inhibit-message t)
                (result nil))
            (drover-drafts-act key 1 "send" nil (lambda (outcome) (setq result outcome)))
            (should (string-match-p "goes from reaver" (plist-get result :failure)))))
        (should-not drover-drafts-test-sent))
      ;; Named with this host, it goes from here.
      (let ((drover-drafts-hosts '((slack . "core"))))
        (drover-drafts-test-create)
        (should-not (plist-get (drover-drafts-get (drover-drafts-test-me) 2) :host))))))

(ert-deftest drover-drafts-test-slack-command ()
  "A Slack draft goes through the Slack command, its text in a file, its permalink read back."
  (drover-drafts-test-with
    (let ((drover-drafts-senders '((slack . drover-drafts-slack-send)))
          (drover-drafts-slack-command '("slack-mcp" "send"))
          (ran nil))
      (cl-letf (((symbol-function 'drover-command-run)
                 (lambda (_name command callback &rest _)
                   (let ((file (cadr (member "--text-file" command))))
                     (push (list command (with-temp-buffer (insert-file-contents file) (buffer-string))) ran))
                   (funcall callback (list :exit 0 :output "{\"ok\": true, \"ts\": \"1.2\", \"permalink\": \"https://x.slack.com/archives/U1/p1\"}\n")))))
        (drover-drafts-test-create "slack" "Hi é\nline" "https://x.slack.com/team/U1")
        (drover-drafts-approve (drover-drafts-test-me) 1 t)
        (let ((answer (drover-drafts-test-answer (drover-anvil--tool-draft-send 1))))
          (should (equal (alist-get 'link answer) "https://x.slack.com/archives/U1/p1"))))
      (pcase-let ((`(,command ,text) (car ran)))
        (should (equal (seq-take command 6) '("slack-mcp" "send" "--channel" "U1" "--dm" "--text-file")))
        (should (equal text "Hi é\nline"))
        (should-not (file-exists-p (car (last command)))))
      ;; Slack refusing it, and a host without Slack.
      (should (equal (drover-drafts--slack-outcome '(:exit 1 :output "{\"ok\": false, \"error\": \"not_in_channel\"}"))
                     '(:failure "not_in_channel")))
      (let ((drover-drafts-slack-command nil)
            (result nil))
        (drover-drafts-slack-send '(:to (:channel "C1") :text "x") (lambda (outcome) (setq result outcome)))
        (should (string-match-p "has no Slack" (plist-get result :failure)))))))

;;;; The buffer editing a draft

(ert-deftest drover-drafts-test-edit-buffer ()
  "The user edits a draft in its buffer: the agent cannot change it meanwhile; saving keeps it; C-c C-c sends."
  (drover-drafts-test-with
    (drover-drafts-test-create)
    (let* ((key (drover-drafts-test-me))
           (session (drover-index-session '(fake . "me")))
           (buffer nil))
      (cl-letf (((symbol-function 'pop-to-buffer) (lambda (buffer &rest _) (set-buffer buffer)))
                ((symbol-function 'quit-windows-on) (lambda (&rest _) nil)))
        (with-temp-buffer
          (setq-local drover-drafts-at-point-function (lambda () (cons session 1)))
          (drover-drafts-edit)
          (setq buffer (current-buffer)))
        (with-current-buffer buffer
          (should (equal (buffer-string) "Hi there\n- one\n- two"))
          (goto-char (point-max))
          (insert "\n- three")
          (should (string-match-p "editing draft #1 now"
                                  (drover-drafts-test-refusal #'drover-anvil--tool-draft-update 1 "No")))
          (drover-drafts-edit-save)
          (should-not (buffer-modified-p))
          (should (equal (plist-get (drover-drafts-get key 1) :text) "Hi there\n- one\n- two\n- three"))
          (should (eq (plist-get (drover-drafts-get key 1) :by) 'user)))
        ;; The agent's change, once it read the user's, shows in the buffer left unmodified.
        (drover-anvil--tool-draft-get 1)
        (drover-anvil--tool-draft-update 1 "From the agent")
        (with-current-buffer buffer
          (should (equal (buffer-string) "From the agent"))
          (insert "Mine: ")
          (drover-drafts-edit-send))
        (should (equal (plist-get (car drover-drafts-test-sent) :text) "Mine: From the agent"))
        (should (eq (plist-get (drover-drafts-get key 1) :status) 'sent))
        (kill-buffer buffer)))))

(provide 'drover-drafts-test)
;;; drover-drafts-test.el ends here
