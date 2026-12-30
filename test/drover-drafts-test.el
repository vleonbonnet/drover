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
(require 'drover-drafts-mail)

;;;; Fixtures

(defvar mu4e-contexts)
(defvar mu4e-mu-binary)
(defvar mu4e-compose-pre-hook)
(defvar message-sent-hook)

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
           (drover-drafts--known nil)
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
      ;; Past the limit of its kind: refused.
      (let ((drover-drafts-text-limits '((slack . 5))))
        (should (string-match-p "5 at most" (cadr (should-error (drover-drafts-edit-text key 1 "Too long a text"))))))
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
  "A prompt approves drafts when its first line begins so, and asks no change of them."
  (should (equal (drover-drafts-prompt-approves "send #3") '(3)))
  (should (equal (drover-drafts-prompt-approves "Post #3 and #4.") '(3 4)))
  (should (equal (drover-drafts-prompt-approves "send #3, #5 & #6\nthen stop") '(3 5 6)))
  (should (equal (drover-drafts-prompt-approves "send #3 now") '(3)))
  (should (eq (drover-drafts-prompt-approves "send") 'one))
  (should (eq (drover-drafts-prompt-approves "send it now!") 'one))
  (should (eq (drover-drafts-prompt-approves "Go ahead") 'one))
  ;; Saying more, of no change: approved.
  (should (equal (drover-drafts-prompt-approves "send #3, confirm once it's send that the attachement made it") '(3)))
  (should (equal (drover-drafts-prompt-approves "send #3 and tell me once it went") '(3)))
  (should (equal (drover-drafts-prompt-approves "Post #3 & #4; then stop") '(3 4)))
  (should (equal (drover-drafts-prompt-approves "send #3 - thanks") '(3)))
  (should (eq (drover-drafts-prompt-approves "send it, then open the PR") 'one))
  ;; A change asked, a condition set, more said with no stop: nothing.
  (should-not (drover-drafts-prompt-approves "send #3 but shorter"))
  (should-not (drover-drafts-prompt-approves "send #3, but shorter"))
  (should-not (drover-drafts-prompt-approves "send #3, cc Bob"))
  (should-not (drover-drafts-prompt-approves "send #3 and add the logs"))
  (should-not (drover-drafts-prompt-approves "send #3, if Ann agrees"))
  (should-not (drover-drafts-prompt-approves "send #3, don't forget the link"))
  (should-not (drover-drafts-prompt-approves "send #3 to Ann"))
  (should-not (drover-drafts-prompt-approves "send it to Ann"))
  (should-not (drover-drafts-prompt-approves "sending it later"))
  (should-not (drover-drafts-prompt-approves "don't send"))
  ;; Go ahead says no send: more after it approves nothing.
  (should-not (drover-drafts-prompt-approves "go ahead and run the tests"))
  ;; A plan is applied.
  (should (equal (drover-drafts-prompt-approves "Apply #3") '(3)))
  (should (equal (drover-drafts-prompt-approves "apply plan #3, then tell me") '(3)))
  (should (equal (drover-drafts-prompt-approves "apply #3 and #4 now") '(3 4)))
  (should (eq (drover-drafts-prompt-approves "apply it") 'one))
  (should (eq (drover-drafts-prompt-approves "apply the plan") 'one))
  (should (equal (drover-drafts-prompt-nearly "apply #3, but only the DNS") '(3)))
  (should-not (drover-drafts-prompt-approves "apply the patch"))
  (should-not (drover-drafts-prompt-approves "applying it"))
  (should-not (drover-drafts-prompt-approves "send the plan")))

(ert-deftest drover-drafts-test-prompt-by-kind ()
  "Apply approves a plan and send a message, never the other; go ahead approves no plan."
  (drover-drafts-test-with
    (let* ((key (drover-drafts-test-me))
           (session (drover-index-session '(fake . "me")))
           (told nil)
           (plan (lambda ()
                   (drover-drafts-create session 'terraform '(:directory "/srv/dns" :host "citadel" :program "terraform")
                                         "Plan: 1 to add, 0 to change, 0 to destroy.\n\nMore" nil '(:run "a1" :digest "d"))))
           (say (lambda (text) (drover-note-user-prompt key text (+ (float-time) 1)))))
      (cl-letf (((symbol-function 'drover-message)
                 (lambda (format-string &rest arguments) (push (apply #'format format-string arguments) told))))
        (funcall plan)
        (should-not (funcall say "go ahead"))
        (should-not (funcall say "send"))
        ;; A message waits too: each word names the one of its kind, go ahead none.
        (drover-drafts-test-create)
        (should-not (funcall say "go ahead"))
        (should (equal (funcall say "send #1 and #2") '(:approved (2) :nearly (1) :plans (1))))
        (should (equal told '("Plan #1 not approved: put apply #1 alone on the first line of your prompt")))
        (should (equal (funcall say "apply it") '(:approved (1) :nearly nil :plans (1))))
        (drover-drafts-test-create)
        (should (equal (funcall say "apply #3") '(:approved nil :nearly (3))))
        (should (string-prefix-p "Draft #3 not approved" (car told)))
        (should (equal (drover-drafts-prompt-groups '(:approved (1 2) :plans (1)) :approved)
                       '(("Draft" 2) ("Plan" 1))))))))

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

(ert-deftest drover-drafts-test-claude-code-counts-once ()
  "A prompt drover typed in Claude Code's terminal for the user counts once, not again from its hook."
  (drover-drafts-test-with
    (let* ((session (drover-test-session "cc" :engine 'claude-code :engine-id "abc-123"))
           (key (drover-drafts--key session))
           (file (expand-file-name "abc-123.jsonl" (drover-drafts-prompts-directory))))
      (drover-drafts-create session 'slack '(:channel "C1") "One")
      (drover-drafts--put key 1 :created (- (float-time) 10) :changed (- (float-time) 10))
      ;; The user sends it from drover's prompt: approved there.
      (drover-note-sent-text session "send #1")
      (should (eq (plist-get (drover-drafts-get key 1) :status) 'approved))
      ;; The user withdraws it; the hook's copy of the same prompt counts no more.
      (drover-drafts-approve key 1 nil)
      (make-directory (drover-drafts-prompts-directory) t)
      (with-temp-file file
        (insert (json-serialize `((prompt . "send #1") (at . ,(+ (float-time) 1)))) "\n"))
      (drover-drafts-take-prompts session)
      (should (eq (plist-get (drover-drafts-get key 1) :status) 'draft)))))

(ert-deftest drover-drafts-test-prompt-nearly ()
  "A first line naming drafts to send and asking for more approves nothing, which the user is told."
  (should (equal (drover-drafts-prompt-nearly "send #3, but shorter") '(3)))
  (should (equal (drover-drafts-prompt-nearly "Post #3 and #4 instead of #2") '(3 4)))
  (should (equal (drover-drafts-prompt-nearly "send #3 to Ann") '(3)))
  (should-not (drover-drafts-prompt-nearly "send #3"))
  (should-not (drover-drafts-prompt-nearly "send #3, confirm once it's sent that the attachment made it"))
  (should-not (drover-drafts-prompt-nearly "send it to Ann"))
  (should-not (drover-drafts-prompt-nearly "sending #3 later"))
  (drover-drafts-test-with
    (drover-drafts-test-create)
    (drover-drafts-test-create)
    (let ((key (drover-drafts-test-me))
          (told nil))
      (cl-letf (((symbol-function 'drover-message)
                 (lambda (format-string &rest arguments) (push (apply #'format format-string arguments) told))))
        (should (equal (drover-note-user-prompt key "send #1, but in French" (+ (float-time) 1))
                       '(:approved nil :nearly (1))))
        (should (equal (drover-note-user-prompt key "send #2, and tell me once it went" (+ (float-time) 1))
                       '(:approved (2) :nearly nil))))
      (should (eq (plist-get (drover-drafts-get key 1) :status) 'draft))
      (should (eq (plist-get (drover-drafts-get key 2) :status) 'approved))
      (should (equal told '("Draft #1 not approved: its first line asks for more than sending it; put send #1 alone on it"))))))

(ert-deftest drover-drafts-test-prompt-counts-once ()
  "A prompt counts once, by its identifier, and for the drafts as the user saw them."
  (drover-drafts-test-with
    (let ((key (drover-drafts-test-me))
          (now (float-time)))
      (drover-drafts-test-create)
      (drover-drafts--put key 1 :created (- now 60) :changed (- now 60))
      ;; Told twice, as a source catching up tells it: approved once.
      (should (equal (drover-note-user-prompt key "send #1" (- now 30) "msg_1") '(:approved (1) :nearly nil)))
      (drover-drafts-approve key 1 nil)
      (should-not (drover-note-user-prompt key "send #1" (- now 30) "msg_1"))
      (should (eq (plist-get (drover-drafts-get key 1) :status) 'draft))
      ;; Kept across a restart.
      (setq drover-drafts--table nil)
      (should (member "msg_1" (plist-get (drover-drafts--list key) :prompts)))
      ;; Sent before the user withdrew it: that approval is older than the withdrawal.
      (should-not (drover-note-user-prompt key "send #1" (- now 30) "msg_2"))
      ;; A prompt sent before the agent changed the draft approves nothing of it.
      (drover-drafts-test-create)
      (drover-drafts--put key 2 :created (- now 60) :changed (- now 10))
      (should-not (drover-note-user-prompt key "send #2" (- now 20) "msg_3"))
      (should (eq (plist-get (drover-drafts-get key 2) :status) 'draft))
      ;; Nor a bare send a draft created after it: the one waiting then goes.
      (should-not (drover-note-user-prompt key "send" (- now 70) "msg_4"))
      (should (equal (drover-note-user-prompt key "send #2" now "msg_5") '(:approved (2) :nearly nil))))))

(ert-deftest drover-drafts-test-prompts-told-by-the-backend ()
  "A backend telling its prompts is drover's one source of them: its sessions' prompts typed here count once."
  (drover-drafts-test-with
    (apply #'drover-register-backend 'fake (append (list :prompts-told t) (alist-get 'fake drover--backends)))
    (drover-drafts-test-create)
    (let ((key (drover-drafts-test-me))
          (session (drover-index-session '(fake . "me"))))
      ;; Typed in drover's prompt: the backend tells it, not drover's prompt.
      (drover-note-sent-text session "send #1")
      (should (eq (plist-get (drover-drafts-get key 1) :status) 'draft))
      (drover-note-user-prompt key "send #1" (+ (float-time) 1) "msg_1")
      (should (eq (plist-get (drover-drafts-get key 1) :status) 'approved)))))

(ert-deftest drover-drafts-test-caught-up-before-the-agent-sends ()
  "The agent sending a draft not approved has the prompts drover missed read first."
  (drover-drafts-test-with
    (let ((told nil)
          (results nil))
      (apply #'drover-register-backend 'fake
             (append (list :user-prompts (lambda (_session since callback)
                                           (push since told)
                                           (funcall callback (list (list :id "msg_9" :time (+ since 1) :text "send #1")))))
                     (alist-get 'fake drover--backends)))
      (drover-drafts-test-create)
      (let ((key (drover-drafts-test-me)))
        (drover-drafts-send key 1 'agent (lambda (result) (push result results)))
        (should (equal told (list (plist-get (drover-drafts-get key 1) :created))))
        (should (eq (plist-get (car results) :status) 'sent))
        (should (eq (plist-get (drover-drafts-get key 1) :approval) 'prompt))
        ;; A backend that never answers: refused once the wait ran out.
        (apply #'drover-register-backend 'fake
               (append (list :user-prompts #'ignore) (alist-get 'fake drover--backends)))
        (drover-drafts-test-create)
        (let ((drover-drafts-catch-up-seconds 0.05))
          (drover-drafts-send key 2 'agent (lambda (result) (push result results)))
          (should-not (cdr results))
          (should (with-timeout (5 nil) (while (not (cdr results)) (accept-process-output nil 0.05)) t))
          (should (string-match-p "has not approved draft #2" (plist-get (car results) :failure))))))))

;;;; Sending

(ert-deftest drover-drafts-test-edit-recipients ()
  "The user changes where a draft goes; the agent is told, and reads it before changing it."
  (drover-drafts-test-with
    (drover-drafts-test-create "email" "Hello Ann" nil nil nil "ann@example.com" nil nil "Lunch")
    (let ((key (drover-drafts-test-me))
          (session (drover-index-session '(fake . "me"))))
      (let ((draft (drover-drafts-edit-to key 1 '(:to "ann@example.com, bob@example.com" :cc "cy@example.com"
                                                      :subject "Lunch on Friday"))))
        (should (equal (plist-get draft :to) '(:to "ann@example.com, bob@example.com" :cc "cy@example.com"
                                                   :bcc nil :subject "Lunch on Friday" :reply nil :from nil)))
        (should (eq (plist-get draft :by) 'user))
        (should (equal (plist-get draft :revision) 2)))
      (should (seq-some (lambda (text) (string-search "The user changed where draft #1 goes: to ann@example.com, bob@example.com, cc cy@example.com, “Lunch on Friday”" text))
                        (drover-drafts-test-notices)))
      (should (string-match-p "changed draft #1 since you read it"
                              (drover-drafts-test-refusal #'drover-anvil--tool-draft-update 1 "Mine")))
      ;; What does not go anywhere is refused, the draft as it was.
      (should (string-match-p "Name where it goes" (cadr (should-error (drover-drafts-edit-to key 1 '(:to " "))))))
      ;; A reply keeps the message it answers and the address it goes from.
      (drover-drafts-test-create "email" "Yes" nil nil nil nil nil nil nil "orig@x.example")
      (drover-drafts--put key 2 :to (plist-put (plist-get (drover-drafts-get key 2) :to) :from "me@x.example"))
      (should (equal (plist-get (drover-drafts-edit-to key 2 '(:cc "dan@x.example" :reply "other@x.example")) :to)
                     '(:to nil :cc "dan@x.example" :bcc nil :subject nil :reply "orig@x.example" :from "me@x.example")))
      ;; A Slack message moves by its link; the command reads it.
      (drover-drafts-test-create)
      (with-temp-buffer
        (setq-local drover-drafts-at-point-function (lambda () (cons session 3)))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (_prompt &rest _) "https://x.slack.com/archives/C7/p1795000000000009")))
          (drover-drafts-edit-recipients)))
      (should (equal (plist-get (drover-drafts-get key 3) :to)
                     '(:channel "C7" :thread "1795000000.000009"
                                :link "https://x.slack.com/archives/C7/p1795000000000009" :dm nil)))
      ;; Sent: changed no more.
      (drover-drafts-act key 3 "send" nil #'ignore)
      (should (string-match-p "was sent" (cadr (should-error (drover-drafts-edit-to key 3 '(:link "https://x.slack.com/archives/C1"))))))
      ;; Through the act of a view, here or of another host.
      (let ((result nil))
        (drover-drafts-act key 1 "edit-to" (list :to '(:to "eve@example.com" :subject "Lunch")) (lambda (draft) (setq result draft)))
        (should (equal (plist-get (plist-get result :to) :to) "eve@example.com"))))))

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

;;;; Emails

(defmacro drover-drafts-test-with-mu4e (&rest body)
  "Run BODY with mu4e stood in for: its internals, contexts and sending recorded.
`switched' lists the contexts switched to, newest first, and `sent'
what was sent: the message's text, and `message-sent-hook' then."
  (declare (indent 0) (debug t))
  `(let ((switched nil)
         (sent nil)
         (current 'home)
         (mu4e-contexts '(home work))
         (mu4e-mu-binary "mu")
         (mu4e-compose-pre-hook nil)
         (message-sent-hook '(drover-drafts-test-asks drover-drafts-test-quiet))
         (drover-drafts-mail-hooks-left-out '(drover-drafts-test-asks)))
     (require 'message)
     (cl-letf (((symbol-function 'require)
                (let ((require (symbol-function 'require)))
                  (lambda (feature &rest more) (or (eq feature 'mu4e) (apply require feature more)))))
               ((symbol-function 'mu4e-context-current) (lambda (&rest _) current))
               ((symbol-function 'mu4e-context-name) #'symbol-name)
               ((symbol-function 'mu4e-context-vars)
                (lambda (context) (list (cons 'user-mail-address (format "me@%s.example" context)))))
               ((symbol-function 'mu4e-context-switch)
                (lambda (_force name) (push name switched) (setq current (intern name))))
               ((symbol-function 'mu4e-context-determine) (lambda (_message _policy) 'work))
               ((symbol-function 'mu4e--prepare-draft) #'ignore)
               ((symbol-function 'mu4e--prepare-draft-buffer)
                (lambda (_type _parent) (message-add-header "Message-ID: <new@me.example>")))
               ((symbol-function 'mu4e--message-call)
                (lambda (function &rest arguments)
                  (cl-letf (((symbol-function 'message-pop-to-buffer)
                             (lambda (name &rest _) (set-buffer (get-buffer-create name)) (erase-buffer))))
                    (apply function arguments)
                    (current-buffer))))
               ((symbol-function 'mu4e--decoded-message)
                (lambda (_message &rest _)
                  "From: Ann <ann@x.example>\nTo: me@work.example\nCc: bob@x.example\nSubject: Lunch\nMessage-ID: <orig@x.example>\n\nShall we?\n"))
               ((symbol-function 'mu4e--compose-cite) (lambda (&rest _) "> Shall we?\n"))
               ((symbol-function 'message-send-and-exit)
                (lambda (&rest _)
                  ;; As message does, the Message-ID it generated is made anew as it sends.
                  (message-replace-header "Message-ID" "<sent@me.example>")
                  (push (list (buffer-substring-no-properties (point-min) (point-max))
                              (default-value 'message-sent-hook))
                        sent)
                  (run-hook-wrapped 'message-sent-hook (lambda (function) (when (functionp function) (funcall function)) nil))
                  (set-buffer-modified-p nil)
                  (kill-buffer (current-buffer)))))
       ,@body)))

(ert-deftest drover-drafts-test-email-new ()
  "A new email goes from the context of its From address, without the hooks that ask."
  (drover-drafts-test-with-mu4e
    (let ((outcome nil))
      (drover-drafts-mail-send '(:kind email :to (:to "ann@x.example" :cc "bob@x.example" :subject "Lunch"
                                                       :from "me@work.example")
                                       :text "Shall we have lunch?")
                               (lambda (result) (setq outcome result)))
      (should (equal (plist-get outcome :link) "mu4e:msgid:sent@me.example"))
      (pcase-let ((`(,text ,hook) (car sent)))
        (should (string-match-p "^To: ann@x.example$" text))
        (should (string-match-p "^Cc: bob@x.example$" text))
        (should (string-match-p "^Subject: Lunch$" text))
        (should (string-match-p "^From: me@work.example$" text))
        (should (string-match-p "Shall we have lunch\\?" text))
        (should (equal hook '(drover-drafts-test-quiet))))
      ;; The user's context and hooks back.
      (should (equal switched '("home" "work")))
      (should (equal message-sent-hook '(drover-drafts-test-asks drover-drafts-test-quiet))))))

(ert-deftest drover-drafts-test-email-reply ()
  "A reply goes to all, in its thread, from the context its message came to, citing it."
  (drover-drafts-test-with-mu4e
    (let ((outcome nil)
          (found nil))
      (cl-letf (((symbol-function 'drover-command-run)
                 (lambda (_name command callback &rest _)
                   (setq found command)
                   (funcall callback (list :exit 0 :output "(:path \"/m/1\" :message-id \"orig@x.example\" :subject \"Lunch\")\n")))))
        (drover-drafts-mail-send '(:kind email :to (:reply "orig@x.example") :text "Yes, at noon.")
                                 (lambda (result) (setq outcome result))))
      (should (member "msgid:orig@x.example" found))
      (should (equal (plist-get outcome :link) "mu4e:msgid:sent@me.example"))
      (let ((text (car (car sent))))
        (should (string-match-p "^To: .*ann@x.example" text))
        (should (string-match-p "bob@x.example" text))
        (should (string-match-p "^In-Reply-To: .*orig@x.example" text))
        (should (string-match-p "Yes, at noon\\.\n\n> Shall we\\?" text)))
      (should (equal switched '("home" "work"))))
    ;; Not found: said so.
    (let ((outcome nil))
      (cl-letf (((symbol-function 'drover-command-run)
                 (lambda (_name _command callback &rest _) (funcall callback (list :exit 4 :output "")))))
        (drover-drafts-mail-send '(:kind email :to (:reply "none@x.example") :text "Hm")
                                 (lambda (result) (setq outcome result))))
      (should (string-match-p "no message of Message-ID none@x.example" (plist-get outcome :failure))))))

(ert-deftest drover-drafts-test-email-message-id-sent ()
  "The link of an email sent names the Message-ID that went, which message makes anew as it sends.
Through message itself, its transport stood in for: mu4e composes with
a Message-ID message may delete and generate again, as it did."
  (require 'message)
  (let* ((user-mail-address "me@work.example")
         (mu4e-contexts nil)
         (mu4e-mu-binary "mu")
         (mu4e-compose-pre-hook nil)
         (message-sent-hook nil)
         (went nil)
         (composed nil)
         (outcome nil)
         (message-send-mail-function
          (lambda ()
            (save-restriction
              (message-narrow-to-headers-or-head)
              (push (message-fetch-field "Message-ID") went)))))
    (cl-letf (((symbol-function 'require)
               (let ((require (symbol-function 'require)))
                 (lambda (feature &rest more) (or (eq feature 'mu4e) (apply require feature more)))))
              ((symbol-function 'mu4e-context-current) #'ignore)
              ((symbol-function 'mu4e-context-determine) #'ignore)
              ((symbol-function 'mu4e--prepare-draft) #'ignore)
              ((symbol-function 'mu4e--decoded-message) #'ignore)
              ((symbol-function 'mu4e--compose-cite) #'ignore)
              ;; As mu4e does: the headers message generates, deletable.
              ((symbol-function 'mu4e--prepare-draft-buffer)
               (lambda (_type _parent)
                 (message-generate-headers '(From Subject Date Message-ID))
                 (setq composed (message-fetch-field "Message-ID"))))
              ((symbol-function 'mu4e--message-call)
               (lambda (function &rest arguments)
                 (cl-letf (((symbol-function 'message-pop-to-buffer)
                            (lambda (name &rest _) (set-buffer (get-buffer-create name)) (erase-buffer))))
                   (apply function arguments)
                   (current-buffer)))))
      (drover-drafts-mail-send '(:kind email :to (:to "ann@x.example" :subject "Lunch") :text "Shall we?")
                               (lambda (result) (setq outcome result))))
    (should (length= went 1))
    ;; Made anew: the one composed went nowhere.
    (should-not (equal composed (car went)))
    (should (string-match-p "\\`<[^>]+>\\'" (car went)))
    (should (equal (plist-get outcome :link)
                   (concat "mu4e:msgid:" (string-trim (car went) "<" ">"))))))

(ert-deftest drover-drafts-test-email-attachments ()
  "The files an email carries are attached to it, at its end, as MML parts."
  (drover-drafts-test-with-mu4e
    (let* ((directory (make-temp-file "drover-mail" t))
           (file (expand-file-name "notes é.txt" directory))
           (outcome nil))
      (unwind-protect
          (progn
            (with-temp-file file (insert "notes"))
            (drover-drafts-mail-send (list :kind 'email :to '(:to "ann@x.example" :subject "Notes")
                                           :text "Here they are."
                                           :files (drover-drafts-check-files 'email (list file)))
                                     (lambda (result) (setq outcome result)))
            (should (plist-get outcome :link))
            (let ((text (car (car sent))))
              (should (string-match-p "Here they are\\.\n<#part type=[^ ]+ filename=\"[^\"]*notes é\\.txt\" disposition=attachment>\n<#/part>\n\\'"
                                      text))))
        (delete-directory directory t)))))

;;;; Files

(defun drover-drafts-test-file (name content)
  "Write CONTENT in the file NAME of the state directory's files/; return its path."
  (let ((path (expand-file-name name (expand-file-name "files/" drover-state-directory))))
    (make-directory (file-name-directory path) t)
    (with-temp-file path (insert content))
    path))

(defun drover-drafts-test-paths (draft)
  "Return the paths of the files DRAFT carries."
  (mapcar (lambda (file) (plist-get file :path)) (plist-get draft :files)))

(ert-deftest drover-drafts-test-files-attached ()
  "A draft carries files, checked as they are attached, and told with their size."
  (drover-drafts-test-with
    (let* ((one (drover-drafts-test-file "one.txt" "1234"))
           (two (drover-drafts-test-file "two.log" "ab"))
           (create (lambda (&rest files)
                     (drover-anvil--tool-draft-create "slack" "See these" nil "C1" nil nil nil nil nil nil nil
                                                      (vconcat files))))
           ;; A relative path is the session's directory's; one named twice counts once.
           (answer (let ((default-directory (file-name-directory one)))
                     (drover-anvil-test-json (funcall create "one.txt" two two)))))
      (should (equal (alist-get 'files answer)
                     `(((path . ,one) (name . "one.txt") (size . 4)) ((path . ,two) (name . "two.log") (size . 2)))))
      (let ((draft (drover-drafts-get (drover-drafts-test-me) 1)))
        (should (equal (plist-get (car (plist-get draft :files)) :digest) (secure-hash 'sha256 "1234")))
        ;; Kept across a restart.
        (setq drover-drafts--table nil)
        (should (equal (drover-drafts-test-paths (drover-drafts-get (drover-drafts-test-me) 1)) (list one two))))
      ;; A file given as JSON, as some clients send arrays.
      (should (equal (length (alist-get 'files (drover-anvil-test-json
                                                (drover-anvil--tool-draft-create
                                                 "email" "Hi" nil nil nil "a@b.c" nil nil "Notes" nil nil
                                                 (json-serialize (vector one))))))
                     1))
      ;; Refused: what is no readable file, too many, too large.
      (should (string-match-p "No such file" (drover-drafts-test-refusal create (concat one ".none"))))
      (should (string-match-p "is a directory" (drover-drafts-test-refusal create (file-name-directory one))))
      (let ((drover-drafts-files-count 1))
        (should (string-match-p "carries 1 files at most" (drover-drafts-test-refusal create one two))))
      (let ((drover-drafts-files-limits '((slack . 5))))
        (should (string-match-p "The files hold 6 B, 5 B at most for a Slack message"
                                (drover-drafts-test-refusal create one two))))
      ;; Going from another host, they travel there: its limit holds.
      (let ((drover-drafts-hosts '((slack . "reaver")))
            (drover-host "core")
            (drover-drafts-files-travel-limit 5))
        (should (string-match-p "6 B, 5 B at most, as the draft goes from reaver"
                                (drover-drafts-test-refusal create one two))))
      ;; Shown: the line counts them, the details name each with its size and folder.
      (let* ((draft (drover-drafts-get (drover-drafts-test-me) 1))
             (files (alist-get "Files" (drover-drafts-details draft) nil nil #'equal)))
        (should (string-search (concat drover-drafts-file-icon "2 See these") (drover-drafts-line draft)))
        (should (string-search "one.txt (4 B) in " files))
        (should (string-search "two.log (2 B) in " files))
        (with-temp-buffer
          (insert files)
          (goto-char (point-min))
          (should (equal (drover-drafts-file-at-point) one))
          (forward-line 1)
          (should (equal (drover-drafts-file-at-point) two)))))))

(ert-deftest drover-drafts-test-files-changed ()
  "The agent replaces a draft's files; the user removes one; a file changed stops it."
  (drover-drafts-test-with
    (let* ((one (drover-drafts-test-file "one.txt" "1234"))
           (two (drover-drafts-test-file "two.log" "ab"))
           (key (drover-drafts-test-me))
           (update (lambda (text &rest files)
                     (drover-anvil-test-json
                      (drover-anvil--tool-draft-update 1 text nil nil nil nil nil nil nil nil nil
                                                       (and files (vconcat (delq 'none files))))))))
      (drover-drafts-test-create "slack" "See these" nil "C1" nil nil nil nil nil nil nil (vector one))
      ;; Left out, they stay; given, they replace those it had; none given, it has none.
      (should (length= (alist-get 'files (funcall update "New text")) 1))
      (should (equal (mapcar (lambda (file) (alist-get 'name file)) (alist-get 'files (funcall update nil two one)))
                     '("two.log" "one.txt")))
      (should-not (alist-get 'files (funcall update nil 'none)))
      (funcall update nil one two)
      ;; The user removes one: the agent is told, and reads the draft again before changing it.
      (let ((result nil))
        (drover-drafts-act key 1 "remove-file" (list :file two) (lambda (draft) (setq result draft)))
        (should (equal (drover-drafts-test-paths result) (list one)))
        (should (eq (plist-get result :by) 'user)))
      (should (seq-some (lambda (text) (string-search (format "removed the file %s from draft #1" two) text))
                        (drover-drafts-test-notices)))
      (let ((why (drover-drafts-test-refusal #'drover-anvil--tool-draft-update 1 "Mine")))
        (should (string-search (format "its files: %s" (json-serialize (vector one))) why)))
      (let ((result nil))
        (drover-drafts-act key 1 "remove-file" (list :file two) (lambda (outcome) (setq result outcome)))
        (should (string-match-p "carries no file" (plist-get result :failure))))
      ;; Approved, then the file changes: it does not go, and stays approved, saying why.
      (drover-drafts-approve key 1 t)
      (with-temp-file one (insert "changed"))
      (let ((result nil)
            (inhibit-message t))
        (drover-drafts-act key 1 "send" nil (lambda (outcome) (setq result outcome)))
        (should (string-match-p "one.txt changed since it was attached" (plist-get result :failure))))
      (should (eq (plist-get (drover-drafts-get key 1) :status) 'approved))
      (should-not drover-drafts-test-sent)
      ;; As it was again, it goes, its files with it.
      (with-temp-file one (insert "1234"))
      (let ((answer (drover-drafts-test-answer (drover-anvil--tool-draft-send 1))))
        (should (equal (alist-get 'outcome answer) "sent")))
      (should (equal (drover-drafts-test-paths (car drover-drafts-test-sent)) (list one))))))

(ert-deftest drover-drafts-test-files-removed-at-point ()
  "C-c C-d removes the file of the line at point, or one the user picks."
  (drover-drafts-test-with
    (let* ((one (drover-drafts-test-file "one.txt" "1"))
           (two (drover-drafts-test-file "two.txt" "2"))
           (key (drover-drafts-test-me))
           (session (drover-index-session '(fake . "me"))))
      (drover-drafts-test-create "slack" "Files" nil "C1" nil nil nil nil nil nil nil (vector one two))
      (with-temp-buffer
        (setq-local drover-drafts-at-point-function (lambda () (cons session 1)))
        (insert "Draft #1\n" (string-join (drover-drafts-file-lines (drover-drafts-get key 1)) "\n"))
        (goto-char (point-max))
        (drover-drafts-remove-file-at-point)
        (should (equal (drover-drafts-test-paths (drover-drafts-get key 1)) (list one)))
        ;; Elsewhere on the draft, the user picks the file.
        (goto-char (point-min))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt choices &rest _) (car (car choices)))))
          (drover-drafts-remove-file-at-point))
        (should-not (plist-get (drover-drafts-get key 1) :files))
        (should-error (drover-drafts-remove-file-at-point) :type 'user-error)))))

(ert-deftest drover-drafts-test-files-posted-to-slack ()
  "The files of a Slack draft go to the Slack command, each after --file."
  (drover-drafts-test-with
    (let ((drover-drafts-slack-command '("slack-mcp" "send"))
          (one (drover-drafts-test-file "one.txt" "1"))
          (command nil)
          (outcome nil))
      (cl-letf (((symbol-function 'drover-command-run)
                 (lambda (_name given callback &rest _)
                   (setq command given)
                   (funcall callback (list :exit 0 :output "{\"ok\": true, \"channel_name\": \"general\", \"ts\": \"1.2\", \"files\": [{\"file_id\": \"F1\"}], \"permalink\": \"https://x.slack.com/archives/C1/p1\"}\n")))))
        (drover-drafts-slack-send (list :to '(:channel "C1" :thread "1.0") :text "x"
                                        :files (drover-drafts-check-files 'slack (list one)))
                                  (lambda (result) (setq outcome result))))
      (should (equal (last command 2) (list "--file" one)))
      (should (equal outcome '(:link "https://x.slack.com/archives/C1/p1" :label "posted to general, ts 1.2, 1 file")))
      ;; Slack not telling the message's ts: posted, said so.
      (should (equal (drover-drafts--slack-outcome
                      '(:exit 0 :output "{\"ok\": true, \"channel_name\": \"general\", \"files\": [{}, {}], \"permalink_error\": \"late\"}"))
                     '(:link nil :label "posted to general, 2 files"))))))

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
