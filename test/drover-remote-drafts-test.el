;;; drover-remote-drafts-test.el --- Tests for the drafts of other hosts' sessions  -*- lexical-binding: t; -*-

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

;; The drafts of `drover-remote-drafts', between this host, `viewer',
;; and the agent, another Emacs owning the sessions s0 and s1 (see
;; drover-remote-agent.el): read from the agent, followed as its agent
;; changes them, edited, approved and sent by this host's user there;
;; and a draft of this host sent from the agent, as a Slack message
;; goes from the host whose Slack works.

;;; Code:

(require 'ert)
(require 'drover-remote-test)
(require 'drover-remote-drafts)

(defconst drover-remote-drafts-test-key '(remote:agent fake . "s0")
  "The key here of the agent's session s0, whose drafts the tests read.")

(defmacro drover-remote-drafts-test-with (&rest body)
  "Run BODY as the host `viewer', connected to the agent owning s0 and s1, idle."
  (declare (indent 0) (debug t))
  `(drover-remote-test-with nil
     (drover-test-with-state
       (let ((drover-drafts--table nil)
             (drover-remote-drafts--lists (make-hash-table :test #'equal))
             (drover-drafts-hosts nil)
             (inhibit-message t))
         (let ((process-environment (append '("DROVER_AGENT_ACCESS=full") process-environment)))
           (drover-remote-test-connect (drover-remote-test-start-agent dir)))
         (drover-remote-test-wait (lambda () (drover-remote--peer-granted (drover-remote--peer "agent"))))
         (drover-remote-test-command "sessions" :n 2)
         (drover-remote-test-command "change" :ids ["s0" "s1"] :status "idle" :now t)
         (drover-remote-test-synced 2 (lambda (session) (eq (drover-session-status session) 'idle)))
         ,@body))))

(defun drover-remote-drafts-test-there ()
  "Return the drafts of the agent's session s0 as it keeps them, each (NUMBER STATUS TEXT BY)."
  (mapcar (lambda (draft) (append draft nil))
          (plist-get (drover-remote-test-command "drafts" :id "s0") :drafts)))

(defun drover-remote-drafts-test-act (op &optional arguments)
  "Have the agent do OP, with ARGUMENTS, to the draft #1 of s0; return the result."
  (let ((result nil))
    (drover-drafts-act drover-remote-drafts-test-key 1 op arguments (lambda (outcome) (setq result outcome)))
    (should (drover-remote-test-wait (lambda () result) 20))
    result))

(ert-deftest drover-remote-drafts-test-read-and-acted-on ()
  "The drafts of another host's session are read from it, followed, and acted on there."
  (drover-remote-drafts-test-with
    (drover-remote-test-command "draft-create" :id "s0" :channel "C1" :text "From the agent")
    (let ((session (drover-remote-test-session "s0"))
          (read nil))
      (should (equal (drover-drafts--key session) drover-remote-drafts-test-key))
      (drover-remote-drafts-read-key drover-remote-drafts-test-key (lambda (result) (setq read result)))
      (should (drover-remote-test-wait (lambda () read)))
      (let ((draft (drover-drafts-get drover-remote-drafts-test-key 1)))
        (should (equal (plist-get draft :text) "From the agent"))
        (should (eq (plist-get draft :status) 'draft))
        (should (equal (plist-get draft :to) '(:channel "C1" :thread nil :link nil :dm nil))))
      ;; The agent changes it: told, it is read again, whole, its lines however many.
      (drover-remote-test-command "draft-revise" :id "s0" :n 1
                                  :text (mapconcat #'number-to-string (number-sequence 1 500) "\n"))
      (should (drover-remote-test-wait
               (lambda () (string-suffix-p "\n500" (plist-get (drover-drafts-get drover-remote-drafts-test-key 1) :text)))))
      (drover-remote-test-command "draft-revise" :id "s0" :n 1 :text "Changed by the agent")
      (should (drover-remote-test-wait
               (lambda () (equal (plist-get (drover-drafts-get drover-remote-drafts-test-key 1) :text)
                                 "Changed by the agent"))))
      ;; Edited here: kept there as the user's, the agent told.
      (should (equal (plist-get (drover-remote-drafts-test-act "edit" '(:text "Edited on the viewer")) :text)
                     "Edited on the viewer"))
      (should (equal (car (drover-remote-drafts-test-there)) '(1 "draft" "Edited on the viewer" "user")))
      ;; Edited here and not kept yet: the agent cannot change it there.
      (drover-remote-drafts-test-act "editing" (list :token (current-buffer) :on t))
      (should (string-match-p "editing draft #1"
                              (cadr (should-error (drover-remote-test-command "draft-revise" :id "s0" :n 1
                                                                              :text "No")))))
      (drover-remote-drafts-test-act "editing" (list :token (current-buffer) :on nil))
      ;; Approved, then sent from here: it goes from the agent, which tells its session.
      (should (eq (plist-get (drover-remote-drafts-test-act "approve") :status) 'approved))
      (let ((sent (drover-remote-drafts-test-act "send")))
        (should (eq (plist-get sent :status) 'sent))
        (should (equal (plist-get (plist-get sent :outcome) :link) "https://agent.slack.com/archives/C1/p1")))
      (should (equal (plist-get (drover-remote-test-command "drafts-sent") :sent) ["Edited on the viewer"]))
      (should (seq-some (lambda (text) (string-match-p "The user sent draft #1" text))
                        (plist-get (drover-remote-test-command "drafts" :id "s0") :notices)))
      ;; Sent: shown so here.
      (should (eq (plist-get (drover-drafts-get drover-remote-drafts-test-key 1) :status) 'sent)))))

(ert-deftest drover-remote-drafts-test-approved-by-a-prompt-here ()
  "A prompt the user wrote here for another host's session approves its drafts there, once.
What an agent or a schedule submits there approves nothing; a first
line asking for a change is told here, approving nothing."
  (drover-remote-drafts-test-with
    (drover-remote-test-command "draft-create" :id "s0" :channel "C1" :text "One")
    (drover-remote-test-command "draft-create" :id "s0" :channel "C1" :text "Two")
    (drover-remote-drafts-read-key drover-remote-drafts-test-key)
    (should (drover-remote-test-wait (lambda () (drover-drafts-get drover-remote-drafts-test-key 2))))
    (let ((session (drover-remote-test-session "s0"))
          (told nil)
          (submitted nil))
      (cl-letf (((symbol-function 'drover-message)
                 (lambda (format-string &rest arguments) (push (apply #'format format-string arguments) told))))
        ;; Submitted for an agent: no approval.
        (drover-backend-call session :submit "send #1" (lambda (&rest _) (setq submitted t)) #'ignore)
        (should (drover-remote-test-wait (lambda () submitted) 20))
        (should (equal (mapcar (lambda (draft) (nth 1 draft)) (drover-remote-drafts-test-there)) '("draft" "draft")))
        ;; Written by the user in drover's prompt.
        (let ((drover-sending-user-prompt t))
          (drover-backend-call session :send "send #1" nil))
        (should (drover-remote-test-wait (lambda () (equal (nth 1 (car (drover-remote-drafts-test-there))) "approved")) 20))
        (should (drover-remote-test-wait (lambda () (seq-some (lambda (line) (string-match-p "\\`Draft #1 of .* approved\\'" line)) told)) 20))
        ;; Saying more: nothing approved there, the user told here.
        (let ((drover-sending-user-prompt t))
          (drover-backend-call session :send "send #2, but shorter" nil))
        (should (drover-remote-test-wait
                 (lambda () (seq-some (lambda (line) (string-match-p "\\`Draft #2 of .* not approved: its first line asks for more than sending it; put send #2 alone on it" line)) told))
                 20))
        (should (equal (nth 1 (cadr (drover-remote-drafts-test-there))) "draft"))))))

(ert-deftest drover-remote-drafts-test-plan-applied-here ()
  "A plan of another host's session shows whole here, and is applied there: by a prompt naming it, or at once."
  (drover-remote-drafts-test-with
    (let ((text (concat "Plan: 1 to add, 0 to change, 0 to destroy.\n\n"
                        (mapconcat (lambda (number) (format "  + line %d" number)) (number-sequence 1 6000) "\n")))
          (status (lambda (number) (plist-get (drover-drafts-get drover-remote-drafts-test-key number) :status)))
          (told nil))
      (drover-remote-test-command "plan-create" :id "s0" :directory "/srv/dns" :host "citadel" :arguments ["-destroy"] :text text)
      (drover-remote-test-command "plan-create" :id "s0" :directory "/srv/dns" :text "Plan: stale")
      (drover-remote-drafts-read-key drover-remote-drafts-test-key)
      (should (drover-remote-test-wait (lambda () (drover-drafts-get drover-remote-drafts-test-key 2))))
      (let ((plan (drover-drafts-get drover-remote-drafts-test-key 1)))
        (should (equal (plist-get plan :text) text))
        (should (equal (drover-drafts-to-text plan) "citadel:/srv/dns -destroy"))
        (should (equal (drover-drafts-variables-text plan) "TF_DATA_DIR=/tmp/data, TOKEN from pass agent/token")))
      ;; Not to edit, here as there.
      (should (plist-get (drover-remote-drafts-test-act "edit" '(:text "Plan: 0")) :failure))
      (cl-letf (((symbol-function 'drover-message)
                 (lambda (format-string &rest arguments) (push (apply #'format format-string arguments) told))))
        (let ((drover-sending-user-prompt t)
              (session (drover-remote-test-session "s0")))
          (drover-backend-call session :send "send #1" nil)
          (should (drover-remote-test-wait
                   (lambda () (seq-some (lambda (line) (string-match-p "\\`Plan #1 of .* not approved: put apply #1 alone" line)) told)) 20))
          (drover-backend-call session :send "apply #1" nil)
          (should (drover-remote-test-wait
                   (lambda () (seq-some (lambda (line) (string-match-p "\\`Plan #1 of .* approved\\'" line)) told)) 20))))
      ;; Answered as its apply starts, its end told by the list.
      (should (eq (plist-get (drover-remote-drafts-test-act "send") :status) 'sending))
      (should (drover-remote-test-wait (lambda () (eq (funcall status 1) 'sent)) 20))
      (should (string-prefix-p "Apply complete!" (plist-get (plist-get (drover-drafts-get drover-remote-drafts-test-key 1) :outcome) :label)))
      ;; One whose apply fails is spent.
      (drover-drafts-act drover-remote-drafts-test-key 2 "send" nil #'ignore)
      (should (drover-remote-test-wait (lambda () (eq (funcall status 2) 'failed)) 20))
      (should (equal (plist-get (drover-drafts-get drover-remote-drafts-test-key 2) :error) "Error: Saved plan is stale"))
      (should (equal (plist-get (drover-remote-test-command "drafts-sent") :sent) (vector text "Plan: stale"))))))

(ert-deftest drover-remote-drafts-test-recipients-changed-here ()
  "The user here changes where a draft of another host's session goes; the agent there is told."
  (drover-remote-drafts-test-with
    (drover-remote-test-command "draft-create" :id "s0" :kind "email" :to "ann@x.example" :subject "Lunch"
                                :text "Shall we?")
    (drover-remote-drafts-read-key drover-remote-drafts-test-key)
    (should (drover-remote-test-wait (lambda () (drover-drafts-get drover-remote-drafts-test-key 1))))
    (let ((draft (drover-remote-drafts-test-act "edit-to" '(:to (:to "bob@x.example" :cc "cy@x.example"
                                                                     :subject "Lunch on Friday")))))
      (should (equal (plist-get draft :to) '(:to "bob@x.example" :cc "cy@x.example" :bcc nil
                                                 :subject "Lunch on Friday" :reply nil :from nil))))
    (should (seq-some (lambda (text) (string-match-p "The user changed where draft #1 goes: to bob@x.example" text))
                      (plist-get (drover-remote-test-command "drafts" :id "s0") :notices)))
    ;; What goes nowhere is refused there, said why.
    (should (string-match-p "Name where it goes"
                            (plist-get (drover-remote-drafts-test-act "edit-to" '(:to (:to ""))) :failure)))))

(ert-deftest drover-remote-drafts-test-sent-from-another-host ()
  "A draft of this host goes from the host its kind goes from, which sends it."
  (drover-remote-drafts-test-with
    (drover-remote-test-command "drafts-sent")
    (let* ((drover-drafts-hosts '((slack . "agent")))
           (session (drover-test-session "here" :engine 'fake :engine-id "conv-here"))
           (draft (drover-drafts-create session 'slack '(:channel "D1" :dm t) "Written here"))
           (key (drover-drafts--key session))
           (result nil))
      (should (equal (plist-get draft :host) "agent"))
      (drover-drafts-send key 1 'user (lambda (outcome) (setq result outcome)))
      (should (drover-remote-test-wait (lambda () result) 20))
      (should (eq (plist-get result :status) 'sent))
      (should (equal (plist-get (plist-get result :outcome) :link) "https://agent.slack.com/archives/C1/p1"))
      (should (equal (plist-get (drover-remote-test-command "drafts-sent") :sent) ["Written here"]))
      ;; A host not connected: refused, said why, the draft left to send again.
      (let ((drover-drafts-hosts '((slack . "nowhere")))
            (failed nil))
        (drover-drafts-create session 'slack '(:channel "C1") "Lost")
        (drover-drafts-send key 2 'user (lambda (outcome) (setq failed outcome)))
        (should (string-match-p "goes from nowhere: nowhere is not a peer" (plist-get failed :failure)))
        (should (eq (plist-get (drover-drafts-get key 2) :status) 'approved))))))

(ert-deftest drover-remote-drafts-test-files ()
  "The files of another host's draft show here, are removed there, and travel to the host sending one."
  (drover-remote-drafts-test-with
    (let* ((files (expand-file-name "files/" drover-state-directory))
           (one (expand-file-name "one.txt" files))
           (two (expand-file-name "two é.txt" files)))
      (make-directory files t)
      (with-temp-file one (insert "first"))
      (with-temp-file two (insert "second é"))
      ;; Read from the agent: each file named, with its size and its path there.
      (drover-remote-test-command "draft-create" :id "s0" :channel "C1" :text "See" :files (vector one two))
      (drover-remote-drafts-read-key drover-remote-drafts-test-key)
      (should (drover-remote-test-wait (lambda () (drover-drafts-get drover-remote-drafts-test-key 1))))
      (should (equal (plist-get (drover-drafts-get drover-remote-drafts-test-key 1) :files)
                     (list (list :path one :name "one.txt" :size 5)
                           (list :path two :name "two é.txt" :size (length (encode-coding-string "second é" 'utf-8))))))
      ;; Removed here: removed there, the draft read again.
      (let ((draft (drover-remote-drafts-test-act "remove-file" (list :file one))))
        (should (equal (mapcar (lambda (file) (plist-get file :name)) (plist-get draft :files)) '("two é.txt"))))
      (should (equal (plist-get (drover-remote-test-command "draft-files" :id "s0" :n 1) :paths) (vector two)))
      ;; A draft of this host going from the agent: its files travel there, and go with it.
      (drover-remote-test-command "drafts-sent")
      (let* ((drover-drafts-hosts '((slack . "agent")))
             (session (drover-test-session "here" :engine 'fake :engine-id "conv-here"))
             (key (drover-drafts--key session))
             (result nil))
        (drover-drafts-create session 'slack '(:channel "C1") "With files"
                              (drover-drafts-check-files 'slack (list one two) nil "agent"))
        (drover-drafts-send key 1 'user (lambda (outcome) (setq result outcome)))
        (should (drover-remote-test-wait (lambda () result) 20))
        (should (eq (plist-get result :status) 'sent))
        (let ((sent (drover-remote-test-command "drafts-sent")))
          (should (equal (aref (plist-get sent :sent) 0) "With files"))
          (should (equal (aref (plist-get sent :files) 0) [["one.txt" "first"] ["two é.txt" "second é"]]))
          ;; Written there for the send alone.
          (should (equal (plist-get sent :left) 0)))))))

(provide 'drover-remote-drafts-test)
;;; drover-remote-drafts-test.el ends here
