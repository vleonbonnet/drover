;;; drover-stall-test.el --- Tests of the watch of stalled sessions  -*- lexical-binding: t; -*-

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

;; The watch of stalls: turns ended waiting on something nothing will
;; wake them for, prompted once, and shell commands run past their
;; timeouts, flagged.  The backend is a fake one, named stub, whose
;; sessions, recaps, shell commands and prompts the tests set; the cheap
;; model answers what `drover-stall-test--answer' holds.

;;; Code:

(require 'ert)
(require 'drover-test-helpers)
(require 'drover-stall)
;; Loaded before the tests stub what they define.
(require 'drover-automations)
(require 'drover-cheap)
(require 'drover-schedule)
(require 'drover-links)

(defvar drover-stall-test--served nil
  "The sessions the fake backend serves.")

(defvar drover-stall-test--recaps nil
  "The recaps of the fake sessions, as an alist (ID . RECAP).")

(defvar drover-stall-test--calls nil
  "The shell commands of the fake sessions, as an alist (ID . CALLS).")

(defvar drover-stall-test--submitted nil
  "The prompts the fake backend took, newest first, as (ID . TEXT).")

(defvar drover-stall-test--seen nil
  "The sessions the fake backend marked seen, newest first.")

(defvar drover-stall-test--answer nil
  "What the fake cheap model answers, a text, or nil for a failure.")

(defvar drover-stall-test--asked nil
  "What the fake cheap model was asked, newest first.")

(defmacro drover-stall-test-with (&rest body)
  "Run BODY with a fake backend, drover's state fresh, and the watch on."
  (declare (indent 0) (debug t))
  `(drover-test-with-backend nil
     (drover-test-with-state
       (let ((drover-stall-test--served nil)
             (drover-stall-test--recaps nil)
             (drover-stall-test--calls nil)
             (drover-stall-test--submitted nil)
             (drover-stall-test--seen nil)
             (drover-stall-test--answer "WAITS: yes\nON: other\nWHAT: the Drone build")
             (drover-stall-test--asked nil)
             (drover-stall-delay 0)
             (drover-stall-grace 0)
             (drover-stall-catch-up most-positive-fixnum)
             (drover-stall-reply-threshold 400)
             (drover-stall--unwatched nil)
             (drover-stall--turns nil)
             (drover-stall--overdue (make-hash-table :test #'equal))
             (drover-stall--seen-calls (make-hash-table :test #'equal))
             (drover-stall--deadlines (make-hash-table :test #'equal))
             (drover-stall--deadline-timer nil)
             (drover-stall--calls-looked (make-hash-table :test #'equal))
             (drover-stall--copies (make-hash-table :test #'eq :weakness 'key))
             (drover-stall--seen-updated (make-hash-table :test #'equal))
             (drover-stall--queue (make-hash-table :test #'equal))
             (drover-stall--queue-timer nil)
             (drover-stall--asking (make-hash-table :test #'equal))
             (drover-stall--graces (make-hash-table :test #'equal))
             (drover-stall--warned nil)
             (drover-stall-function #'drover-stall--record)
             (drover-mark-seen-functions nil)
             (drover-stall-mode nil))
         (drover-register-backend
          'stub
          :label "Stub"
          :sessions (lambda () drover-stall-test--served)
          :recap (lambda (session callback)
                   (funcall callback (alist-get (drover-session-id session) drover-stall-test--recaps
                                                '(:failure "no recap") nil #'equal)))
          :submit (lambda (session text then _else)
                    (push (cons (drover-session-id session) text) drover-stall-test--submitted)
                    (funcall then))
          :mark-seen (lambda (session) (push (drover-session-id session) drover-stall-test--seen))
          :shell-calls (lambda (session)
                         (alist-get (drover-session-id session) drover-stall-test--calls nil nil #'equal)))
         (cl-letf (((symbol-function 'drover-cheap-generate)
                    (lambda (prompt system callback &rest _)
                      (push (list prompt system) drover-stall-test--asked)
                      (funcall callback (if drover-stall-test--answer
                                            (list :text drover-stall-test--answer :model "fake/model")
                                          (list :failure "no model")))
                      #'ignore))
                   ((symbol-function 'drover-automations-read-fresh)
                    (lambda (callback &optional _seconds) (funcall callback nil nil))))
           (unwind-protect
               (progn
                 (drover-stall-mode 1)
                 ,@body)
             (drover-stall-mode -1)))))))

(defun drover-stall-test-session (id &rest properties)
  "Return a fake session ID with PROPERTIES, idle and done by default."
  (apply #'drover-session-create
         (append properties
                 (list :backend 'stub :id id :engine 'stub :engine-id id :status 'done
                       :updated 1000.0 :title (concat "Session " id)))))

(defun drover-stall-test-change (sessions)
  "Make SESSIONS the fake backend's, run what changed, and judge the turns due."
  (setq drover-stall-test--served sessions)
  (drover-backend-changed 'stub)
  (drover-changed-now)
  (drover-stall-test-run)
  (drover-changed-now))

(defun drover-stall-test-run ()
  "Run the judgments and the looks due, as their timers would."
  (when (timerp drover-stall--queue-timer)
    (cancel-timer drover-stall--queue-timer)
    (drover-stall--run-queue))
  (maphash (lambda (_ timer)
             (when (timerp timer)
               (cancel-timer timer)
               (apply (timer--function timer) (timer--args timer))))
           (copy-hash-table drover-stall--graces)))

(defun drover-stall-test-recap (id reply &optional prompt)
  "Have the fake session ID's recap tell REPLY, after PROMPT."
  (setf (alist-get id drover-stall-test--recaps nil nil #'equal)
        (list :prompt (or prompt "Push the fix and watch the build") :reply reply)))

(defun drover-stall-test-state (id)
  "Return the state of the turn judged last of the fake session ID."
  (plist-get (gethash (cons 'stub id) (drover-stall--table)) :state))

(ert-deftest drover-stall-test-parse ()
  "The model's answer reads, in its words or Markdown; another does not."
  (should (equal (drover-stall-parse "WAITS: yes\nON: other\nWHAT: the Drone build of PR 217.")
                 '(:waits t :user nil :what "the Drone build of PR 217")))
  (should (equal (drover-stall-parse "**WAITS:** Yes\n**ON:** user\n**WHAT:** none")
                 '(:waits t :user t :what nil)))
  (should (equal (drover-stall-parse "waits: no\non: other\nwhat: none")
                 '(:waits nil :user nil :what nil)))
  (should-not (drover-stall-parse "I think the agent is done."))
  (should-not (drover-stall-parse nil)))

(ert-deftest drover-stall-test-on-as-drover-starts ()
  "Drover turns the watch on as it starts, with no setting of the user's."
  (require 'drover)
  (should (memq #'drover-stall-mode drover-start-hook)))

(ert-deftest drover-stall-test-prompts-once ()
  "A short reply waiting on a build, nothing running nor scheduled, is prompted once."
  (drover-stall-test-with
    (drover-stall-test-recap "s1" "I'll go on once the Drone build passes.")
    (drover-stall-test-change (list (drover-stall-test-session "s1")))
    (should (equal drover-stall-test--submitted
                   '(("s1" . "Your turn ended waiting on the Drone build and nothing will wake you. Check the Drone build now. If it is not done, schedule your next check (drover-schedule, or an automation on the event) and say which."))))
    (should (eq (drover-stall-test-state "s1") 'prompted))
    (should (drover-stall-prompt-p (cdar drover-stall-test--submitted)))
    ;; The model read the final reply, and the prompt before it.
    (should (string-match-p "once the Drone build passes" (car (car drover-stall-test--asked))))
    ;; The same turn, told again, prompts no more.
    (drover-stall-test-change (list (drover-stall-test-session "s1" :updated 1001.0)))
    (should (length= drover-stall-test--submitted 1))
    (should (length= drover-stall-test--asked 1))
    ;; Nor after a restart: what was judged is kept.
    (setq drover-stall--turns nil)
    (drover-stall-test-change (list (drover-stall-test-session "s1" :updated 1002.0)))
    (should (length= drover-stall-test--submitted 1))
    (should (eq (drover-stall-test-state "s1") 'prompted))))

(ert-deftest drover-stall-test-own-prompt-never-loops ()
  "A turn drover's own prompt started is never prompted again, however it ends."
  (drover-stall-test-with
    (drover-stall-test-recap "s1" "Still building; I'll check again." (drover-stall-prompt "the Drone build"))
    (drover-stall-test-change (list (drover-stall-test-session "s1")))
    (should-not drover-stall-test--submitted)
    (should-not drover-stall-test--asked)
    (should (eq (drover-stall-test-state "s1") 'own))))

(ert-deftest drover-stall-test-long-reply-not-asked ()
  "A final reply as long as the threshold is a finished turn: no model is asked."
  (drover-stall-test-with
    (drover-stall-test-recap "s1" (concat "I'll go on once the build passes. " (make-string 400 ?x)))
    (drover-stall-test-change (list (drover-stall-test-session "s1")))
    (should-not drover-stall-test--asked)
    (should-not drover-stall-test--submitted)
    (should (eq (drover-stall-test-state "s1") 'finished))))

(ert-deftest drover-stall-test-user-or-nothing ()
  "A turn waiting on its user, or on nothing, or the model failing, prompts nothing."
  (drover-stall-test-with
    (setq drover-stall-test--answer "WAITS: yes\nON: user\nWHAT: your approval")
    (drover-stall-test-recap "s1" "Approve the push?")
    (drover-stall-test-change (list (drover-stall-test-session "s1")))
    (should (eq (drover-stall-test-state "s1") 'user))
    (setq drover-stall-test--answer "WAITS: no\nON: other\nWHAT: none")
    (drover-stall-test-recap "s2" "Done.")
    (drover-stall-test-change (list (drover-stall-test-session "s1") (drover-stall-test-session "s2")))
    (should (eq (drover-stall-test-state "s2") 'finished))
    (setq drover-stall-test--answer nil)
    (drover-stall-test-recap "s3" "Waiting.")
    (drover-stall-test-change (list (drover-stall-test-session "s1") (drover-stall-test-session "s2")
                                    (drover-stall-test-session "s3")))
    (should (eq (drover-stall-test-state "s3") 'unknown))
    (should-not drover-stall-test--submitted)))

(ert-deftest drover-stall-test-never-prompted ()
  "A subagent, an archived session, one waiting on a request or not watched is never prompted."
  (drover-stall-test-with
    (dolist (id '("sub" "arch" "ask" "off"))
      (drover-stall-test-recap id "Waiting for the build."))
    (drover-set-stall-watch (drover-stall-test-session "off") nil)
    (drover-stall-test-change
     (list (drover-stall-test-session "parent" :status 'working)
           (drover-stall-test-session "sub" :parent "parent")
           (drover-stall-test-session "arch" :archived 900.0)
           (drover-stall-test-session "ask" :status 'waiting
                                      :requests '((:kind question :summary "Which branch?")))
           (drover-stall-test-session "off")))
    (should-not drover-stall-test--asked)
    (should-not drover-stall-test--submitted)
    ;; The record tells the choice, which peers are served.
    (should (drover-session-unwatched (drover-index-session '(stub . "off"))))
    (should-not (drover-stall-watch-p (drover-index-session '(stub . "off"))))
    (should (drover-stall-watch-p (drover-index-session '(stub . "ask"))))))

(ert-deftest drover-stall-test-waits-for-work-then-prompts ()
  "With work left running, the turn waits for it; once it ended and no turn came, a prompt goes."
  (drover-stall-test-with
    (drover-stall-test-recap "s1" "The suite runs in the background; I'll report when it ends.")
    (drover-stall-test-change (list (drover-stall-test-session "s1" :background '("make test"))))
    (should (eq (drover-stall-test-state "s1") 'work))
    (should-not drover-stall-test--submitted)
    ;; The work ends, and the harness starts no turn.
    (drover-stall-test-change (list (drover-stall-test-session "s1" :updated 1001.0)))
    (should (length= drover-stall-test--submitted 1))
    (should (eq (drover-stall-test-state "s1") 'prompted))))

(ert-deftest drover-stall-test-turn-after-work-prompts-nothing ()
  "A turn the harness starts with the work's result supersedes the wait."
  (drover-stall-test-with
    (drover-stall-test-recap "s1" "The suite runs in the background; I'll report when it ends.")
    (drover-stall-test-change (list (drover-stall-test-session "s1" :background '("make test"))))
    (should (eq (drover-stall-test-state "s1") 'work))
    (drover-stall-test-change (list (drover-stall-test-session "s1" :status 'working :updated 1001.0)))
    (should (eq (drover-stall-test-state "s1") 'superseded))
    ;; That turn ends with a long report: nothing to do.
    (drover-stall-test-recap "s1" (make-string 500 ?r) "<background-result>")
    (drover-stall-test-change (list (drover-stall-test-session "s1" :updated 1002.0)))
    (should (eq (drover-stall-test-state "s1") 'finished))
    (should-not drover-stall-test--submitted)))

(ert-deftest drover-stall-test-turn-during-grace-prompts-nothing ()
  "A turn that ran while drover waited for one, its recap changed, prompts nothing."
  (drover-stall-test-with
    (drover-stall-test-recap "s1" "The suite runs; I'll report when it ends.")
    (drover-stall-test-change (list (drover-stall-test-session "s1" :background '("make test"))))
    (setq drover-stall-test--served (list (drover-stall-test-session "s1" :updated 1001.0)))
    (drover-backend-changed 'stub)
    (drover-changed-now)
    (should (eq (drover-stall-test-state "s1") 'grace))
    ;; A turn came and went before the grace ended, unseen by the list.
    (drover-stall-test-recap "s1" "The suite passed." "<background-result>")
    (drover-stall-test-run)
    (should (eq (drover-stall-test-state "s1") 'superseded))
    (should-not drover-stall-test--submitted)))

(ert-deftest drover-stall-test-scheduled-wakes-it ()
  "A prompt queued for the conversation, or an automation it made, will wake it."
  (drover-stall-test-with
    (let ((session (drover-stall-test-session "s1")))
      (cl-letf (((symbol-function 'drover-schedule--jobs)
                 (lambda () (list (list :status 'pending :link "agent-session:stub/s1"))))
                ((symbol-function 'drover-schedule-load) #'ignore))
        (should (drover-stall--scheduled-p session nil)))
      (cl-letf (((symbol-function 'drover-schedule--jobs)
                 (lambda () (list (list :status 'sent :link "agent-session:stub/s1")
                                  (list :status 'pending :link "agent-session:stub/s2")
                                  (list :status 'pending :link "agent-session://reaver/stub/s1"))))
                ((symbol-function 'drover-schedule-load) #'ignore))
        (should-not (drover-stall--scheduled-p session nil))
        (should (drover-stall--scheduled-p session (list (list :status 'active :session "s1"))))
        (should-not (drover-stall--scheduled-p session (list (list :status 'paused :session "s1"))))
        (should (drover-stall--scheduled-p
                 session (list (list :status 'active :session "ses_other"
                                     :action (list :type 'prompt :to "session s1")))))))))

(ert-deftest drover-stall-test-scheduled-prompts-nothing ()
  "A turn waiting with something scheduled for it is left to that."
  (drover-stall-test-with
    (cl-letf (((symbol-function 'drover-automations-read-fresh)
               (lambda (callback &optional _seconds)
                 (funcall callback (list (list :status 'active :session "s1")) nil))))
      (drover-stall-test-recap "s1" "I'll check the review at 15:47.")
      (drover-stall-test-change (list (drover-stall-test-session "s1")))
      (should (eq (drover-stall-test-state "s1") 'scheduled))
      (should-not drover-stall-test--submitted))))

(defun drover-stall-test-call (id started timeout)
  "Return a shell command ID started at STARTED with a TIMEOUT in seconds."
  (list :id id :command "make test -j8" :started started :timeout timeout))

(ert-deftest drover-stall-test-overdue-call-flagged ()
  "A command run past its timeout makes its session need the user, until seen."
  (drover-stall-test-with
    (let ((now (float-time)))
      (setf (alist-get "s1" drover-stall-test--calls nil nil #'equal)
            (list (drover-stall-test-call "sh_1" (- now 700) 600)))
      (drover-stall-test-change (list (drover-stall-test-session "s1" :status 'working)))
      (let ((record (drover-index-session '(stub . "s1"))))
        (should (eq (drover-session-status record) 'failed))
        (should (eq (drover-session-turn-status record) 'working))
        (should (drover-session-turn-active-p record))
        (should (drover-session-attention-p record))
        (should (drover-notify-told-p record))
        (should (string-match-p "\\`Running past its 10 min timeout since [0-9:]+: make test -j8\\'"
                                (drover-session-overdue record)))
        (should (equal (drover-session-detail record) (drover-session-overdue record)))
        (should (string-search "overdue:" (drover-session-need-signature record)))
        ;; Looked at: seen, and flagged no more while it runs.
        (drover-backend-call record :mark-seen))
      (should (equal drover-stall-test--seen '("s1")))
      (let ((record (drover-index-session '(stub . "s1"))))
        (should (eq (drover-session-status record) 'working))
        (should-not (drover-session-overdue record)))
      (clrhash drover-stall--calls-looked)
      (drover-stall-test-change (list (drover-stall-test-session "s1" :status 'working :updated 1001.0)))
      (should-not (drover-session-overdue (drover-index-session '(stub . "s1"))))
      (should-not drover-stall-test--submitted))))

(ert-deftest drover-stall-test-overdue-call-ends ()
  "A flag goes as its command ends, and a command within its timeout is timed."
  (drover-stall-test-with
    (let ((now (float-time)))
      (setf (alist-get "s1" drover-stall-test--calls nil nil #'equal)
            (list (drover-stall-test-call "sh_1" (- now 200) 120)
                  (drover-stall-test-call "sh_2" (- now 10) 600)))
      (drover-stall-test-change (list (drover-stall-test-session "s1" :status 'done :background '("x" "y"))))
      (should (drover-session-overdue (drover-index-session '(stub . "s1"))))
      ;; The second's timeout is timed.
      (should (<= (gethash '(stub . "s1") drover-stall--deadlines) (+ now 591)))
      (should (timerp drover-stall--deadline-timer))
      ;; The first ends.
      (setf (alist-get "s1" drover-stall-test--calls nil nil #'equal)
            (list (drover-stall-test-call "sh_2" (- now 10) 600)))
      (clrhash drover-stall--calls-looked)
      (drover-stall-test-change (list (drover-stall-test-session "s1" :status 'done :background '("y")
                                                                 :updated 1001.0)))
      (let ((record (drover-index-session '(stub . "s1"))))
        (should-not (drover-session-overdue record))
        (should (eq (drover-session-status record) 'done)))
      ;; Its timeout passes: the timer flags it.
      (setf (alist-get "s1" drover-stall-test--calls nil nil #'equal)
            (list (drover-stall-test-call "sh_2" (- now 700) 600)))
      (puthash '(stub . "s1") (- now 1) drover-stall--deadlines)
      (drover-stall--deadlines-due)
      (drover-changed-now)
      (should (string-search "sh_2" (format "%S" (gethash '(stub . "s1") drover-stall--overdue)))))))

(ert-deftest drover-stall-test-overdue-not-watched ()
  "A conversation the watch is off for is not flagged; turning it off takes a flag off."
  (drover-stall-test-with
    (let ((now (float-time)))
      (setf (alist-get "s1" drover-stall-test--calls nil nil #'equal)
            (list (drover-stall-test-call "sh_1" (- now 700) 600)))
      (drover-stall-test-change (list (drover-stall-test-session "s1" :status 'working)))
      (should (drover-session-overdue (drover-index-session '(stub . "s1"))))
      (drover-toggle-stall-watch (drover-index-session '(stub . "s1")))
      (drover-changed-now)
      (let ((record (drover-index-session '(stub . "s1"))))
        (should-not (drover-session-overdue record))
        (should (drover-session-unwatched record))
        (should (eq (drover-session-status record) 'working)))
      ;; Kept for the conversation.
      (should (file-exists-p (drover-stall-unwatched-file))))))

(ert-deftest drover-stall-test-overdue-subagent-needs-user ()
  "A subagent shown failed for a command past its timeout did not end: it needs the user."
  (drover-stall-test-with
    (setf (alist-get "sub" drover-stall-test--calls nil nil #'equal)
          (list (drover-stall-test-call "sh_1" (- (float-time) 700) 600)))
    (drover-stall-test-change (list (drover-stall-test-session "parent" :status 'working)
                                    (drover-stall-test-session "sub" :status 'working :parent "parent")))
    (let ((record (drover-index-session '(stub . "sub"))))
      (should (eq (drover-session-status record) 'failed))
      (should-not (drover-session-ended-subagent-p record))
      (should (drover-session-attention-p record)))))

(provide 'drover-stall-test)
;;; drover-stall-test.el ends here
