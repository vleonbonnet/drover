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
;; wake them for, prompted once.  The backend is a fake one, named stub,
;; whose sessions, recaps and prompts the tests set; the cheap model
;; answers what `drover-stall-test--answer' holds.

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

(defvar drover-stall-test--submitted nil
  "The prompts the fake backend took, newest first, as (ID . TEXT).")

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
             (drover-stall-test--submitted nil)
             (drover-stall-test--answer "ASKS: no\nWAITS: yes\nWHAT: the Drone build")
             (drover-stall-test--asked nil)
             (drover-stall-delay 0)
             (drover-stall-grace 0)
             (drover-stall-catch-up most-positive-fixnum)
             (drover-stall-reply-threshold 400)
             (drover-stall--unwatched nil)
             (drover-stall--turns nil)
             (drover-stall--unwatched-copies (make-hash-table :test #'eq :weakness 'key))
             (drover-stall--seen-updated (make-hash-table :test #'equal))
             (drover-stall--queue (make-hash-table :test #'equal))
             (drover-stall--queue-timer nil)
             (drover-stall--asking (make-hash-table :test #'equal))
             (drover-stall--graces (make-hash-table :test #'equal))
             (drover-stall--warned nil)
             (drover-stall--waits (make-hash-table :test #'equal))
             (drover-stall-function #'drover-stall--record)
             (drover-background-waited-function #'drover-stall-background-waited-p)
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
                    (funcall then)))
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
  (should (equal (drover-stall-parse "ASKS: no\nWAITS: yes\nWHAT: the Drone build of PR 217.")
                 '(:asks nil :waits t :what "the Drone build of PR 217")))
  (should (equal (drover-stall-parse "**ASKS:** Yes\n**WAITS:** no\n**WHAT:** none")
                 '(:asks t :waits nil :what nil)))
  (should (equal (drover-stall-parse "asks: no\nwaits: no\nwhat: none")
                 '(:asks nil :waits nil :what nil)))
  ;; Half an answer could hide a question.
  (should-not (drover-stall-parse "WAITS: yes\nWHAT: the Drone build"))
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
    (setq drover-stall-test--answer "ASKS: yes\nWAITS: no\nWHAT: none")
    (drover-stall-test-recap "s1" "Approve the push?")
    (drover-stall-test-change (list (drover-stall-test-session "s1")))
    (should (eq (drover-stall-test-state "s1") 'user))
    (setq drover-stall-test--answer "ASKS: no\nWAITS: no\nWHAT: none")
    (drover-stall-test-recap "s2" "Done.")
    (drover-stall-test-change (list (drover-stall-test-session "s1") (drover-stall-test-session "s2")))
    (should (eq (drover-stall-test-state "s2") 'nothing))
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

(ert-deftest drover-stall-test-choice-kept ()
  "The choice of a conversation shows in its record, is kept, and comes back."
  (drover-stall-test-with
    (drover-stall-test-change (list (drover-stall-test-session "s1" :status 'working)))
    (let ((key '(stub . "s1")))
      (should-not (drover-session-unwatched (drover-index-session key)))
      (drover-toggle-stall-watch (drover-index-session key))
      (drover-changed-now)
      (should (drover-session-unwatched (drover-index-session key)))
      (should (eq (drover-session-status (drover-index-session key)) 'working))
      ;; Kept for the conversation, read again after a restart.
      (should (file-exists-p (drover-stall-unwatched-file)))
      (setq drover-stall--unwatched nil)
      (should-not (drover-stall-watch-p (drover-index-session key)))
      (drover-toggle-stall-watch (drover-index-session key))
      (drover-changed-now)
      (should-not (drover-session-unwatched (drover-index-session key))))))

(ert-deftest drover-stall-test-reads-older-file ()
  "The turns of a file an older drover wrote read, what it noted besides left out."
  (drover-stall-test-with
    (drover-write-data (drover-stall-file) "Turns and commands" drover-stall--version :entries
                       '((turn (stub . "s1") "sig" prompted "the build" 1000.0)
                         (seen (stub . "s1") "toolu_1" 1001.0)))
    (setq drover-stall--turns nil)
    (should (eq (drover-stall-test-state "s1") 'prompted))
    (drover-stall--save)
    (should (equal (drover-read-data (drover-stall-file) drover-stall--version :entries)
                   '((turn (stub . "s1") "sig" prompted "the build" 1000.0))))))

;;;; What a session its work keeps working shows

(defconst drover-stall-test--answers
  '((work . "ASKS: no\nWAITS: yes\nWHAT: the test suite")
    (user . "ASKS: yes\nWAITS: no\nWHAT: none")
    (both . "ASKS: yes\nWAITS: yes\nWHAT: the running deploy")
    (nothing . "ASKS: no\nWAITS: no\nWHAT: none"))
  "What the fake cheap model answers of a turn, by what it waits on.")

(defun drover-stall-test-shown (id)
  "Return the status the fake session ID shows."
  (drover-session-status (drover-index-session (cons 'stub id))))

(defun drover-stall-test-keep-working (id)
  "Have work left running keep the fake session ID working."
  (drover-set-background-work (drover-stall-test-session id) t))

(ert-deftest drover-stall-test-work-keeps-working-while-waited ()
  "Chosen, work left running keeps a session working while its turn waits on it.
On 2027-01-02 two sessions asked their user a question and showed as
working for hours, one behind SSH tunnels, which never end; a third
asked one while it waited for a deploy."
  (drover-stall-test-with
    (pcase-dolist (`(,id ,waits ,shown) '(("work" work working) ("user" user done) ("both" both done)
                                          ("nothing" nothing done) ("failed" nil done)))
      (ert-info (id :prefix "Turn: ")
        (drover-stall-test-keep-working id)
        (setq drover-stall-test--answer (alist-get waits drover-stall-test--answers))
        (drover-stall-test-recap id (concat (make-string 1000 ?x) "\n\nDo you approve plan 2?"))
        ;; Not read yet: as the user chose.
        (setq drover-stall-test--served (list (drover-stall-test-session id :background '("Tunnel"))))
        (drover-backend-changed 'stub)
        (drover-changed-now)
        (should (eq (drover-stall-test-shown id) 'working))
        (drover-stall-test-run)
        (drover-changed-now)
        (should (eq (drover-stall-test-shown id) shown))
        (should (eq (drover-session-turn-status (drover-index-session (cons 'stub id))) 'done))
        (should (eq (drover-session-attention-p (drover-index-session (cons 'stub id))) (eq shown 'done)))
        (should-not drover-stall-test--submitted)))))

(ert-deftest drover-stall-test-next-turn-read-anew ()
  "What a turn waited on says nothing of the next one of its session."
  (drover-stall-test-with
    (drover-stall-test-keep-working "s1")
    (setq drover-stall-test--answer (alist-get 'user drover-stall-test--answers))
    (drover-stall-test-recap "s1" "Do you approve plan 2?")
    (drover-stall-test-change (list (drover-stall-test-session "s1" :background '("Tunnel"))))
    (should (eq (drover-stall-test-shown "s1") 'done))
    ;; Told again, the turn is not read again.
    (drover-stall-test-change (list (drover-stall-test-session "s1" :background '("Tunnel") :updated 1001.0)))
    (should (eq (drover-stall-test-shown "s1") 'done))
    (should (length= drover-stall-test--asked 1))
    ;; Nor after a restart.
    (setq drover-stall--turns nil)
    (clrhash drover-stall--waits)
    (drover-stall-test-change (list (drover-stall-test-session "s1" :background '("Tunnel") :updated 1002.0)))
    (should (eq (drover-stall-test-shown "s1") 'done))
    (should (length= drover-stall-test--asked 1))
    (drover-stall-test-change (list (drover-stall-test-session "s1" :status 'working :updated 1003.0)))
    (setq drover-stall-test--answer (alist-get 'work drover-stall-test--answers))
    (drover-stall-test-recap "s1" "Approved. I'll report once the suite ends." "apply #2")
    (setq drover-stall-test--served
          (list (drover-stall-test-session "s1" :background '("Tunnel" "make test") :updated 1004.0)))
    (drover-backend-changed 'stub)
    (drover-changed-now)
    (should (eq (drover-stall-test-shown "s1") 'working))
    (drover-stall-test-run)
    (drover-changed-now)
    (should (eq (drover-stall-test-shown "s1") 'working))
    (should (eq (drover-stall-test-state "s1") 'work))))

(ert-deftest drover-stall-test-reply-read-to-its-end ()
  "The model reads the end of a long reply, which a recap leaves out."
  (drover-stall-test-with
    (drover-stall-test-recap "s1" (concat "Plan 2 is ready.\n"
                                          (string-join (make-list 60 "- one more line of the plan") "\n")
                                          "\nDo you approve plan 2?"))
    (drover-stall-test-change (list (drover-stall-test-session "s1" :background '("Tunnel"))))
    (let ((read (car (car drover-stall-test--asked))))
      (should (string-search "Plan 2 is ready." read))
      (should (string-suffix-p "Do you approve plan 2?" read))
      (should (length< read 2200)))))

(ert-deftest drover-stall-test-long-reply-waits-for-work ()
  "A long reply whose turn left work running is watched as a short one is."
  (drover-stall-test-with
    (drover-stall-test-recap "s1" (concat (make-string 500 ?x) " I'll report when the suite ends."))
    (drover-stall-test-change (list (drover-stall-test-session "s1" :background '("make test"))))
    (should (eq (drover-stall-test-state "s1") 'work))
    (should (eq (drover-stall-test-shown "s1") 'done))
    (drover-stall-test-change (list (drover-stall-test-session "s1" :updated 1001.0)))
    (should (length= drover-stall-test--submitted 1))))

(ert-deftest drover-stall-test-work-found-after-the-turn ()
  "Work left running found once the turn was judged without it has the turn read."
  (drover-stall-test-with
    (drover-stall-test-recap "s1" (concat (make-string 500 ?x) " I'll report when the suite ends."))
    (drover-stall-test-change (list (drover-stall-test-session "s1")))
    (should (eq (drover-stall-test-state "s1") 'finished))
    (should-not drover-stall-test--asked)
    (drover-stall-test-change (list (drover-stall-test-session "s1" :background '("make test"))))
    (should (eq (drover-stall-test-state "s1") 'work))
    (should (length= drover-stall-test--asked 1))))

(ert-deftest drover-stall-test-old-turn-read-when-shown ()
  "A turn ended long ago is read when its work keeps its session working, else left."
  (drover-stall-test-with
    (let ((drover-stall-catch-up 900))
      (setq drover-stall-test--answer (alist-get 'user drover-stall-test--answers))
      (dolist (id '("shown" "left"))
        (drover-stall-test-recap id "Do you approve plan 2?"))
      (drover-stall-test-keep-working "shown")
      (drover-stall-test-change (list (drover-stall-test-session "shown" :background '("Tunnel"))
                                      (drover-stall-test-session "left" :background '("Tunnel"))))
      (should (eq (drover-stall-test-shown "shown") 'done))
      (should (eq (drover-stall-test-state "shown") 'user))
      (should-not (drover-stall-test-state "left")))))

(ert-deftest drover-stall-test-unwatched-read-for-what-it-shows ()
  "A conversation not watched is read for what it shows, never judged nor prompted."
  (drover-stall-test-with
    (drover-set-stall-watch (drover-stall-test-session "s1") nil)
    (drover-stall-test-recap "s1" "I'll report when the suite ends.")
    (drover-stall-test-change (list (drover-stall-test-session "s1" :background '("make test"))))
    (should-not drover-stall-test--asked)
    (setq drover-stall-test--answer (alist-get 'user drover-stall-test--answers))
    (drover-stall-test-keep-working "s1")
    (drover-changed-now)
    (should (eq (drover-stall-test-shown "s1") 'working))
    (drover-stall-test-run)
    (drover-changed-now)
    (should (eq (drover-stall-test-shown "s1") 'done))
    (should-not (drover-stall-test-state "s1"))
    ;; Its next turn, which waits on its work, is read anew.
    (drover-stall-test-change (list (drover-stall-test-session "s1" :status 'working :updated 1001.0)))
    (setq drover-stall-test--answer (alist-get 'work drover-stall-test--answers))
    (drover-stall-test-recap "s1" "The second suite runs.")
    (drover-stall-test-change (list (drover-stall-test-session "s1" :background '("make test") :updated 1002.0)))
    (should (eq (drover-stall-test-shown "s1") 'working))
    (drover-stall-test-change (list (drover-stall-test-session "s1" :updated 1003.0)))
    (should-not drover-stall-test--submitted)))

(ert-deftest drover-stall-test-turn-not-followed-forgotten ()
  "What a turn waited on is forgotten once its session is followed for nothing."
  (drover-stall-test-with
    (drover-set-stall-watch (drover-stall-test-session "s1") nil)
    (drover-stall-test-keep-working "s1")
    (setq drover-stall-test--answer (alist-get 'user drover-stall-test--answers))
    (drover-stall-test-recap "s1" "Do you approve plan 2?")
    (drover-stall-test-change (list (drover-stall-test-session "s1" :background '("Tunnel"))))
    (should (eq (drover-stall-test-shown "s1") 'done))
    (drover-set-background-work (drover-stall-test-session "s1") nil)
    (drover-changed-now)
    ;; A turn runs meanwhile, which waits on its work.
    (drover-stall-test-change (list (drover-stall-test-session "s1" :background '("make test") :updated 1002.0)))
    (drover-stall-test-keep-working "s1")
    (drover-changed-now)
    (should (eq (drover-stall-test-shown "s1") 'working))))

(ert-deftest drover-stall-test-own-prompt-read-for-what-it-shows ()
  "A turn drover's own prompt started is read for what it shows, and never prompted."
  (drover-stall-test-with
    (drover-stall-test-keep-working "s1")
    (setq drover-stall-test--answer (alist-get 'user drover-stall-test--answers))
    (drover-stall-test-recap "s1" "The build failed. Shall I retry?" (drover-stall-prompt "the Drone build"))
    (drover-stall-test-change (list (drover-stall-test-session "s1" :background '("Tunnel"))))
    (should (eq (drover-stall-test-shown "s1") 'done))
    (should (eq (drover-stall-test-state "s1") 'own))
    (should-not drover-stall-test--submitted)))

(ert-deftest drover-stall-test-off-keeps-working ()
  "With the watch off, nothing reads the turns: work left running keeps them working."
  (drover-stall-test-with
    (drover-stall-test-keep-working "s1")
    (setq drover-stall-test--answer (alist-get 'user drover-stall-test--answers))
    (drover-stall-test-recap "s1" "Do you approve plan 2?")
    (drover-stall-test-change (list (drover-stall-test-session "s1" :background '("Tunnel"))))
    (should (eq (drover-stall-test-shown "s1") 'done))
    ;; Turned on again while on, as drover reloads, it shows the same meanwhile.
    (drover-stall-mode 1)
    (drover-changed-now)
    (should (eq (drover-stall-test-shown "s1") 'done))
    (drover-stall-mode -1)
    (drover-changed-now)
    (should (eq (drover-stall-test-shown "s1") 'working))))

(ert-deftest drover-stall-test-turn-started-while-judged ()
  "A turn starting cancels the judgment of the one before, and the next is judged."
  (drover-stall-test-with
    (let ((cancelled 0)
          (answer nil))
      (cl-letf (((symbol-function 'drover-cheap-generate)
                 (lambda (_prompt _system callback &rest _)
                   (setq answer callback)
                   (lambda () (cl-incf cancelled) (setq answer nil)))))
        (drover-stall-test-keep-working "s1")
        (drover-stall-test-recap "s1" "Do you approve plan 2?")
        (drover-stall-test-change (list (drover-stall-test-session "s1" :background '("Tunnel"))))
        (should answer)
        (drover-stall-test-change (list (drover-stall-test-session "s1" :status 'working :updated 1001.0)))
        (should (= cancelled 1))
        (drover-stall-test-recap "s1" "I'll report when the suite ends." "apply #2")
        (drover-stall-test-change (list (drover-stall-test-session "s1" :background '("Tunnel") :updated 1002.0)))
        (should answer)
        (funcall answer (list :text (alist-get 'work drover-stall-test--answers)))
        (drover-changed-now)
        (should (eq (drover-stall-test-shown "s1") 'working))
        (should (eq (drover-stall-test-state "s1") 'work))))))

(provide 'drover-stall-test)
;;; drover-stall-test.el ends here
