;;; drover-failing-test.el --- Tests of the routines given to agents  -*- lexical-binding: t; -*-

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

;; The routines are plists the tests make, as `drover-routines-recent'
;; returns them; reading them is tested with `drover-routines'.  What is
;; given goes through the queue of scheduled prompts of
;; `drover-schedule-test-state' to sessions of the fake backend.

;;; Code:

(require 'drover-test-helpers)
(require 'drover-schedule-test)
(require 'drover-failing)

(defconst drover-failing-test-now 1796000000.0
  "The time the tests look at the routines.")

(defvar drover-failing-test-routines nil
  "The routines this host has, as `drover-routines-recent' returns them.")

(defun drover-failing-test-runs (&rest runs)
  "Return RUNS, each (SECONDS-AGO OUTCOME), oldest first, as routines have them."
  (mapcar (lambda (run)
            (let ((time (- drover-failing-test-now (car run))))
              (list :time time :ended time :outcome (cadr run) :output (format "error at %d" (car run)))))
          runs))

(defun drover-failing-test-routine (runs &rest properties)
  "Return an active routine of RUNS that runs again tomorrow, with PROPERTIES."
  (append properties
          (list :source "automation" :id "aut_1" :name "Nightly check" :trigger "every 1 day"
                :status "active" :next (+ drover-failing-test-now 86400)
                :text "make check" :directory temporary-file-directory
                :updated drover-failing-test-now
                :owner nil :runs (apply #'drover-failing-test-runs runs))))

(defun drover-failing-test-due (routine &optional entry)
  "Return how many times ROUTINE is given in a row when due, or nil.
ENTRY is what was given of it last."
  (plist-get (drover-failing--due routine entry drover-failing-test-now) :count))

(defmacro drover-failing-test-with (&rest body)
  "Run BODY with an empty queue, nothing given, and `drover-failing-test-routines'."
  (declare (indent 0) (debug t))
  `(drover-schedule-test-state
     (let ((drover-failing--given nil)
           (drover-failing--refused (make-hash-table :test #'equal))
           (drover-failing-test-routines nil)
           (drover-test-create-error nil))
       (cl-letf (((symbol-function 'drover-routines-recent)
                  (lambda (_since _until) drover-failing-test-routines))
                 ;; The prompts stay in the queue, which has its own tests.
                 ((symbol-function 'drover-schedule--arm) #'ignore))
         ,@body))))

(defun drover-failing-test-queued ()
  "Return the prompts queued, oldest first, as (LINK . PROMPT)."
  (reverse (mapcar (lambda (job) (cons (plist-get job :link) (plist-get job :prompt)))
                   (drover-schedule--jobs))))

;;;; When

(ert-deftest drover-failing-test-due-first-failure ()
  "A routine that runs again in over an hour, or never, is given at its first failure."
  (should (eql (drover-failing-test-due (drover-failing-test-routine '((90000 "fired") (60 "failed")))) 1))
  (should (eql (drover-failing-test-due (drover-failing-test-routine '((60 "failed")) :status "done" :next nil)) 1))
  (should (eql (drover-failing-test-due (drover-failing-test-routine '((60 "failed")) :source "once"
                                                                     :status "failed" :next nil))
               1))
  (should-not (drover-failing-test-due (drover-failing-test-routine '((90000 "failed") (60 "fired")))))
  (should-not (drover-failing-test-due (drover-failing-test-routine '((60 "late")))))
  (should-not (drover-failing-test-due (drover-failing-test-routine nil))))

(ert-deftest drover-failing-test-due-patience ()
  "A routine that runs again soon, or at an event, is given after three failures in a row."
  (dolist (next (list (+ drover-failing-test-now 900) (- drover-failing-test-now 60) nil))
    (should-not (drover-failing-test-due (drover-failing-test-routine '((1800 "failed") (900 "failed")) :next next)))
    (should-not (drover-failing-test-due (drover-failing-test-routine
                                          '((2700 "failed") (1800 "fired") (900 "failed") (60 "failed")) :next next)))
    ;; A run skipped tells nothing either way.
    (should (eql (drover-failing-test-due (drover-failing-test-routine
                                           '((2700 "failed") (1800 "failed") (900 "skipped") (60 "failed")) :next next))
                 1))))

(ert-deftest drover-failing-test-due-settled ()
  "One paused, cancelled or deleted is settled, unless OpenCode paused it as its run failed."
  (let ((runs '((600 "failed"))))
    (should-not (drover-failing-test-due (drover-failing-test-routine runs :status "paused")))
    (should (eql (drover-failing-test-due (drover-failing-test-routine
                                           runs :status "paused" :updated (- drover-failing-test-now 600)))
                 1))
    (should-not (drover-failing-test-due (drover-failing-test-routine runs :status "deleted")))
    (should-not (drover-failing-test-due (drover-failing-test-routine runs :status "cancelled")))))

(ert-deftest drover-failing-test-due-stuck ()
  "A prompt stuck for over an hour is given once for as long as it is, however often its routine runs."
  (let* ((now drover-failing-test-now)
         (stuck (lambda (seconds &optional since)
                  (drover-failing-test-routine nil :source "once" :status "waiting" :next nil
                                               :stuck (list :since (or since (- now 200000)) :seconds seconds
                                                            :id "job-1" :output "no such folder"))))
         (due (drover-failing--due (funcall stuck 3700) nil now)))
    (should-not (drover-failing-test-due (funcall stuck 3500)))
    (should (plist-get due :stuck))
    (should (eq (plist-get due :next) 'never))
    (should (equal (plist-get (car (plist-get due :streak)) :output) "no such folder"))
    (let ((entry (list :upto (drover-failing--run-time (car (plist-get due :streak))) :at now :count 1)))
      (should-not (drover-failing--due (funcall stuck 90000) entry (+ now 86400)))
      ;; Stuck anew, as after Emacs restarted.
      (should (eql (plist-get (drover-failing--due
                               (funcall stuck 3700 (+ now 7200)) entry (+ now 11000))
                              :count)
                   2)))
    (should (eql (drover-failing-test-due (drover-failing-test-routine
                                           nil :source "recurring" :status "pending" :next (+ now 900)
                                           :stuck (list :since (- now 3700) :seconds 3700)))
                 1))))

(ert-deftest drover-failing-test-due-recent ()
  "A routine that failed over a day ago is left as it is."
  (should-not (drover-failing-test-due (drover-failing-test-routine '((90000 "failed")) :status "done"))))

(ert-deftest drover-failing-test-due-again ()
  "One given is given again only for failures after its agent's hour, three times at most.
A run that succeeds starts the count anew."
  (let* ((now drover-failing-test-now)
         (given (lambda (ago count) (list :upto (- now ago) :at (- now ago) :count count)))
         (daily (drover-failing-test-routine '((86400 "failed") (60 "failed")))))
    (should-not (drover-failing-test-due (drover-failing-test-routine '((600 "failed"))) (funcall given 600 1)))
    ;; It failed again while the agent was at it.
    (should-not (drover-failing-test-due (drover-failing-test-routine '((1800 "failed") (60 "failed")))
                                         (funcall given 1800 1)))
    (should (eql (drover-failing-test-due daily (funcall given 86400 1)) 2))
    (should (eql (drover-failing-test-due daily (funcall given 86400 2)) 3))
    (should-not (drover-failing-test-due daily (funcall given 86400 3)))
    (should (eql (drover-failing-test-due
                  (drover-failing-test-routine '((86400 "failed") (4000 "fired") (60 "failed"))) (funcall given 86400 3))
                 1))
    ;; Often: three more past the hour.
    (let ((soon (+ now 900)))
      (should-not (drover-failing-test-due
                   (drover-failing-test-routine '((9000 "failed") (6000 "failed") (3000 "failed") (60 "failed")) :next soon)
                   (funcall given 9000 1)))
      (should (eql (drover-failing-test-due
                    (drover-failing-test-routine
                     '((9000 "failed") (4500 "failed") (3000 "failed") (60 "failed")) :next soon)
                    (funcall given 9000 1))
                   2)))))

;;;; To whom

(ert-deftest drover-failing-test-given-to-creator ()
  "A failing prompt goes to the session that scheduled it, once, and what was given survives a restart."
  (drover-failing-test-with
    (drover-schedule-test-session :directory temporary-file-directory)
    (setq drover-failing-test-routines
          (list (drover-failing-test-routine '((60 "failed")) :source "recurring" :id "job-1" :status "pending"
                                             :link "agent-session:claude-code/other"
                                             :by-link "agent-session:claude-code/fixture-session")))
    (should (equal (drover-failing-check drover-failing-test-now) '("job-1")))
    (pcase-let ((`((,link . ,prompt)) (drover-failing-test-queued)))
      (should (equal link "agent-session:claude-code/fixture-session"))
      (dolist (told '("Nightly check" "job-1" "every 1 day" "It failed once" "error at 60" "make check" "“Done:”"))
        (should (string-search told prompt)))
      (should-not (string-search "started for it" prompt))
      (should (string-search "It was created here." prompt))
      (should-not (string-search "will not be given again" prompt)))
    (should-not (drover-failing-check (+ drover-failing-test-now 300)))
    (setq drover-failing--given nil)
    (should-not (drover-failing-check (+ drover-failing-test-now 600)))
    (should (length= (drover-failing-test-queued) 1))
    ;; The queue names what sent it, which routines leave out.
    (should (equal (plist-get (car (drover-schedule--jobs)) :origin) "failing"))))

(ert-deftest drover-failing-test-given-to-new-session ()
  "A failing routine whose creator is archived, or not known, goes to a session started for it."
  (dolist (archived '(t nil))
    (drover-failing-test-with
      (when archived
        (drover-schedule-test-session :directory temporary-file-directory :archived 5.0))
      (let ((gone (file-name-concat temporary-file-directory "drover-no-such" "worktree")))
        (setq drover-failing-test-routines
              (list (drover-failing-test-routine '((60 "failed")) :source "recurring" :id "job-1" :status "pending"
                                                 :directory gone :by-link "agent-session:claude-code/fixture-session")))
        (cl-letf (((symbol-function 'drover-test--create)
                   (lambda (directory engine options then _else)
                     (push (list :create directory engine options) drover-test-calls)
                     (let ((session (drover-test-session "new" :engine 'claude-code :engine-id "new-session"
                                                         :directory directory)))
                       (drover-test-serve (append drover-test-sessions (list session)))
                       (funcall then session)))))
          (drover-schedule-test--register)
          (drover-failing-check drover-failing-test-now))
        (pcase-let ((`(:create ,directory ,_ ,options) (assq :create drover-test-calls)))
          ;; Its worktree deleted, the nearest directory above it.
          (should (equal (file-name-as-directory (file-truename directory))
                         (file-name-as-directory (file-truename temporary-file-directory))))
          (should (plist-get options :hidden))
          (should (equal (plist-get options :title) "Failing job: Nightly check")))
        (pcase-let ((`((,link . ,prompt)) (drover-failing-test-queued)))
          (should (equal link "agent-session:claude-code/new-session"))
          (should (string-search "This session was started for it" prompt)))))))

(ert-deftest drover-failing-test-given-past-itself ()
  "A prompt that did not reach a session is not told to that session, which scheduled it."
  (drover-failing-test-with
    (drover-schedule-test-session :directory temporary-file-directory)
    (let ((itself "agent-session:claude-code/fixture-session"))
      (should-not (drover-failing--target
                   (drover-failing-test-routine '((60 "failed")) :source "once" :link itself :by-link itself)))
      (should-not (drover-failing--target (drover-failing-test-routine '((60 "failed")) :source "once" :link itself)))
      (should (drover-failing--target
               (drover-failing-test-routine '((60 "failed")) :source "once" :by-link itself
                                            :link "agent-session:claude-code/other"))))
    ;; Nor to one whose directory was deleted.
    (drover-schedule-test-session :directory "/drover-no-such/worktree/")
    (should-not (drover-failing--target
                 (drover-failing-test-routine '((60 "failed")) :source "once"
                                              :by-link "agent-session:claude-code/fixture-session"
                                              :link "agent-session:claude-code/other")))))

(ert-deftest drover-failing-test-undelivered ()
  "What an agent could not be told goes to a new session, and to the user once that one fails too."
  (drover-failing-test-with
    (drover-schedule-test-session :directory temporary-file-directory)
    (setq drover-failing-test-routines
          (list (drover-failing-test-routine '((60 "failed")) :source "once" :id "job-1" :status "failed"
                                             :link "agent-session:claude-code/other"
                                             :by-link "agent-session:claude-code/fixture-session")))
    (let ((warned nil))
      (cl-letf (((symbol-function 'drover-warn) (lambda (&rest args) (push (apply #'format args) warned)))
                ((symbol-function 'drover-test--create)
                 (lambda (directory _engine _options then _else)
                   (let ((session (drover-test-session "new" :engine 'claude-code :engine-id "new-session"
                                                       :directory directory)))
                     (drover-test-serve (append drover-test-sessions (list session)))
                     (funcall then session)))))
        (drover-schedule-test--register)
        (drover-failing-check drover-failing-test-now)
        (drover-schedule--status (car (drover-schedule--jobs)) 'failed "it takes no prompt")
        (drover-failing-check (+ drover-failing-test-now 300))
        (pcase-let ((`((,link . ,prompt)) (drover-failing-test-queued)))
          (should (equal link "agent-session:claude-code/new-session"))
          (should (string-search "It failed once" prompt)))
        (should-not warned)
        ;; Stuck counts as failed, once long enough.
        (let ((job (car (drover-schedule--jobs)))
              (stuck 60))
          (drover-schedule--status job 'waiting "its buffer shows no session yet")
          (cl-letf (((symbol-function 'drover-schedule-stuck) (lambda (_job) (cons 0 stuck))))
            (drover-failing-check (+ drover-failing-test-now 600))
            (should (length= (drover-schedule--jobs) 1))
            (setq stuck 3700)
            (drover-failing-check (+ drover-failing-test-now 4300))))
        (should-not (drover-schedule--jobs))
        (should (length= warned 1))
        (should-not (drover-failing-check (+ drover-failing-test-now 4600)))
        (should (length= warned 1))))))

(ert-deftest drover-failing-test-sent-forgotten ()
  "A prompt that reached its agent leaves the queue, and no failure is told."
  (drover-failing-test-with
    (drover-schedule-test-session :directory temporary-file-directory)
    (setq drover-failing-test-routines
          (list (drover-failing-test-routine '((60 "failed")) :source "once" :id "job-1" :status "failed"
                                             :link "agent-session:claude-code/other"
                                             :by-link "agent-session:claude-code/fixture-session")))
    (drover-failing-check drover-failing-test-now)
    (drover-schedule--status (car (drover-schedule--jobs)) 'sent)
    (should-not (drover-failing-check (+ drover-failing-test-now 300)))
    (should-not (drover-schedule--jobs))))

(ert-deftest drover-failing-test-opencode-owner ()
  "An automation goes to its creator as OpenCode's service tells it, listed by drover or not."
  (drover-failing-test-with
    (let ((owner (list :id "ses_1" :title "Build" :directory temporary-file-directory :archived nil)))
      (cl-letf (((symbol-function 'drover-backends) (lambda (&rest _) '(opencode fake))))
        (should (equal (drover-failing--target (drover-failing-test-routine '((60 "failed")) :owner owner))
                       (list :link "agent-session:opencode/ses_1" :backend 'opencode
                             :directory (file-name-as-directory temporary-file-directory) :title "Build")))
        (should-not (drover-failing--target
                     (drover-failing-test-routine '((60 "failed")) :owner (plist-put (copy-sequence owner) :archived t))))
        (should-not (drover-failing--target (drover-failing-test-routine '((60 "failed")) :owner nil)))))))

(ert-deftest drover-failing-test-refused ()
  "A failing routine no session took is tried again an hour later, not at each look."
  (drover-failing-test-with
    (let ((drover-test-create-error "no such model")
          (warned 0))
      (cl-letf (((symbol-function 'drover-warn) (lambda (&rest _) (cl-incf warned))))
        (setq drover-failing-test-routines (list (drover-failing-test-routine '((60 "failed")))))
        (should (drover-failing-check drover-failing-test-now))
        (should (= warned 1))
        (should-not (gethash "aut_1" (drover-failing--table)))
        (should-not (drover-failing-check (+ drover-failing-test-now 300)))
        ;; Tried again, and the user told once.
        (should (drover-failing-check (+ drover-failing-test-now 3700)))
        (should (= warned 1))
        (should-not (drover-failing-test-queued))))))

;;;; What it is told, and the mode

(ert-deftest drover-failing-test-prompt ()
  "The prompt shows the newest failures, fenced and without secrets, and says when it is the last."
  (let* ((routine (drover-failing-test-routine
                   '((86400 "failed") (7200 "failed") (3600 "failed") (60 "failed")) :text "echo ```\nrm x"))
         (due (list :streak (drover-failing--streak routine) :next 'never :count 3)))
    (plist-put (car (plist-get due :streak)) :output "token ghp_0123456789abcdef0123456789abcdef0123 refused")
    (let ((prompt (drover-failing--prompt routine due nil)))
      (should (string-search "Your automation tools" prompt))
      (should (string-search "4 times in a row" prompt))
      (should (string-search "It will not run again by itself." prompt))
      (should (string-search "error at 7200" prompt))
      (should-not (string-search "error at 86400" prompt))
      (should-not (string-search "ghp_0123456789abcdef" prompt))
      (should (string-search "````\necho ```\nrm x\n````" prompt))
      (should (string-search "given to an agent 2 times before" prompt)))))

(ert-deftest drover-failing-test-prompt-stuck ()
  "The prompt of one stuck tells since when, where it was to go, and how to send or cancel it."
  (let* ((routine (drover-failing-test-routine nil :source "once" :id "job-1" :status "waiting" :next nil
                                               :title "Work" :link "agent-session:claude-code/other"
                                               :stuck (list :since (- drover-failing-test-now 4000) :seconds 4000
                                                            :id "job-1" :output "its buffer shows no session yet")))
         (prompt (drover-failing--prompt routine (drover-failing--due routine nil drover-failing-test-now) t)))
    (dolist (told (list (format "has not gone since %s" (drover-failing--time (- drover-failing-test-now 4000)))
                        "its buffer shows no session yet"
                        "the session “Work” (agent-session:claude-code/other)"
                        "(drover-schedule-retry-job (drover-schedule-job \"job-1\") t)"
                        "(drover-schedule-cancel (drover-schedule-job \"job-1\"))"
                        "This session was started for it"))
      (should (string-search told prompt)))))

(ert-deftest drover-failing-test-on-as-drover-starts ()
  (require 'drover)
  (should (memq #'drover-failing-mode drover-start-hook)))

(ert-deftest drover-failing-test-mode ()
  "The mode looks at the routines from a timer, and stops as it is turned off."
  (drover-failing-test-with
    (unwind-protect
        (progn
          (drover-failing-mode 1)
          (should (memq drover-failing--timer timer-list))
          (setq drover-failing-test-routines
                (list (drover-failing-test-routine '((60 "failed")) :source "recurring"
                                                   :by-link "agent-session:claude-code/fixture-session")))
          (drover-schedule-test-session :directory temporary-file-directory)
          (cl-letf (((symbol-function 'float-time) (lambda (&rest _) drover-failing-test-now)))
            (drover-failing--look))
          (should (length= (drover-failing-test-queued) 1)))
      (drover-failing-mode -1))
    (should-not drover-failing--timer)))

(provide 'drover-failing-test)
;;; drover-failing-test.el ends here
