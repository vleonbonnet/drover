;;; drover-automations-test.el --- Tests of the automations of agent services  -*- lexical-binding: t; -*-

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

;; The fake backend keeps automations as a service does
;; (`drover-automations-test-store'): it lists them, and pauses,
;; resumes, runs, deletes and replaces one, a moment later or at once,
;; and refuses as told.  No service is asked: the operations of the
;; OpenCode backend are checked against opencode.el's calls, stood for
;; here, with automations as the service answers them.  The list is
;; drawn in no window, and nothing is asked but through the questions
;; the tests answer.

;;; Code:

(require 'drover-schedule-test)
(require 'drover-automations)

(defvar drover-automations-test-store nil
  "The automations the fake service keeps, as a backend tells them, oldest first.")

(defvar drover-automations-test-calls nil
  "What the fake service was asked, newest first: `list', or (ACTION ID ARGUMENTS).")

(defvar drover-automations-test-failure nil
  "Why the fake service fails what it is asked next and after, a line, or nil.")

(defvar drover-automations-test-held nil
  "Answers of the fake service held back, newest first, when holding them.
Each a function of no argument giving the answer.")

(defvar drover-automations-test-hold nil
  "Non-nil when the fake service holds its answers back.")

(defvar drover-automations-test-serial 0
  "The number of the last automation the fake service created.")

(defun drover-automations-test-automation (id &rest properties)
  "Return an automation ID as a backend tells one, with PROPERTIES over its own.
A program run every 15 minutes, created by the fake session \"fixture\"."
  (let ((automation (list :id id :name (concat "Watch " id) :status "active"
                          :trigger (list :type "every" :value "15 minutes" :zone nil)
                          :zone "Europe/Paris"
                          :action (list :type "code" :text "return { state: 1 }" :args "{\"n\":1}")
                          :session "fixture" :directory "/tmp/project/"
                          :next 1800000900.0 :created 1799990000.0 :updated 1799999000.0
                          :runs 3 :last 1800000000.0 :outcome "fired" :output "Prompted fixture"
                          :state "{\"seen\":3}")))
    (cl-loop for (key value) on properties by #'cddr
             do (setq automation (plist-put automation key value)))
    automation))

(defun drover-automations-test--find (id)
  "Return the automation ID of the fake service, or nil."
  (seq-find (lambda (automation) (equal (plist-get automation :id) id)) drover-automations-test-store))

(defun drover-automations-test--answer (function)
  "Call FUNCTION, an answer of the fake service, now, or once released when held."
  (if drover-automations-test-hold
      (push function drover-automations-test-held)
    (funcall function)))

(defun drover-automations-test-release ()
  "Give the answers the fake service held back, oldest first."
  (let ((held (reverse drover-automations-test-held)))
    (setq drover-automations-test-held nil)
    (mapc #'funcall held)))

(defun drover-automations-test--automations (then else)
  "List the automations of the fake service to THEN, or fail to ELSE.
The fake backend's :automations."
  (push 'list drover-automations-test-calls)
  (let ((failure drover-automations-test-failure)
        (store (copy-sequence drover-automations-test-store)))
    (drover-automations-test--answer
     (lambda () (if failure (funcall else failure) (funcall then store))))))

(defun drover-automations-test--act (id action arguments then else)
  "Have the fake service do ACTION on its automation ID with ARGUMENTS.
THEN and ELSE are as :automation-act takes them.  A replacement at a
time of 2020 is refused, as a time that passed."
  (push (list action id arguments) drover-automations-test-calls)
  (let* ((found (drover-automations-test--find id))
         (replace (lambda (new)
                    (setq drover-automations-test-store
                          (mapcar (lambda (other) (if (eq other found) new other))
                                  drover-automations-test-store))
                    new))
         (answer
          (cond
           (drover-automations-test-failure (list else drover-automations-test-failure))
           ((not found) (list else (concat "Automation not found: " id)))
           (t
            (pcase action
              ('pause (list then (funcall replace (plist-put (copy-sequence found) :status "paused"))))
              ('resume (list then (funcall replace (plist-put (copy-sequence found) :status "active"))))
              ('run (list then (funcall replace (plist-put (copy-sequence found)
                                                           :runs (1+ (plist-get found :runs))))))
              ('delete
               (setq drover-automations-test-store (delq found drover-automations-test-store))
               (list then nil))
              ('replace
               (let ((trigger (plist-get arguments :trigger)))
                 (if (string-prefix-p "2020" (plist-get trigger :value))
                     (list else (concat "Time is in the past: " (plist-get trigger :value)))
                   (let ((new (list :id (format "aut_new%d" (cl-incf drover-automations-test-serial))
                                    :name (plist-get arguments :name)
                                    :status (plist-get found :status)
                                    :trigger (list :type (symbol-name (plist-get trigger :type))
                                                   :value (plist-get trigger :value)
                                                   :zone (plist-get trigger :zone))
                                    :zone (plist-get found :zone)
                                    :action (plist-put (copy-sequence (plist-get found :action))
                                                       :text (plist-get arguments :text))
                                    :session (plist-get found :session)
                                    :directory (plist-get found :directory)
                                    :expires (if (plist-member arguments :expires)
                                                 (and (plist-get arguments :expires) 1900000000.0)
                                               (plist-get found :expires))
                                    :runs 0 :created 1800001000.0 :updated 1800001000.0)))
                     (setq drover-automations-test-store
                           (append (delq found drover-automations-test-store) (list new)))
                     (list then new (plist-get arguments :note))))))
              (_ (list else "no such action")))))))
    (drover-automations-test--answer (lambda () (apply (car answer) (cdr answer))))))

(defmacro drover-automations-test-with (automations &rest body)
  "Run BODY with the fake service keeping AUTOMATIONS, none read yet.
As `drover-schedule-test-state' runs it: an empty queue, the fake
backend serving `drover-test-sessions', the list drawn in no window."
  (declare (indent 1) (debug t))
  `(drover-schedule-test-state
     (let ((drover-automations--local nil)
           (drover-automations--read nil)
           (drover-automations--failure nil)
           (drover-automations--reading nil)
           (drover-automations--soon nil)
           (drover-automations--timer nil)
           (drover-automations--watched nil)
           (drover-automations-test-store ,automations)
           (drover-automations-test-calls nil)
           (drover-automations-test-failure nil)
           (drover-automations-test-held nil)
           (drover-automations-test-hold nil)
           (drover-automations-test-serial 0))
       (setf (alist-get 'fake drover--backends)
             (append (list :automations #'drover-automations-test--automations
                           :automation-act #'drover-automations-test--act)
                     (alist-get 'fake drover--backends)))
       (unwind-protect
           (progn ,@body)
         (dolist (timer (list drover-automations--soon drover-automations--timer))
           (when (timerp timer)
             (cancel-timer timer)))
         (dolist (buffer (buffer-list))
           (when (string-prefix-p "*drover automation: " (buffer-name buffer))
             (with-current-buffer buffer (set-buffer-modified-p nil))
             (kill-buffer buffer)))
         (dolist (name (list drover-schedule--list-buffer "*drover scheduled prompt*"))
           (when (get-buffer name)
             (kill-buffer name)))))))

(defun drover-automations-test-row (id)
  "Return the cells of the row of the automation ID of this host, a vector."
  (cadr (assoc (list 'automation nil id) tabulated-list-entries)))

(defun drover-automations-test-local (id)
  "Return this host's automation ID as drover holds it, or nil."
  (seq-find (lambda (automation) (equal (plist-get automation :id) id)) (drover-automations-local)))

;;;; Automations as taken in

(ert-deftest drover-automations-test-checked ()
  "An automation is taken in checked and bounded; one that does not read is dropped."
  (let ((automation (drover-automations-checked 'fake (drover-automations-test-automation "aut_1"))))
    (should (eq (plist-get automation :backend) 'fake))
    (should (eq (plist-get automation :status) 'active))
    (should (equal (plist-get automation :trigger) '(:type every :value "15 minutes" :zone nil)))
    (should (eq (plist-get (plist-get automation :action) :type) 'code))
    (should (= (plist-get (plist-get automation :action) :length) 19))
    (should (eq (plist-get automation :outcome) 'fired))
    (should (= (plist-get automation :runs) 3))
    (should (drover-automations-whole-p automation)))
  ;; Symbols as well as their names; what it does not know is left out.
  (let ((automation (drover-automations-checked
                     'fake (list :id "aut_2" :status 'paused :trigger '(:type cron :value "0 9 * * 1-5")
                                 :action '(:type shell :text "make test")))))
    (should (eq (plist-get automation :status) 'paused))
    (should (equal (plist-get automation :name) ""))
    (should (= (plist-get automation :runs) 0))
    (should-not (plist-get automation :next))
    (should-not (plist-get automation :outcome)))
  ;; Text from outside is bounded: a name to a line, a text to its limit, an output to its lines.
  (let* ((long (make-string (+ drover-automations-text-limit 10) ?x))
         (automation (drover-automations-checked
                      'fake (drover-automations-test-automation
                             "aut_3" :name (concat "First line\n" (make-string 5000 ?n))
                             :action (list :type "prompt" :text long)
                             :output (mapconcat #'number-to-string (number-sequence 1 500) "\n")))))
    (should (equal (plist-get automation :name) "First line"))
    (should (length= (plist-get (plist-get automation :action) :text) drover-automations-text-limit))
    (should (length= long (plist-get (plist-get automation :action) :length)))
    (should-not (drover-automations-whole-p automation))
    (should (length< (split-string (plist-get automation :output) "\n") 202)))
  ;; No identifier, an unknown status, trigger or action: dropped.
  (dolist (broken (list (drover-automations-test-automation nil)
                        (drover-automations-test-automation "a" :status "exploded")
                        (drover-automations-test-automation "a" :trigger '(:type "whenever" :value "x"))
                        (drover-automations-test-automation "a" :action '(:type "dance" :text "x"))
                        (drover-automations-test-automation "a" :action '(:type "code"))
                        "not a plist"))
    (should-not (drover-automations-checked 'fake broken))))

(ert-deftest drover-automations-test-trigger-text ()
  "A trigger is told as a line reads it back; an event is told, never read."
  (dolist (trigger '((:type every :value "15 minutes") (:type cron :value "0 9 * * 1-5")
                     (:type at :value "2026-10-27T09:00") (:type at :value "in 20 minutes")))
    (should (equal (drover-automations-parse-trigger (drover-automations-trigger-text trigger)) trigger)))
  (should (equal (drover-automations-parse-trigger "  every   2 hours  ") '(:type every :value "2 hours")))
  (should (equal (drover-automations-trigger-text '(:type event :value "push of github"))
                 "on each push of github"))
  (dolist (text '("" "every" "sometimes 5 minutes" "on each push of github" "event push"))
    (should-not (drover-automations-parse-trigger text)))
  ;; One over at an instant its service resolved tells it in this host's time.
  (should (equal (drover-automations-view-when
                  (list :automation (list :status 'done
                                          :trigger '(:type at :value "2026-11-25T19:50:52.460Z" :zone nil))))
                 (drover-automations--time-text
                  (float-time (encode-time (iso8601-parse "2026-11-25T19:50:52Z"))))))
  (should-not (drover-automations--instant "2026-10-27T09:00"))
  (should-not (drover-automations--instant "in 20 minutes"))
  ;; Rounded, not cut: 9:00 on a host whose clock is a second or two
  ;; ahead reads 9:00 here, not 8:59; told to the second, the second.
  (should (equal (drover-automations--time-text 1800000898.4) (drover-automations--time-text 1800000900.0)))
  (should-not (equal (drover-automations--time-text 1800000860.0) (drover-automations--time-text 1800000900.0)))
  (should (equal (drover-automations--time-text 1800000899.6 "%T") (drover-automations--time-text 1800000900.0 "%T")))
  (should-not (equal (drover-automations--time-text 1800000898.4 "%T")
                     (drover-automations--time-text 1800000900.0 "%T"))))

;;;; Reading this host's

(ert-deftest drover-automations-test-read ()
  "This host's automations are read from its backends, once at a time, and kept through a failure."
  (drover-automations-test-with (list (drover-automations-test-automation "aut_1")
                                      (drover-automations-test-automation "aut_2" :status "paused"))
    (let ((changes 0)
          (answers nil))
      (let ((drover-automations-changed-hook (list (lambda () (cl-incf changes)))))
        ;; Two readings asked while the service answers: one request, both told.
        (setq drover-automations-test-hold t)
        (drover-automations-read (lambda (automations failure) (push (list 'first (length automations) failure) answers)))
        (drover-automations-read (lambda (automations failure) (push (list 'second (length automations) failure) answers)))
        (should (equal drover-automations-test-calls '(list)))
        (should-not answers)
        (setq drover-automations-test-hold nil)
        (drover-automations-test-release)
        (should (equal (reverse answers) '((first 2 nil) (second 2 nil))))
        (should (= changes 1))
        (should (equal (mapcar (lambda (automation) (plist-get automation :id)) (drover-automations-local))
                       '("aut_1" "aut_2")))
        ;; Read again, the same: nothing to draw.
        (drover-automations-read)
        (should (= changes 1))
        ;; Just read: told at once, the service not asked.
        (setq drover-automations-test-calls nil)
        (drover-automations-read-fresh (lambda (automations _failure) (push (length automations) answers)))
        (should (equal (car answers) 2))
        (should-not drover-automations-test-calls)
        ;; The service fails: those it told last stay, and why is kept.
        (setq drover-automations-test-failure "its service is not connected")
        (drover-automations-read (lambda (automations failure) (push (list (length automations) failure) answers)))
        (should (equal (car answers) '(2 "Fake: its service is not connected")))
        (should (equal (drover-automations-failure) "Fake: its service is not connected"))
        (should (= changes 2))
        ;; Not fresh while it failed: asked again.
        (setq drover-automations-test-calls nil)
        (drover-automations-read-fresh #'ignore)
        (should (equal drover-automations-test-calls '(list)))
        ;; It answers again, one gone.
        (setq drover-automations-test-failure nil
              drover-automations-test-store (cdr drover-automations-test-store))
        (drover-automations-read)
        (should-not (drover-automations-failure))
        (should (equal (mapcar (lambda (automation) (plist-get automation :id)) (drover-automations-local))
                       '("aut_2")))
        (should (= changes 3))))))

(ert-deftest drover-automations-test-read-abandoned ()
  "A reading a backend never answers holds the next only for a while, its late answer ignored."
  (drover-automations-test-with (list (drover-automations-test-automation "aut_1"))
    (setq drover-automations-test-hold t)
    (drover-automations-read)
    (let ((late (car drover-automations-test-held)))
      ;; Long ago: the next reading asks anew.
      (setcar drover-automations--reading (- (float-time) drover-automations-timeout 1))
      (setq drover-automations-test-hold nil
            drover-automations-test-store (list (drover-automations-test-automation "aut_2")))
      (drover-automations-read)
      (should (equal (mapcar (lambda (automation) (plist-get automation :id)) (drover-automations-local))
                     '("aut_2")))
      ;; The first answers at last: what was read since stays.
      (funcall late)
      (should (equal (mapcar (lambda (automation) (plist-get automation :id)) (drover-automations-local))
                     '("aut_2"))))))

(ert-deftest drover-automations-test-no-backend ()
  "A host whose backends keep no automations reads none, at once."
  (drover-test-with-backend nil
    (let ((drover-automations--local (list 'stale))
          (drover-automations--read nil)
          (drover-automations--failure nil)
          (drover-automations--reading nil)
          (drover-automations-changed-hook nil)
          (answer 'none))
      (drover-automations-read (lambda (automations failure) (setq answer (list automations failure))))
      (should (equal answer '(nil nil)))
      (should-not (drover-automations-local)))))

;;;; The list

(ert-deftest drover-automations-test-list ()
  "The list shows automations beside prompts, a Kind column telling them apart; RET, p, r and k act on one."
  (drover-automations-test-with
      (list (drover-automations-test-automation "aut_code")
            (drover-automations-test-automation
             "aut_prompt" :name "Morning check" :status "paused"
             :trigger (list :type "cron" :value "0 9 * * 1-5" :zone "Europe/Paris")
             :action (list :type "prompt" :text "Check the build.\nThen report." :to "the session that created it")
             :session nil :directory "/tmp/elsewhere/" :next 1800003600.0 :runs 0 :last nil :outcome nil
             :output nil :state nil)
            (drover-automations-test-automation
             "aut_done" :name "Once" :status "done" :trigger (list :type "at" :value "2026-10-27T09:00")
             :action (list :type "shell" :text "make test") :next nil :outcome "expired"))
    (drover-schedule-test-session)
    (let ((job (drover-schedule-test-job))
          (questions nil)
          (answer t))
      (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
                ((symbol-function 'y-or-n-p) (lambda (question) (push question questions) answer))
                ((symbol-function 'yes-or-no-p) (lambda (question) (push question questions) answer)))
        (drover-schedule-list)
        (with-current-buffer drover-schedule--list-buffer
          (should (equal (mapcar #'car (append tabulated-list-format nil))
                         '("Time" "Status" "Kind" "Session" "Prompt")))
          ;; By when they go or run next, those that do not last.
          (should (equal (mapcar #'car tabulated-list-entries)
                         (list (plist-get job :id) '(automation nil "aut_code")
                               '(automation nil "aut_prompt") '(automation nil "aut_done"))))
          (should (equal (aref (cadr (assoc (plist-get job :id) tabulated-list-entries)) 2) "prompt"))
          (let ((row (drover-automations-test-row "aut_code")))
            (should (string-prefix-p "every 15 minutes, next " (aref row 0)))
            (should (equal (aref row 1) "active"))
            (should (equal (aref row 2) "automation"))
            ;; The session that created it, as drover lists it.
            (should (equal (aref row 3) "Session fixture"))
            (should (equal (aref row 4) "Watch aut_code — code: return { state: 1 }")))
          (let ((row (drover-automations-test-row "aut_prompt")))
            ;; Paused: when it would run is not told as its next run.
            (should (equal (aref row 0) "cron 0 9 * * 1-5 Europe/Paris"))
            (should (equal (aref row 1) "paused"))
            ;; Created by no session: where it runs.
            (should (equal (aref row 3) "/tmp/elsewhere/"))
            (should (equal (aref row 4) "Morning check — Check the build. Then report.")))
          (let ((row (drover-automations-test-row "aut_done")))
            (should (equal (aref row 0) "at 2026-10-27T09:00"))
            (should (equal (aref row 1) "expired"))
            (should (equal (aref row 4) "Once — $ make test")))
          ;; p pauses one that runs, and resumes it.
          (drover-schedule-test-goto '(automation nil "aut_code"))
          (drover-schedule-pause)
          (should (eq (plist-get (drover-automations-test-local "aut_code") :status) 'paused))
          (should (equal (aref (drover-automations-test-row "aut_code") 1) "paused"))
          (drover-schedule-test-goto '(automation nil "aut_code"))
          (drover-schedule-pause)
          (should (eq (plist-get (drover-automations-test-local "aut_code") :status) 'active))
          (should (equal (mapcar #'car (seq-take drover-automations-test-calls 2)) '(resume pause)))
          ;; One over is neither paused nor run.
          (drover-schedule-test-goto '(automation nil "aut_done"))
          (should (string-match-p "is over" (cadr (should-error (drover-schedule-pause) :type 'user-error))))
          (should (string-match-p "is over" (cadr (should-error (drover-schedule-retry) :type 'user-error))))
          ;; r runs one now, once agreed; a paused one is resumed first.
          (drover-schedule-test-goto '(automation nil "aut_prompt"))
          (should (string-match-p "paused" (cadr (should-error (drover-schedule-retry) :type 'user-error))))
          (drover-schedule-test-goto '(automation nil "aut_code"))
          (setq answer nil questions nil)
          (drover-schedule-retry)
          (should (equal questions '("Run Watch aut_code now, its next runs as they are? ")))
          (should (= (plist-get (drover-automations-test-local "aut_code") :runs) 3))
          (setq answer t)
          (drover-schedule-retry)
          (should (= (plist-get (drover-automations-test-local "aut_code") :runs) 4))
          ;; RET shows one whole.
          (drover-schedule-test-goto '(automation nil "aut_code"))
          (drover-schedule-inspect)
          (with-current-buffer "*drover scheduled prompt*"
            (let ((text (buffer-string)))
              (dolist (expected '("\\`Watch aut_code\n" "^Automation aut_code, of Fake$" "^Session: Session fixture$"
                                  "^Trigger: every 15 minutes (Europe/Paris)$" "^Next run: " "^Status: active, 4 runs$"
                                  "^Last run: .*, fired$" "^Code:\nreturn { state: 1 }$"
                                  "^Given to the program:\n{\"n\":1}$" "^Kept by the program:\n{\"seen\":3}$"
                                  "^Last output:\nPrompted fixture$"))
                (ert-info (expected)
                  (should (string-match-p expected text))))))
          (drover-schedule-test-goto '(automation nil "aut_prompt"))
          (drover-schedule-inspect)
          (with-current-buffer "*drover scheduled prompt*"
            (should (string-match-p "^Prompt, to the session that created it:\nCheck the build.\nThen report.$"
                                    (buffer-string)))
            (should (string-match-p "^No output of its last run.$" (buffer-string)))
            (should-not (string-match-p "^Next run" (buffer-string))))
          ;; k deletes one for good, once agreed in full.
          (drover-schedule-test-goto '(automation nil "aut_prompt"))
          (setq answer nil questions nil)
          (should-error (drover-schedule-cancel) :type 'user-error)
          (should (equal questions '("Delete the automation Morning check for good? ")))
          (should (drover-automations-test-local "aut_prompt"))
          (setq answer t)
          (drover-schedule-cancel)
          (should-not (drover-automations-test-local "aut_prompt"))
          (should-not (drover-automations-test-row "aut_prompt"))
          (should-not (drover-automations-test--find "aut_prompt"))
          ;; A prompt is neither paused nor edited; k cancels it as before.
          (drover-schedule-test-goto (plist-get job :id))
          (should (string-match-p "Only an automation" (cadr (should-error (drover-schedule-pause) :type 'user-error))))
          (should (string-match-p "Only an automation" (cadr (should-error (drover-schedule-edit) :type 'user-error))))
          (drover-schedule-cancel)
          (should (eq (plist-get job :status) 'cancelled)))))))

(ert-deftest drover-automations-test-refused ()
  "An action the service refuses is told, the automation as it was; one that fails to read marks the list."
  (drover-automations-test-with (list (drover-automations-test-automation "aut_1"))
    (let ((told nil))
      (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
                ((symbol-function 'drover-message)
                 (lambda (format-string &rest arguments) (push (apply #'format format-string arguments) told))))
        (drover-schedule-list)
        (with-current-buffer drover-schedule--list-buffer
          (should-not mode-line-process)
          (setq drover-automations-test-failure "database is locked")
          (drover-schedule-test-goto '(automation nil "aut_1"))
          (drover-schedule-pause)
          (should (equal (car told) "Watch aut_1 was not paused: database is locked"))
          (should (eq (plist-get (drover-automations-test-local "aut_1") :status) 'active))
          ;; g reads them again, and tells why not; the row stays.
          (revert-buffer)
          (should (equal (car told) "Automations not read: Fake: database is locked"))
          (should (drover-automations-test-row "aut_1"))
          (should (string-match-p "automations not read" mode-line-process))
          (should (equal (get-text-property 1 'help-echo mode-line-process) "Fake: database is locked"))
          (setq drover-automations-test-failure nil)
          (revert-buffer)
          (should-not mode-line-process))))))

;;;; Editing

(defun drover-automations-test-set-field (field text)
  "Replace what FIELD of the current edit buffer holds with TEXT."
  (goto-char (point-min))
  (let ((position (point-min))
        (found nil))
    (while (and (not found) (< position (point-max)))
      (if (eq (get-text-property position 'drover-automations-field) field)
          (setq found (or (next-single-property-change position 'drover-automations-field) (point-max)))
        (setq position (or (next-single-property-change position 'drover-automations-field) (point-max)))))
    (should found)
    (let ((end (or (text-property-not-all found (point-max) 'drover-automations-field nil) (point-max))))
      (delete-region found end)
      (goto-char found)
      (insert text))))

(defun drover-automations-test-edit-buffer ()
  "Return the buffer editing an automation."
  (seq-find (lambda (buffer) (string-prefix-p "*drover automation: " (buffer-name buffer))) (buffer-list)))

(ert-deftest drover-automations-test-edit ()
  "e opens an automation's name, trigger and text; C-c C-c replaces it, a refusal leaving it and the buffer."
  (drover-automations-test-with
      (list (drover-automations-test-automation "aut_code" :expires 1800090000.0)
            (drover-automations-test-automation
             "aut_event" :trigger (list :type "event" :value "push of github")
             :action (list :type "prompt" :text "Look at the push.")))
    (let ((questions nil)
          (answer t)
          (told nil))
      (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
                ((symbol-function 'quit-window) (lambda (&optional _kill window) (kill-buffer (window-buffer window))))
                ((symbol-function 'y-or-n-p) (lambda (question) (push question questions) answer))
                ((symbol-function 'drover-message)
                 (lambda (format-string &rest arguments) (push (apply #'format format-string arguments) told))))
        (drover-schedule-list)
        (with-current-buffer drover-schedule--list-buffer
          ;; One waiting for an event is made by an agent's tool alone.
          (drover-schedule-test-goto '(automation nil "aut_event"))
          (should (string-match-p "cannot be replaced" (cadr (should-error (drover-schedule-edit) :type 'user-error))))
          ;; A program is warned about: what it kept and its runs start over.
          (drover-schedule-test-goto '(automation nil "aut_code"))
          (setq answer nil)
          (should-error (drover-schedule-edit) :type 'user-error)
          (should (equal questions
                         '("Editing replaces Watch aut_code: what its program kept and its 3 runs start over.  Edit it? ")))
          (should-not (drover-automations-test-edit-buffer))
          (setq answer t)
          (drover-schedule-edit))
        (with-current-buffer (drover-automations-test-edit-buffer)
          (should (eq major-mode 'drover-automations-edit-mode))
          (should (equal (buffer-string)
                         (concat "Name: Watch aut_code\nTrigger: every 15 minutes\nZone: \n"
                                 "Expires: 2027-01-16T09:00:00Z\n--- The program, below this line ---\n"
                                 "return { state: 1 }")))
          ;; As it is: the same name, trigger and text, its end not told.
          (should (equal (drover-automations-edit--changes)
                         '(:name "Watch aut_code" :trigger (:type every :value "15 minutes" :zone nil)
                                 :text "return { state: 1 }")))
          ;; Labels do not change.
          (goto-char (point-min))
          (should-error (delete-char 3))
          ;; What does not read is told, nothing asked of the service.
          (drover-automations-test-set-field 'trigger "whenever\n")
          (should (string-match-p "The trigger reads as" (cadr (should-error (drover-automations-edit-apply)
                                                                             :type 'user-error))))
          (drover-automations-test-set-field 'name "\n")
          (should (string-match-p "needs a name" (cadr (should-error (drover-automations-edit-apply)
                                                                     :type 'user-error))))
          (should-not (assq 'replace drover-automations-test-calls))
          ;; A time the service refuses: told, the automation and the buffer as they were.
          (drover-automations-test-set-field 'name "Watch the build\n")
          (drover-automations-test-set-field 'trigger "at 2020-01-01T09:00\n")
          (drover-automations-edit-apply)
          (should (equal (car told) "Watch aut_code was not replaced: Time is in the past: 2020-01-01T09:00"))
          (should (drover-automations-test--find "aut_code"))
          (should (buffer-live-p (current-buffer)))
          ;; Changed: created anew, the one edited deleted, the buffer closed.
          (drover-automations-test-set-field 'trigger "cron 0 9 * * 1-5\n")
          (drover-automations-test-set-field 'zone "Europe/Paris\n")
          (drover-automations-test-set-field 'expires "\n")
          (drover-automations-test-set-field 'text "return { state: 2 }\n")
          (drover-automations-edit-apply))
        (should-not (drover-automations-test-edit-buffer))
        (should (equal (car told) "Replaced Watch the build"))
        (should (equal (car drover-automations-test-calls)
                       '(replace "aut_code"
                                 (:name "Watch the build"
                                        :trigger (:type cron :value "0 9 * * 1-5" :zone "Europe/Paris")
                                        :text "return { state: 2 }\n" :expires nil))))
        (should-not (drover-automations-test-local "aut_code"))
        (let ((new (drover-automations-test-local "aut_new1")))
          (should (equal (plist-get new :name) "Watch the build"))
          (should (equal (plist-get new :trigger) '(:type cron :value "0 9 * * 1-5" :zone "Europe/Paris")))
          (should (= (plist-get new :runs) 0))
          (should-not (plist-get new :expires)))
        (with-current-buffer drover-schedule--list-buffer
          (should-not (drover-automations-test-row "aut_code"))
          (should (equal (aref (drover-automations-test-row "aut_new1") 4)
                         "Watch the build — code: return { state: 2 }")))))))

(ert-deftest drover-automations-test-edit-note ()
  "A replacement whose original stays is told so, with what did not follow."
  (drover-automations-test-with
      (list (drover-automations-test-automation "aut_shell" :action (list :type "shell" :text "make test")))
    (let ((told nil)
          (questions nil))
      (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
                ((symbol-function 'quit-window) (lambda (&optional _kill window) (kill-buffer (window-buffer window))))
                ((symbol-function 'y-or-n-p) (lambda (question) (push question questions) t))
                ((symbol-function 'drover-message)
                 (lambda (format-string &rest arguments) (push (apply #'format format-string arguments) told)))
                ((symbol-function 'drover-automations-edit--changes)
                 (lambda () (list :name "Tests" :trigger '(:type every :value "1 hour" :zone nil) :text "make test"
                                  :note "the automation it replaces stays: database is locked"))))
        (drover-schedule-list)
        (with-current-buffer drover-schedule--list-buffer
          (drover-schedule-test-goto '(automation nil "aut_shell"))
          (drover-schedule-edit))
        ;; A command keeps nothing: not asked about.
        (should-not questions)
        (with-current-buffer (drover-automations-test-edit-buffer)
          (should (string-match-p "^--- The command, below this line ---$" (buffer-string)))
          (drover-automations-edit-apply))
        (should (equal (car told) "Replaced Tests; the automation it replaces stays: database is locked"))))))

;;;; Reading them again while they show

(ert-deftest drover-automations-test-watch ()
  "The automations are read again only while a window shows their list."
  (drover-automations-test-with (list (drover-automations-test-automation "aut_1"))
    (let ((drover-automations-interval 30)
          (shown t)
          (buffer (get-buffer-create drover-schedule--list-buffer)))
      (cl-letf (((symbol-function 'drover-automations--shown-p) (lambda (_buffer) shown)))
        (drover-automations-watch buffer)
        (should (timerp drover-automations--timer))
        ;; Asked once more: one timer.
        (let ((timer drover-automations--timer))
          (drover-automations-watch buffer)
          (should (eq drover-automations--timer timer)))
        (drover-automations--tick)
        (should (equal drover-automations-test-calls '(list)))
        ;; No window shows it: nothing is read, and the timer stops.
        (setq shown nil)
        (drover-automations--tick)
        (should (equal drover-automations-test-calls '(list)))
        (should-not drover-automations--timer)
        ;; Shown again.
        (setq shown t)
        (drover-automations-watch buffer)
        (should (timerp drover-automations--timer))
        ;; Never on a timer when told so.
        (cancel-timer drover-automations--timer)
        (setq drover-automations--timer nil)
        (let ((drover-automations-interval nil))
          (drover-automations-watch buffer)
          (should-not drover-automations--timer))))))

;;;; The OpenCode backend

(defconst drover-automations-test-opencode-info
  '((id . "aut_1") (name . "Check Fidelity claim") (projectID . "prj_1") (sessionID . "ses_owner")
    (directory . "/Users/val/") (trigger (type . "cron") (cron . "0 9 * * *") (tz . "America/Los_Angeles"))
    (tz . "America/Los_Angeles")
    (action (type . "code") (code . "return { done: true }") (args (prompt . "Check it") (days . [1 2 :null])))
    (status . "paused") (nextDueAt . 1796749200000) (expires . 1797017966739) (runCount . 4)
    (lastRunAt . 1796662800002) (lastOutcome . "fired") (lastOutput . "Prompted ses_owner")
    (state (nextDay . 20797)) (time (created . 1796389908753) (updated . 1796662952892)))
  "An automation as OpenCode's service answers one, read exactly.")

(ert-deftest drover-automations-test-opencode-automation ()
  "The OpenCode backend tells an automation of the service as drover takes one."
  (let ((automation (drover-automations-checked
                     'opencode (drover-opencode--automation drover-automations-test-opencode-info))))
    (should (equal (plist-get automation :id) "aut_1"))
    (should (eq (plist-get automation :status) 'paused))
    (should (equal (plist-get automation :trigger) '(:type cron :value "0 9 * * *" :zone "America/Los_Angeles")))
    (should (equal (plist-get (plist-get automation :action) :text) "return { done: true }"))
    (should (equal (plist-get (plist-get automation :action) :args) "{\"prompt\":\"Check it\",\"days\":[1,2,null]}"))
    (should (equal (plist-get automation :state) "{\"nextDay\":20797}"))
    (should (equal (plist-get automation :session) "ses_owner"))
    (should (eq (plist-get automation :engine) 'opencode))
    (should (= (plist-get automation :next) 1796749200.0))
    (should (= (plist-get automation :last) 1796662800.002))
    (should (eq (plist-get automation :outcome) 'fired))
    (should (= (plist-get automation :runs) 4)))
  ;; A prompt, to its session or another; an event; a state that is a number.
  (let ((prompt (drover-opencode--automation
                 '((id . "aut_2") (name . "Later") (sessionID . "ses_owner") (directory . "/tmp")
                   (trigger (type . "at") (at . "2027-02-24T09:00")) (tz . "UTC")
                   (action (type . "prompt") (prompt . "Go on.") (to (session . "ses_owner")))
                   (status . "active") (runCount . 0) (state . 1)
                   (time (created . 1000) (updated . 1000))))))
    (should (equal (plist-get (plist-get prompt :action) :to) "the session that created it"))
    (should (equal (plist-get prompt :state) "1"))
    (should-not (plist-get (plist-get prompt :action) :args)))
  (let ((event (drover-opencode--automation
                '((id . "aut_3") (name . "Pushes") (directory . "/tmp")
                  (trigger (type . "event") (server . "github") (event . "push"))
                  (action (type . "prompt") (prompt . "Look.") (to (subagent . "explore")))
                  (status . "active") (runCount . 0) (time (created . 1000) (updated . 1000))))))
    (should (equal (plist-get (plist-get event :trigger) :value) "push of github"))
    (should (equal (plist-get (plist-get event :action) :to) "a new explore subagent, each run"))
    (should-not (plist-get event :session))))

(ert-deftest drover-automations-test-opencode-body ()
  "A replacement's body keeps what the edit does not tell: the action's rest, the session, the end."
  (let* ((body '((sessionID . "ses_owner") (directory . "/Users/val/") (name . "Check Fidelity claim")
                 (trigger (type . "cron") (cron . "0 9 * * *") (tz . "America/Los_Angeles"))
                 (action (type . "code") (code . "return { done: true }") (args (days . [1 2 :null])))
                 (expires . "2026-12-11T19:39:26.739Z")))
         (changed (drover-opencode--automation-body
                   body '(:name "Check the claim" :trigger (:type every :value "3 days" :zone nil)
                                :text "return { done: false }"))))
    (should (equal changed
                   '((sessionID . "ses_owner") (directory . "/Users/val/") (name . "Check the claim")
                     (trigger (type . "every") (every . "3 days"))
                     (action (type . "code") (code . "return { done: false }") (args (days . [1 2 :null])))
                     (expires . "2026-12-11T19:39:26.739Z"))))
    ;; As `json-serialize' sends it.
    (should (string-search "\"args\":{\"days\":[1,2,null]}" (json-serialize changed)))
    ;; Its end changed, or dropped; a zone kept.
    (should (equal (alist-get 'expires (drover-opencode--automation-body
                                        body '(:name "N" :trigger (:type at :value "in 2 hours" :zone "UTC")
                                                     :text "x" :expires "in 8 hours")))
                   "in 8 hours"))
    (let ((never (drover-opencode--automation-body
                  body '(:name "N" :trigger (:type at :value "in 2 hours" :zone "UTC") :text "x" :expires nil))))
      (should-not (assq 'expires never))
      (should (equal (alist-get 'trigger never) '((type . "at") (at . "in 2 hours") (tz . "UTC")))))
    ;; A prompt and a command change their own text.
    (should (equal (alist-get 'action (drover-opencode--automation-body
                                       '((name . "P") (action (type . "prompt") (prompt . "Old") (to (session . "s"))))
                                       '(:name "P" :trigger (:type every :value "1 hour") :text "New")))
                   '((type . "prompt") (prompt . "New") (to (session . "s")))))
    (should (equal (alist-get 'action (drover-opencode--automation-body
                                       '((name . "S") (action (type . "shell") (command . "make")))
                                       '(:name "S" :trigger (:type every :value "1 hour") :text "make test")))
                   '((type . "shell") (command . "make test"))))
    ;; No trigger the service creates, or nothing to run: an error, nothing created.
    (should-error (drover-opencode--automation-body body '(:name "N" :trigger (:type event :value "push of x") :text "x")))
    (should-error (drover-opencode--automation-body body '(:name "N" :trigger (:type every :value "1 hour") :text " ")))))

(ert-deftest drover-automations-test-opencode-calls ()
  "The OpenCode backend reads and acts through opencode.el's calls, only while the service is connected."
  (let ((connected t)
        (calls nil)
        (answer nil)
        (failure nil))
    (cl-letf (((symbol-function 'opencode-events-connected-p) (lambda () connected))
              ((symbol-function 'opencode-automations)
               (lambda (then &optional else &rest _)
                 (push 'list calls)
                 (if failure (funcall else failure) (funcall then (list drover-automations-test-opencode-info)))))
              ((symbol-function 'opencode-automation-pause)
               (lambda (id then &optional _else) (push (list 'pause id) calls)
                 (funcall then drover-automations-test-opencode-info)))
              ((symbol-function 'opencode-automation-resume)
               (lambda (id then &optional _else) (push (list 'resume id) calls)
                 (funcall then drover-automations-test-opencode-info)))
              ((symbol-function 'opencode-automation-run)
               (lambda (id _then &optional else) (push (list 'run id) calls)
                 (funcall else (opencode-error--make :status 400 :method 'post :path "/run"
                                                     :message "Resume the automation before running it"))))
              ((symbol-function 'opencode-automation-delete)
               (lambda (id then &optional _else) (push (list 'delete id) calls) (funcall then)))
              ((symbol-function 'opencode-automation-replace)
               (lambda (id edit then &optional _else)
                 (push (list 'replace id
                             (funcall edit '((name . "Old") (trigger (type . "every") (every . "1 hour"))
                                             (action (type . "shell") (command . "make")))))
                       calls)
                 (funcall then drover-automations-test-opencode-info
                          "it runs, where the one it replaces was paused"))))
      (cl-flet ((act (action &optional arguments)
                  (drover-opencode--automation-act "aut_1" action arguments
                                                   (lambda (&rest values) (setq answer (cons 'then values)))
                                                   (lambda (why) (setq answer (list 'else why))))
                  answer))
        ;; Read.
        (drover-opencode--automations (lambda (automations) (setq answer automations)) #'ignore)
        (should (equal (plist-get (car answer) :id) "aut_1"))
        ;; A service without automations, an older one, keeps none.
        (setq failure (opencode-error--make :status 404 :method 'get :path "/api/experimental/automation"
                                            :message "Not found"))
        (drover-opencode--automations (lambda (automations) (setq answer (list 'none automations))) #'ignore)
        (should (equal answer '(none nil)))
        ;; One that fails is told as it failed.
        (setq failure (opencode-error--make :status 500 :method 'get :path "/api/experimental/automation"
                                            :message "database is locked"))
        (drover-opencode--automations #'ignore (lambda (why) (setq answer why)))
        (should (string-match-p "HTTP 500.*database is locked" answer))
        (setq failure nil)
        ;; Acted on.
        (should (equal (plist-get (cadr (act 'pause)) :id) "aut_1"))
        (should (equal (car calls) '(pause "aut_1")))
        (act 'resume)
        (should (equal (car calls) '(resume "aut_1")))
        ;; What the service says of a request it refuses, alone.
        (should (equal (act 'run) '(else "Resume the automation before running it")))
        (should (equal (act 'delete) '(then nil nil)))
        (pcase-let ((`(then ,automation ,note)
                     (act 'replace '(:name "New" :trigger (:type every :value "2 hours" :zone nil) :text "make test"))))
          (should (equal (plist-get automation :id) "aut_1"))
          (should (equal note "it runs, where the one it replaces was paused"))
          (should (equal (car calls)
                         '(replace "aut_1" ((name . "New") (trigger (type . "every") (every . "2 hours"))
                                            (action (type . "shell") (command . "make test")))))))
        (should (equal (act 'explode) '(else "no action explode on an automation")))
        ;; Not connected, as a service stopped on purpose: nothing asked, which would start it.
        (setq connected nil calls nil)
        (drover-opencode--automations #'ignore (lambda (why) (setq answer why)))
        (should (equal answer "its service is not connected"))
        (should (equal (act 'pause) '(else "its service is not connected")))
        (should-not calls)))))

(provide 'drover-automations-test)
;;; drover-automations-test.el ends here
