;;; drover-routines-test.el --- Tests of the routines that wake agents  -*- lexical-binding: t; -*-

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

;; OpenCode's automations and their runs read from a database the tests
;; make, with the columns OpenCode's service writes, in the throwaway
;; homes of `drover-test-with-homes'; drover's prompts from a queue and
;; a ledger in a fresh state directory, their turns from Claude Code's
;; transcripts there.  What travels between hosts is checked both ways.

;;; Code:

(require 'drover-test-helpers)
(require 'drover-transcript-fixtures)
(require 'drover-turns-test)
(require 'drover-schedule-test)
(require 'drover-routines)

(defun drover-routines-test-collect (since until)
  "Return this host's routines from SINCE to UNTIL, waited for."
  (let ((answer nil))
    (drover-routines-collect since until (lambda (result) (setq answer result)))
    (with-timeout (20 (error "The routines were not read"))
      (while (not answer)
        (accept-process-output nil 0.01)))
    answer))

(defun drover-routines-test-find (result id)
  "Return the routine ID of RESULT, as `drover-routines-collect' gives it."
  (seq-find (lambda (routine) (equal (plist-get routine :id) id)) (plist-get result :routines)))

;;;; OpenCode

(defun drover-routines-test-oc-tables (db &optional unrecorded)
  "Add to DB the tables of automations, and of their runs unless UNRECORDED."
  (sqlite-execute db "CREATE TABLE automation (id text PRIMARY KEY, project_id text, session_id text, directory text NOT NULL, name text NOT NULL, \"trigger\" text NOT NULL, tz text, action text NOT NULL, status text NOT NULL, next_due_at integer, expires_at integer, run_count integer NOT NULL, time_created integer NOT NULL, time_updated integer NOT NULL)")
  (unless unrecorded
    (sqlite-execute db "CREATE TABLE automation_run (id text PRIMARY KEY, automation_id text NOT NULL, run integer, name text NOT NULL, action_type text NOT NULL, \"trigger\" text, due_at integer, time_started integer NOT NULL, time_ended integer, manual integer DEFAULT false NOT NULL, outcome text NOT NULL, output text, session_id text, message_id text, state_changed integer)")))

(cl-defun drover-routines-test-automation (db id name trigger action &key (status "active") (creator "ses_w")
                                              created updated (runs 0) expires)
  "Add to DB the automation ID, NAME, of TRIGGER and ACTION, plists."
  (sqlite-execute db "INSERT INTO automation VALUES (?, 'prj', ?, '/work', ?, ?, 'UTC', ?, ?, NULL, ?, ?, ?, ?)"
                  (list id creator name (json-serialize trigger) (json-serialize action) status
                        (and expires (round (* 1000 expires))) runs
                        (round (* 1000 created)) (round (* 1000 updated)))))

(cl-defun drover-routines-test-run (db id automation time &key run (name "x") (type "prompt") trigger
                                       (outcome "fired") output session message changed)
  "Add to DB the run ID of AUTOMATION at TIME."
  (sqlite-execute db "INSERT INTO automation_run VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, 0, ?, ?, ?, ?, ?)"
                  (list id automation run name type (and trigger (json-serialize trigger))
                        (round (* 1000 time)) (round (* 1000 time)) (round (* 1000 (+ time 1)))
                        outcome output session message changed)))

(ert-deftest drover-routines-test-opencode ()
  "OpenCode's automations of the period, with their runs and what the turns they started cost."
  (drover-turns-test-with
    (let ((db (drover-turns-test-oc-db))
          (now 1796000000.0))
      (drover-routines-test-oc-tables db)
      (drover-turns-test-oc-session db "ses_w" nil (- now 90000))
      (sqlite-execute db "UPDATE session_v2 SET title = 'khala build' WHERE id = 'ses_w'")
      (drover-routines-test-automation db "aut_watch" "khala build watchdog" '(:type "every" :every "30 minutes")
                                       '(:type "prompt" :prompt "Watchdog: check the build" :to (:session "ses_w"))
                                       :created (- now 7200) :updated now :runs 31)
      (drover-routines-test-automation db "aut_code" "Mail watch" '(:type "every" :every "15 minutes" :tz "UTC")
                                       '(:type "code" :code "return { state: 1 }")
                                       :created (- now 7200) :updated now :runs 3)
      (drover-routines-test-automation db "aut_idle" "Quarterly" '(:type "cron" :cron "0 9 1 */3 *")
                                       '(:type "shell" :command "make report")
                                       :created (- now 7200) :updated (- now 7200))
      (drover-routines-test-automation db "aut_old" "Done long ago" '(:type "at" :at "2020-01-01T00:00:00Z")
                                       '(:type "prompt" :prompt "x" :to (:session "ses_w"))
                                       :status "done" :created (- now 900000) :updated (- now 800000) :runs 1)
      (drover-routines-test-run db "aur_1" "aut_watch" now :run 1 :name "khala build watchdog"
                                :output "Prompted ses_w" :session "ses_w" :message "msg_aut_watch_1")
      (drover-routines-test-run db "aur_2" "aut_watch" (+ now 1800) :name "khala build watchdog" :outcome "skipped")
      (drover-routines-test-run db "aur_3" "aut_code" (+ now 100) :run 1 :type "code" :changed 1)
      (drover-routines-test-run db "aur_4" "aut_code" (+ now 1000) :run 2 :type "code" :changed 0)
      (drover-routines-test-run db "aur_5" "aut_code" (+ now 2000) :run 3 :type "code" :changed 1
                                :session "ses_w" :message "msg_aut_code_3_send" :output "Prompted ses_w\nseen 2")
      (drover-routines-test-run db "aur_6" "aut_gone" (+ now 500) :run 4 :name "Old watch"
                                :trigger '(:type "every" :every "1 hour") :session "ses_w")
      ;; Before the period.
      (drover-routines-test-run db "aur_0" "aut_watch" (- now 90000) :run 0 :name "khala build watchdog")
      (drover-turns-test-oc-message db "ses_w" 10 "msg_aut_watch_1" "user" now :text "Watchdog: check the build")
      (drover-turns-test-oc-step db "ses_w" 11 "msg_a1" (+ now 1) :cost 0.3 :text "Nothing changed.")
      (drover-turns-test-oc-message db "ses_w" 12 "msg_i1" "idle" (+ now 9) :outcome "succeeded")
      (drover-turns-test-oc-message db "ses_w" 20 "msg_aut_code_3_send" "user" (+ now 2000) :text "seen 2")
      (drover-turns-test-oc-step db "ses_w" 21 "msg_a2" (+ now 2001) :cost 0.2 :text "Read it.")
      (drover-turns-test-oc-message db "ses_w" 22 "msg_i2" "idle" (+ now 2009) :outcome "succeeded")
      (sqlite-close db)
      (let* ((result (drover-routines-test-collect (- now 60) (+ now 3600)))
             (watch (drover-routines-test-find result "aut_watch"))
             (code (drover-routines-test-find result "aut_code"))
             (gone (drover-routines-test-find result "aut_gone")))
        (should-not (plist-get result :failures))
        (should (equal (sort (mapcar (lambda (routine) (plist-get routine :id)) (plist-get result :routines))
                             #'string<)
                       '("aut_code" "aut_gone" "aut_idle" "aut_watch")))
        (should (equal (plist-get watch :source) "automation"))
        (should (equal (plist-get watch :wakes) "always"))
        (should (equal (plist-get watch :trigger) "every 30 minutes"))
        (should (equal (plist-get watch :title) "khala build"))
        (should (equal (plist-get watch :link) "agent-session:opencode/ses_w"))
        (should (plist-get watch :self))
        (should (= (plist-get watch :runs-ever) 31))
        (should (equal (mapcar (lambda (run) (plist-get run :outcome)) (plist-get watch :runs)) '("fired" "skipped")))
        (let ((turn (plist-get (car (plist-get watch :runs)) :turn)))
          (should (eq (plist-get turn :found) t))
          (should (drover-turns-test-cost= (plist-get turn :cost) 0.3))
          (should (equal (plist-get turn :reply) "Nothing changed."))
          (should (= (plist-get turn :seconds) 9)))
        (should-not (plist-get (cadr (plist-get watch :runs)) :turn))
        (should (equal (plist-get code :wakes) "when it sends"))
        (should (equal (plist-get code :trigger) "every 15 minutes UTC"))
        (should (equal (mapcar (lambda (run) (plist-get run :state-changed)) (plist-get code :runs)) '(t :false t)))
        (should (drover-turns-test-cost= (plist-get (plist-get (nth 2 (plist-get code :runs)) :turn) :cost) 0.2))
        (should (equal (plist-get gone :status) "deleted"))
        (should (equal (plist-get gone :name) "Old watch"))
        (should (equal (plist-get gone :trigger) "every 1 hour"))
        (should (eq (plist-get (plist-get (car (plist-get gone :runs)) :turn) :found) :false))
        (should (equal (plist-get (drover-routines-test-find result "aut_idle") :wakes) "never"))))))

(ert-deftest drover-routines-test-recent-owner ()
  "An automation tells the session at the top of its creator's tree, and whether it is archived.
What it tells of that session stays on this host."
  (drover-turns-test-with
    (drover-test-with-state
      (let ((db (drover-turns-test-oc-db))
            (now 1796000000.0)
            (every '(:type "every" :every "1 hour"))
            (action '(:type "code" :code "return")))
        (drover-routines-test-oc-tables db)
        (drover-turns-test-oc-session db "ses_top" nil now)
        (drover-turns-test-oc-session db "ses_sub" "ses_top" now)
        (drover-turns-test-oc-session db "ses_old" nil now)
        (sqlite-execute db "UPDATE session_v2 SET time_archived = 5 WHERE id = 'ses_old'")
        (drover-routines-test-automation db "aut_sub" "Sub" every action :creator "ses_sub" :created now :updated now)
        (drover-routines-test-automation db "aut_old" "Old" every action :creator "ses_old" :created now :updated now)
        (drover-routines-test-automation db "aut_gone" "Gone" every action :creator "ses_none" :created now :updated now)
        (sqlite-close db)
        (let* ((routines (drover-routines-recent (- now 60) (+ now 60)))
               (owner (lambda (id) (plist-get (drover-routines-test-find (list :routines routines) id) :owner))))
          (should (equal (funcall owner "aut_sub") '(:id "ses_top" :title "Work" :directory "/work" :archived nil)))
          (should (plist-get (funcall owner "aut_old") :archived))
          (should-not (funcall owner "aut_gone"))
          (should (= (plist-get (car routines) :updated) now))
          (dolist (routine routines)
            (let ((wire (drover-routines--wire routine)))
              (should-not (plist-member wire :owner))
              (should-not (plist-member wire :updated)))))))))

(ert-deftest drover-routines-test-opencode-unrecorded ()
  "An OpenCode recording no runs is told so; its automations are still listed."
  (drover-turns-test-with
    (let ((db (drover-turns-test-oc-db))
          (now 1796000000.0))
      (drover-routines-test-oc-tables db t)
      (drover-routines-test-automation db "aut_watch" "watch" '(:type "every" :every "30 minutes")
                                       '(:type "prompt" :prompt "x" :to (:session "ses_w"))
                                       :created (- now 7200) :updated now)
      (sqlite-close db)
      (let ((result (drover-routines-test-collect (- now 60) (+ now 3600))))
        (should (equal (plist-get result :failures)
                       '((opencode . "this OpenCode records no runs of its automations: update it"))))
        (should (drover-routines-test-find result "aut_watch"))))))

;;;; drover's prompts

(ert-deftest drover-routines-test-scheduled ()
  "A recurring prompt with its copies, a chain a session schedules itself, and nothing else of the queue."
  (drover-turns-test-with
    (drover-schedule-test-state
      (let* ((id drover-turns-test-claude)
             (link (concat "agent-session:claude-code/" id))
             (target (list :link link :backend 'fake :directory temporary-file-directory :title "End of year"))
             (since (- (float-time) 60))
             (job (drover-schedule-add-recurring target '(:interval 28800) "Package watch (every 8 h). Run mu find"))
             (once (drover-schedule-add (append target (list :by "agent fake/x" :by-link link))
                                        (time-add (current-time) 3600) "Package watch: next check"))
             (other (drover-schedule-deliver target "Wrap up" :origin "wrap-up"))
             (next (drover-schedule-add (append target (list :by "agent fake/x" :by-link link))
                                        (time-add (current-time) 7200) "Package watch: the check after")))
        (drover-schedule-test-due job 1)
        (drover-schedule-test-sent (car (drover-schedule-test-copies job)))
        (drover-schedule-test-due job 1)
        (drover-schedule-test-sent (car (drover-schedule-test-copies job)))
        (drover-schedule-test-sent once)
        (drover-schedule-test-sent other)
        ;; The queue forgets the copies; the ledger keeps them.
        (let ((drover-schedule-recurrence-keep 0))
          (drover-schedule--prune-copies job))
        (should-not (drover-schedule-test-copies job))
        (let* ((sent (plist-get once :sent-at))
               (directory (expand-file-name "work/" home)))
          (drover-fixture-write
           (drover-fixture-claude-file id directory)
           (list (drover-fixture-claude-user id directory sent "Package watch: next check")
                 (drover-turns-test-claude-reply (+ sent 1) "msg_1" (drover-fixture-claude-usage :input 10 :output 50)
                                                 (list :type "text" :text "No delivery."))
                 (drover-turns-test-claude-end (+ sent 2)))))
        (let* ((result (drover-routines-test-collect since (+ (float-time) 60)))
               (recurring (drover-routines-test-find result (plist-get job :id)))
               (chain (drover-routines-test-find result (plist-get once :id)))
               (waiting (drover-routines-test-find result (plist-get next :id))))
          (should-not (drover-routines-test-find result (plist-get other :id)))
          (should (equal (plist-get recurring :source) "recurring"))
          (should (equal (plist-get recurring :trigger) "every 8 hours"))
          (should (equal (plist-get recurring :status) "pending"))
          (should (= (plist-get recurring :runs-ever) 2))
          (should (equal (mapcar (lambda (run) (plist-get run :outcome)) (plist-get recurring :runs))
                         '("sent" "sent")))
          (should (equal (plist-get (car (plist-get recurring :runs)) :woke) link))
          (should (equal (plist-get recurring :engine) "claude-code"))
          (should-not (plist-get recurring :self))
          (should (equal (plist-get chain :source) "once"))
          (should (plist-get chain :self))
          (should (equal (plist-get chain :by-link) link))
          (let ((turn (plist-get (car (plist-get chain :runs)) :turn)))
            (should (eq (plist-get turn :found) t))
            (should (equal (plist-get turn :reply) "No delivery."))
            (should (drover-turns-test-cost= (plist-get turn :cost) (/ (+ (* 10 5) (* 50 25)) 1e6))))
          (should (equal (plist-get waiting :status) "pending"))
          (should-not (plist-get waiting :runs)))))))

;;;; Between hosts

(ert-deftest drover-routines-test-wire ()
  "What travels is bounded, replies left out first, then the cheapest; what comes from a peer is checked."
  (let* ((turn (list :found t :cost 0.4 :included 0 :steps 2 :reply "Nothing changed." :joined nil
                     :tools [(:name "shell" :count 2)]))
         (routines (list (list :source "automation" :id "aut_a" :name "Watch" :kind "prompt" :wakes "always"
                               :trigger "every 30 minutes" :self t :time 1.0e9
                               :runs (list (list :time 1.0e9 :outcome "fired" :woke "agent-session:opencode/ses_w"
                                                 :state-changed :false :turn turn)))
                         (list :source "once" :id "b" :name "Cheap" :kind "prompt" :time 1.1e9
                               :runs (list (list :time 1.1e9 :outcome "sent" :text "p"
                                                 :turn (list :found :false :failure "no transcript"))))))
         (wire (drover-routines--encode (list :routines routines :cut 0 :failures '((opencode . "old")))))
         (decoded (drover-routines--decode (json-parse-string (json-serialize wire) :object-type 'plist
                                                              :false-object :false :null-object nil)
                                           "core")))
    (should (equal (mapcar (lambda (routine) (plist-get routine :id)) (plist-get decoded :routines)) '("aut_a" "b")))
    (let* ((routine (car (plist-get decoded :routines)))
           (run (car (plist-get routine :runs))))
      (should (equal (plist-get routine :host) "core"))
      (should (eq (plist-get routine :self) t))
      (should (equal (plist-get run :woke) "agent-session:opencode/ses_w"))
      (should (eq (plist-get run :state-changed) :false))
      (should (equal (plist-get (plist-get run :turn) :reply) "Nothing changed."))
      (should (equal (plist-get (plist-get run :turn) :tools) [(:name "shell" :count 2)]))
      (should-not (plist-get run :text)))
    (should (equal (plist-get decoded :failures) '((opencode . "old"))))
    (let ((drover-routines-remote-bytes (+ 2 (string-bytes (json-serialize (drover-routines--wire (car routines) t))))))
      (let ((cut (drover-routines--encode (list :routines routines :cut 0 :failures nil))))
        (should (length= (plist-get cut :r) 1))
        (should (equal (plist-get (aref (plist-get cut :r) 0) :id) "aut_a"))
        (should-not (plist-get (plist-get (aref (plist-get (aref (plist-get cut :r) 0) :runs) 0) :turn) :reply))
        (should (= (plist-get cut :cut) 1)))))
  ;; Hostile values: bounded, or dropped.
  (let* ((decoded (drover-routines--decode
                   (list :r (vector (list :source "elsewhere" :id "x")
                                    (list :source "once" :id (make-string 500 ?i) :name (make-string 5000 ?n)
                                          :runs (vector (list :time "soon")
                                                        (list :time 1.0e9 :outcome (make-string 500 ?o)
                                                              :turn (list :cost "free" :reply (make-string 9000 ?r)
                                                                          :tools (vector "junk" (list :name "x" :count -1)))))
                                          :expires "never")
                                    "junk")
                         :cut "many" :f (vector (list :g "codex" :m (make-string 5000 ?m)) 7))
                   "core"))
         (routine (car (plist-get decoded :routines)))
         (run (car (plist-get routine :runs))))
    (should (length= (plist-get decoded :routines) 1))
    (should (<= (length (plist-get routine :id)) 201))
    (should (<= (length (plist-get routine :name)) 201))
    (should-not (plist-get routine :expires))
    (should (length= (plist-get routine :runs) 1))
    (should (<= (length (plist-get run :outcome)) 31))
    (should-not (plist-get (plist-get run :turn) :cost))
    (should (<= (length (plist-get (plist-get run :turn) :reply)) (1+ drover-routines-reply-limit)))
    (should (equal (plist-get (plist-get run :turn) :tools) []))
    (should (= (plist-get decoded :cut) 0))
    (should (<= (length (cdar (plist-get decoded :failures))) 301))))

(ert-deftest drover-routines-test-gather-this-host ()
  "Without peers, the routines gathered are this host's, its answer told."
  (drover-turns-test-with
    (let ((db (drover-turns-test-oc-db))
          (now (float-time))
          (result nil))
      (drover-routines-test-oc-tables db)
      (drover-routines-test-automation db "aut_watch" "watch" '(:type "every" :every "30 minutes")
                                       '(:type "prompt" :prompt "x" :to (:session "ses_w"))
                                       :created (- now 7200) :updated now)
      (sqlite-close db)
      (cl-letf (((symbol-function 'drover-remote-hosts) #'ignore))
        (drover-routines-gather (- now 3600) (+ now 60) (lambda (value) (setq result value)) 10)
        (with-timeout (20 (error "The routines were not gathered"))
          (while (not result) (accept-process-output nil 0.01))))
      (should (equal (mapcar (lambda (routine) (plist-get routine :id)) (plist-get result :routines)) '("aut_watch")))
      (should (equal (mapcar (lambda (host) (list (plist-get host :host) (plist-get host :status) (plist-get host :count)))
                             (plist-get result :hosts))
                     '((nil ok 1)))))))

(provide 'drover-routines-test)
;;; drover-routines-test.el ends here
