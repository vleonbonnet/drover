;;; drover-remote-automations-test.el --- Tests of the automations of other hosts  -*- lexical-binding: t; -*-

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

;; Two batch Emacs over 127.0.0.1: this one, the host `viewer', reads
;; the automations the agent's fake service keeps
;; (test/drover-remote-agent.el), lists them beside its prompts, and
;; has the agent pause, resume, run, delete and replace them, as far
;; as the access the agent grants allows.  Skipped without spyglass, as
;; the tests of drover-remote-test.el.

;;; Code:

(require 'drover-remote-test)
(require 'drover-remote-automations)

(defmacro drover-remote-automations-test-with (access &rest body)
  "Run BODY with the agent, granting ACCESS, keeping automations aut_a and aut_b.
The agent serves the session s0, which created them; nothing is known
yet of its automations, and this host keeps none."
  (declare (indent 1) (debug t))
  `(drover-remote-test-with nil
     (drover-test-with-state
       (let ((drover-schedule--queue nil)
             (drover-schedule--triggers nil)
             (drover-automations--local nil)
             (drover-automations--read nil)
             (drover-automations--failure nil)
             (drover-automations--reading nil)
             (drover-automations--soon nil)
             (drover-automations--timer nil)
             (drover-automations--watched nil)
             (drover-remote-automations--peers (make-hash-table :test #'equal))
             (drover-remote-schedule--peers (make-hash-table :test #'equal))
             (drover-remote-schedule--events (make-hash-table :test #'equal))
             (drover-remote-schedule--followed (make-hash-table :test #'equal)))
         (unwind-protect
             (progn
               (with-environment-variables (("DROVER_AGENT_ACCESS" ,access) ("DROVER_AGENT_LINKABLE" "1"))
                 (drover-remote-test-connect (drover-remote-test-start-agent dir)))
               (drover-remote-test-wait (lambda () (eq (drover-remote--peer-granted (drover-remote--peer "agent"))
                                                       (intern ,access))))
               (drover-remote-test-command "sessions" :n 1)
               (drover-remote-test-synced 1)
               (drover-remote-test-command "automations" :ids ["aut_a" "aut_b"])
               ,@body)
           (dolist (timer (list drover-automations--soon drover-automations--timer))
             (when (timerp timer)
               (cancel-timer timer)))
           (dolist (buffer (buffer-list))
             (when (string-prefix-p "*drover automation: " (buffer-name buffer))
               (with-current-buffer buffer (set-buffer-modified-p nil))
               (kill-buffer buffer)))
           (dolist (name (list drover-schedule--list-buffer "*drover scheduled prompt*"))
             (when (get-buffer name)
               (kill-buffer name))))))))

(defun drover-remote-automations-test-goto (id)
  "Move to the row of ID in the list of scheduled prompts."
  (goto-char (point-min))
  (while (and (not (equal (tabulated-list-get-id) id)) (zerop (forward-line 1))))
  (should (equal (tabulated-list-get-id) id)))

(defun drover-remote-automations-test-view (id)
  "Return the automation ID as the agent told it last, or nil."
  (seq-find (lambda (view) (equal (plist-get view :id) id)) (drover-remote-automations-views)))

(defun drover-remote-automations-test-read (&optional predicate)
  "Ask the agent for its automations, and wait until those told satisfy PREDICATE.
PREDICATE is called with the views told; by default, some are."
  (drover-remote-automations-refresh)
  (should (drover-remote-test-wait
           (lambda ()
             (let ((views (drover-remote-automations-views)))
               (and (not (plist-get (gethash "agent" drover-remote-automations--peers) :asked))
                    (funcall (or predicate #'identity) views))))
           20)))

(defun drover-remote-automations-test-kept ()
  "Return the automations the agent's service keeps, as (ID STATUS NAME) each."
  (mapcar (lambda (entry) (append entry nil))
          (append (plist-get (drover-remote-test-command "automations") :kept) nil)))

(ert-deftest drover-remote-automations-test-read ()
  "A peer's automations are read through it, their texts cut, and told again only once changed."
  (drover-remote-automations-test-with "read"
    (let ((changes 0)
          (peer (drover-remote--peer "agent")))
      (should (drover-remote--capable-p peer "automations"))
      (should-not (drover-remote-automations-views))
      (let ((drover-automations-changed-hook (list (lambda () (cl-incf changes)))))
        (drover-remote-automations-test-read)
        (should (= changes 1))
        (let* ((views (drover-remote-automations-views))
               (view (car views))
               (automation (plist-get view :automation)))
          (should (equal (mapcar (lambda (view) (plist-get view :id)) views) '("aut_a" "aut_b")))
          (should (equal (plist-get view :host) "agent"))
          (should (eq (plist-get view :status) 'active))
          (should (equal (plist-get automation :name) "Watch aut_a"))
          (should (equal (plist-get automation :service) "Fake"))
          (should-not (plist-get automation :backend))
          (should (equal (plist-get automation :trigger) '(:type every :value "15 minutes" :zone nil)))
          (should (eq (plist-get (plist-get automation :action) :type) 'code))
          ;; The session that created it, as this host keys and links it.
          (should (equal (plist-get view :key) (drover-session-key (drover-remote-test-session "s0"))))
          (should (equal (plist-get view :link) "agent-session://agent/fake/s0"))
          (should (equal (plist-get view :title) "Session s0"))
          ;; On this host's clock, about now.
          (should (< (abs (- (plist-get view :next) (+ (float-time) 900))) 30))
          ;; The first characters of what it runs, its whole length told.
          (should (length= (plist-get view :prompt) drover-remote-automations-text))
          (should (> (plist-get view :length) 3000))
          (should-not (drover-automations-whole-p automation))
          ;; Asked for whole.
          (let ((whole (drover-remote-automations-whole view)))
            (should (drover-automations-whole-p (plist-get whole :automation)))
            (should (string-suffix-p "return { state: 1 }" (plist-get whole :prompt)))))
        ;; Asked again, nothing changed there: told so, nothing drawn.
        (let ((held (plist-get (gethash "agent" drover-remote-automations--peers) :views)))
          (drover-remote-automations-test-read)
          (should (eq (plist-get (gethash "agent" drover-remote-automations--peers) :views) held))
          (should (= changes 1)))
        ;; One more there: told anew.
        (drover-remote-test-command "automations" :ids ["aut_a" "aut_b" "aut_c"])
        ;; Its service was read a moment ago: asked again once that passed.
        (drover-remote-test-settle 2.2)
        (drover-remote-automations-test-read (lambda (views) (length= views 3)))
        (should (= changes 2))
        ;; Its service fails: those told last stay, the failure kept.
        (drover-remote-test-command "automations" :fail "its service is not connected")
        (drover-remote-test-settle 2.2)
        (drover-remote-automations-refresh)
        (should (drover-remote-test-wait
                 (lambda () (plist-get (gethash "agent" drover-remote-automations--peers) :failure))
                 20))
        (should (length= (drover-remote-automations-views) 3))
        ;; Read access alone: nothing is acted on, refused here, and there.
        (let ((view (drover-remote-automations-test-view "aut_a")))
          (should (string-match-p "grants this host read access"
                                  (drover-remote-automations-refusal view 'pause)))
          (should (string-match-p "grants this host read access"
                                  (drover-remote-automations-refusal view 'delete)))
          (should-not (drover-remote-automations-refusal view 'get))
          (pcase-let ((`(,_reply ,error)
                       (drover-remote--wait peer (list :op "automation" :id "aut_a" :do "pause") 10)))
            (should (string-match-p "read access" error))))
        (should (equal (mapcar #'cadr (drover-remote-automations-test-kept)) '("active" "active" "active")))
        ;; Not connected: listed still, its host's state told; nothing acted on.
        (spyglass-connection-drop-stream (drover-remote--peer-connection peer))
        (drover-remote-test-wait (lambda () (not (eq (drover-remote--peer-state peer) 'open))) 10)
        (let ((views (drover-remote-automations-views)))
          (should (length= views 3))
          (should (seq-every-p (lambda (view) (numberp (plist-get view :stale))) views))
          (should (string-match-p "not connected" (drover-remote-automations-refusal (car views) 'get))))))))

(ert-deftest drover-remote-automations-test-act ()
  "The list shows a peer's automations; p and r act there with act access, k and e need full access."
  (drover-remote-automations-test-with "act"
    (let ((questions nil)
          (told nil))
      (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
                ((symbol-function 'y-or-n-p) (lambda (question) (push question questions) t))
                ((symbol-function 'yes-or-no-p) (lambda (question) (push question questions) t))
                ((symbol-function 'drover-message)
                 (lambda (format-string &rest arguments) (push (apply #'format format-string arguments) told))))
        (drover-schedule-list)
        (should (drover-remote-test-wait (lambda () (drover-remote-automations-views)) 20))
        (with-current-buffer drover-schedule--list-buffer
          (should (equal (mapcar #'car (append tabulated-list-format nil))
                         '("Host" "Time" "Status" "Kind" "Session" "Prompt")))
          (should (equal (mapcar #'car tabulated-list-entries)
                         '((automation "agent" "aut_a") (automation "agent" "aut_b"))))
          (let ((row (cadr (assoc '(automation "agent" "aut_a") tabulated-list-entries))))
            (should (string-prefix-p "agent" (aref row 0)))
            (should (string-prefix-p "every 15 minutes, next " (aref row 1)))
            (should (equal (aref row 2) "active"))
            (should (equal (aref row 3) "automation"))
            (should (equal (aref row 4) "Session s0"))
            (should (string-prefix-p "Watch aut_a — code: // aut_a" (aref row 5))))
          ;; p pauses it there, and resumes it.
          (drover-remote-automations-test-goto '(automation "agent" "aut_a"))
          (drover-schedule-pause)
          (should (drover-remote-test-wait
                   (lambda () (eq (plist-get (drover-remote-automations-test-view "aut_a") :status) 'paused))
                   20))
          (should (equal (car told) "Paused Watch aut_a, on agent"))
          (should (equal (cadr (assoc "aut_a" (drover-remote-automations-test-kept))) "paused"))
          (should (equal (aref (cadr (assoc '(automation "agent" "aut_a") tabulated-list-entries)) 2) "paused"))
          (drover-remote-automations-test-goto '(automation "agent" "aut_a"))
          (drover-schedule-pause)
          (should (drover-remote-test-wait
                   (lambda () (eq (plist-get (drover-remote-automations-test-view "aut_a") :status) 'active))
                   20))
          ;; r runs it there, once agreed.
          (drover-remote-automations-test-goto '(automation "agent" "aut_a"))
          (drover-schedule-retry)
          (should (equal (car questions) "Run Watch aut_a, on agent now, its next runs as they are? "))
          (should (drover-remote-test-wait
                   (lambda () (= (plist-get (plist-get (drover-remote-automations-test-view "aut_a") :automation)
                                            :runs)
                                 4))
                   20))
          ;; RET shows it whole, asked of its host.
          (drover-remote-automations-test-goto '(automation "agent" "aut_a"))
          (drover-schedule-inspect)
          (with-current-buffer "*drover scheduled prompt*"
            (let ((text (buffer-string)))
              (dolist (expected '("^Automation aut_a, of Fake$" "^Host: agent$" "^Session: Session s0$"
                                  "^Conversation: agent-session://agent/fake/s0$" "^Status: active, 4 runs$"
                                  "^return { state: 1 }$" "^Kept by the program:\n{\"seen\":3}$"))
                (ert-info (expected)
                  (should (string-match-p expected text))))
              (should-not (string-search "of its" text))))
          ;; Act access deletes and replaces nothing: refused before anything is asked.
          (setq questions nil)
          (drover-remote-automations-test-goto '(automation "agent" "aut_b"))
          (should (string-match-p "grants this host act access"
                                  (cadr (should-error (drover-schedule-cancel) :type 'user-error))))
          (should (string-match-p "grants this host act access"
                                  (cadr (should-error (drover-schedule-edit) :type 'user-error))))
          (should-not questions))
        ;; And refused there, whatever this host believes.
        (pcase-let ((`(,_reply ,error)
                     (drover-remote--wait (drover-remote--peer "agent")
                                          (list :op "automation" :id "aut_b" :do "delete") 10)))
          (should (string-match-p "act access" error)))
        (should (equal (mapcar #'car (drover-remote-automations-test-kept)) '("aut_a" "aut_b")))
        ;; What the agent did for this host is in its account of it.
        (should (equal (seq-filter (lambda (call) (equal (aref call 0) "automation"))
                                   (append (plist-get (drover-remote-test-command "calls") :calls) nil))
                       '(["automation" "pause" "aut_a"] ["automation" "resume" "aut_a"]
                         ["automation" "run" "aut_a"])))))))

(ert-deftest drover-remote-automations-test-replace ()
  "With full access, k deletes a peer's automation and e replaces it there, a refusal leaving it."
  (drover-remote-automations-test-with "full"
    (let ((questions nil)
          (told nil))
      (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
                ((symbol-function 'quit-window) (lambda (&optional _kill window) (kill-buffer (window-buffer window))))
                ((symbol-function 'y-or-n-p) (lambda (question) (push question questions) t))
                ((symbol-function 'yes-or-no-p) (lambda (question) (push question questions) t))
                ((symbol-function 'drover-message)
                 (lambda (format-string &rest arguments) (push (apply #'format format-string arguments) told))))
        (drover-schedule-list)
        (should (drover-remote-test-wait (lambda () (drover-remote-automations-views)) 20))
        (with-current-buffer drover-schedule--list-buffer
          ;; k, once agreed in full.
          (drover-remote-automations-test-goto '(automation "agent" "aut_b"))
          (drover-schedule-cancel)
          (should (equal questions '("Delete the automation Watch aut_b, on agent for good? ")))
          (should (drover-remote-test-wait (lambda () (not (drover-remote-automations-test-view "aut_b"))) 20))
          (should (equal (car told) "Deleted Watch aut_b, on agent"))
          (should (equal (mapcar #'car (drover-remote-automations-test-kept)) '("aut_a")))
          ;; e: the whole of what it runs is asked of its host, its program warned about.
          (setq questions nil)
          (drover-remote-automations-test-goto '(automation "agent" "aut_a"))
          (drover-schedule-edit)
          (should (string-match-p "what its program kept and its 3 runs start over" (car questions))))
        (let ((buffer (seq-find (lambda (buffer) (string-prefix-p "*drover automation: " (buffer-name buffer)))
                                (buffer-list))))
          (should buffer)
          (with-current-buffer buffer
            (should (string-prefix-p "Name: Watch aut_a\nTrigger: every 15 minutes\nZone: \nExpires: \n"
                                     (buffer-string)))
            (should (string-suffix-p "\nreturn { state: 1 }" (buffer-string)))
            (should (> (buffer-size) 3000))
            ;; A time that passed: refused there, the automation and the buffer as they were.
            (goto-char (point-min))
            (search-forward "every 15 minutes")
            (replace-match "at 2020-01-01T09:00")
            (drover-automations-edit-apply)
            (should (drover-remote-test-wait (lambda () told) 20))
            (should (drover-remote-test-wait
                     (lambda () (string-match-p "was not replaced: Time is in the past" (car told)))
                     20))
            (should (buffer-live-p buffer))
            (should (equal (mapcar #'car (drover-remote-automations-test-kept)) '("aut_a")))
            ;; Changed: created there anew, the one edited deleted, the buffer closed.
            (goto-char (point-min))
            (search-forward "Watch aut_a")
            (replace-match "Watch the build")
            (search-forward "at 2020-01-01T09:00")
            (replace-match "cron 0 9 * * 1-5")
            (search-forward "Zone: ")
            (insert "Europe/Paris")
            (search-forward "Expires: ")
            (insert "in 8 hours")
            (goto-char (point-max))
            (insert "\n// changed")
            (drover-automations-edit-apply))
          (should (drover-remote-test-wait (lambda () (not (buffer-live-p buffer))) 20))
          (should (equal (car told) "Replaced Watch the build, on agent"))
          (should (equal (drover-remote-automations-test-kept) '(("aut_new1" "active" "Watch the build"))))
          (should-not (drover-remote-automations-test-view "aut_a"))
          (let* ((view (drover-remote-automations-test-view "aut_new1"))
                 (automation (plist-get view :automation)))
            (should (equal (plist-get automation :trigger) '(:type cron :value "0 9 * * 1-5" :zone "Europe/Paris")))
            (should (string-suffix-p "\nreturn { state: 1 }\n// changed" (plist-get view :prompt)))
            (should (= (plist-get automation :runs) 0))
            (should (numberp (plist-get automation :expires)))))
        ;; Asked again later, the agent tells what this host holds.
        (drover-remote-test-settle 2.2)
        (drover-remote-automations-test-read (lambda (views) (length= views 1)))
        (should (equal (plist-get (plist-get (car (drover-remote-automations-views)) :automation) :name)
                       "Watch the build"))
        ;; A request of no known shape is refused, nothing created.
        (dolist (message (list (list :op "automation" :id "aut_new1" :do "replace" :n "N" :x "x")
                               (list :op "automation" :id "aut_new1" :do "replace" :n "N"
                                     :tr (list :y "event" :v "push of github") :x "x")
                               (list :op "automation" :id "aut_new1" :do "replace" :n "N"
                                     :tr (list :y "every" :v "1 hour") :x "  ")
                               (list :op "automation" :id "aut_new1" :do "explode")
                               (list :op "automation" :id "aut_gone" :do "pause")
                               (list :op "automation" :do "pause")))
          (ert-info ((format "%S" message))
            (should (cadr (drover-remote--wait (drover-remote--peer "agent") message 10)))))
        (should (equal (drover-remote-automations-test-kept) '(("aut_new1" "active" "Watch the build"))))))))

(ert-deftest drover-remote-automations-test-later ()
  "Every peer's automations are gathered once, a peer away or an older one told so."
  (drover-remote-automations-test-with "read"
    (let ((answer nil))
      (drover-remote-automations-later (lambda (hosts) (setq answer hosts)))
      (should (drover-remote-test-wait (lambda () answer) 20))
      (should (length= answer 1))
      (should (equal (plist-get (car answer) :host) "agent"))
      (should (equal (mapcar (lambda (view) (plist-get view :id)) (plist-get (car answer) :automations))
                     '("aut_a" "aut_b")))
      ;; An older drover tells none.
      (setq answer nil)
      (cl-letf* ((tells (symbol-function 'drover-remote--capable-p))
                 ((symbol-function 'drover-remote--capable-p)
                  (lambda (peer capability)
                    (and (not (equal capability "automations")) (funcall tells peer capability)))))
        (drover-remote-automations-later (lambda (hosts) (setq answer hosts)))
        (should (string-match-p "older drover" (plist-get (car answer) :failure)))
        ;; Nor is it asked as the list reads them.
        (drover-remote-automations-refresh)
        (should-not (plist-get (gethash "agent" drover-remote-automations--peers) :asked))))))

(provide 'drover-remote-automations-test)
;;; drover-remote-automations-test.el ends here
