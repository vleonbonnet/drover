;;; drover-remote-schedule-test.el --- Tests of prompts scheduled for other hosts  -*- lexical-binding: t; -*-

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

;; Two batch Emacs over 127.0.0.1: this one, the host `viewer',
;; schedules prompts for the sessions of the agent
;; (test/drover-remote-agent.el), which keeps them in its own queue and
;; delivers them to its fake sessions; this host follows that queue,
;; lists it, cancels and retries there, and tells the agent the shared
;; events its prompts wait for.  Skipped without spyglass, as the tests
;; of drover-remote-test.el.

;;; Code:

(require 'drover-remote-test)
(require 'drover-remote-schedule)

(defmacro drover-remote-schedule-test-with (&rest body)
  "Run BODY with the agent, of act access, serving sessions s0 and s1, linked.
This host's queue is empty, in a fresh state directory, no event is
defined here, and nothing is known yet of the agent's queue."
  (declare (indent 0) (debug t))
  `(drover-remote-test-with nil
     (drover-test-with-state
       (let ((drover-schedule--queue nil)
             (drover-schedule--triggers nil)
             (drover-schedule--held (make-hash-table :test #'equal))
             (drover-remote-schedule--peers (make-hash-table :test #'equal))
             (drover-remote-schedule--events (make-hash-table :test #'equal))
             (drover-remote-schedule--followed (make-hash-table :test #'equal)))
         (unwind-protect
             (progn
               (with-environment-variables (("DROVER_AGENT_ACCESS" "act") ("DROVER_AGENT_LINKABLE" "1"))
                 (drover-remote-test-connect (drover-remote-test-start-agent dir)))
               (drover-remote-test-wait (lambda () (eq (drover-remote--peer-granted (drover-remote--peer "agent"))
                                                       'act)))
               (drover-remote-test-command "sessions" :n 2)
               ;; Where the agent resumes them, to deliver their prompts.
               (drover-remote-test-command "change" :ids ["s0" "s1"] :directory (file-name-as-directory dir)
                                           :now t)
               (drover-remote-test-synced 2 (lambda (session) (equal (drover-session-directory session)
                                                                     (file-name-as-directory dir))))
               ,@body)
           (when (get-buffer drover-schedule--list-buffer)
             (kill-buffer drover-schedule--list-buffer)))))))

(defun drover-remote-schedule-test-views (&optional predicate)
  "Wait until the agent told a prompt satisfying PREDICATE; return its prompts."
  (drover-remote-test-wait (lambda () (seq-some (or predicate #'identity)
                                                (gethash "agent" drover-remote-schedule--peers)))
                           20)
  (gethash "agent" drover-remote-schedule--peers))

(defun drover-remote-schedule-test-goto (id)
  "Move to the row of ID in the list of scheduled prompts."
  (goto-char (point-min))
  (while (and (not (equal (tabulated-list-get-id) id)) (zerop (forward-line 1))))
  (should (equal (tabulated-list-get-id) id)))

(defun drover-remote-schedule-test-view (id)
  "Return the prompt ID as the agent told it last."
  (seq-find (lambda (view) (equal (plist-get view :id) id)) (gethash "agent" drover-remote-schedule--peers)))

(ert-deftest drover-remote-schedule-test-schedule-there ()
  "A prompt scheduled here for a session there goes to its queue, read as here, listed, cancelled and retried there."
  (drover-remote-schedule-test-with
    (let* ((peer (drover-remote--peer "agent"))
           (session (drover-remote-test-session "s1"))
           (target (append (drover-schedule-session-target session) (list :options (list :agent "plan"))))
           ;; Nothing here has a use for its queue yet: not followed.
           (unfollowed (not (gethash "agent" drover-remote-schedule--followed)))
           (once (drover-schedule-enqueue target (drover-schedule-when "in 1h") "Later, please")))
      (should unfollowed)
      ;; Followed once a prompt was scheduled there.
      (should (drover-remote-test-wait (lambda () (gethash "agent" drover-remote-schedule--followed)) 10))
      (should (equal (plist-get target :host) "agent"))
      (should (equal (plist-get once :host) "agent"))
      (should (eq (plist-get once :status) 'pending))
      (should (< (abs (- (plist-get once :next) (+ (float-time) 3600))) 5))
      (should (equal (plist-get once :options) "agent plan"))
      (should (equal (plist-get once :by) "viewer"))
      (should (equal (plist-get once :key) (drover-session-key session)))
      ;; Kept there, not here.
      (should-not (drover-schedule--jobs))
      ;; A recurrence goes as typed, read there.
      (should (equal (plist-get (drover-schedule-enqueue target (drover-schedule-when "every weekday 9:00") "Daily")
                                :every)
                     "every weekday at 09:00"))
      ;; Its events, those it tells, offered and read as here.
      (drover-remote-test-command "trigger" :name "agent-restart" :label "Agent restart")
      (let ((offered nil))
        (cl-letf (((symbol-function 'drover-prompt-read-target) (lambda (&rest _) session))
                  ((symbol-function 'completing-read)
                   (lambda (_prompt table &rest _)
                     (setq offered (all-completions "" table))
                     "after Agent restart"))
                  ((symbol-function 'read-string) (lambda (&rest _) "Once it restarted")))
          (drover-schedule-new))
        (should (member "after Agent restart" offered))
        (should (member "when turn ends" offered)))
      (let* ((views (drover-remote-schedule-test-views
                     (lambda (view) (eq (drover-schedule-view-kind view) 'event))))
             (event (seq-find (lambda (view) (eq (drover-schedule-view-kind view) 'event)) views)))
        (should (length= views 3))
        (should (equal (plist-get event :after) "Agent restart"))
        (should (equal (plist-get event :trigger) "agent-restart"))
        ;; Listed with this host's, its host told.
        (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
          (drover-schedule-list))
        (with-current-buffer drover-schedule--list-buffer
          (should (equal (car (aref tabulated-list-format 0)) "Host"))
          (should (seq-set-equal-p (mapcar #'car tabulated-list-entries)
                                   (mapcar (lambda (view) (cons "agent" (plist-get view :id))) views)))
          ;; Cancelled there, as the list's k does, and retried there.
          (drover-remote-schedule-test-goto (cons "agent" (plist-get event :id)))
          (drover-schedule-cancel)
          (drover-remote-test-wait (lambda () (eq (plist-get (drover-remote-schedule-test-view (plist-get event :id)) :status)
                                                  'cancelled)))
          (should (eq (plist-get (drover-remote-schedule-test-view (plist-get event :id)) :status) 'cancelled))
          (drover-remote-schedule-test-goto (cons "agent" (plist-get event :id)))
          ;; Retried, a prompt cancelled goes at once.
          (drover-schedule-retry)
          (drover-remote-test-wait (lambda () (plist-get (drover-remote-schedule-test-view (plist-get event :id)) :next)))
          (should-not (eq (plist-get (drover-remote-schedule-test-view (plist-get event :id)) :status) 'cancelled))))
      ;; A prompt its session could not take now, queued there, is listed too.
      (drover-remote-test-command "terminal" :id "s0")
      (drover-remote-test-command "blocker" :id "s0" :why "a draft in its input")
      (pcase-let ((`(,reply ,error) (drover-remote--wait peer (list :op "act" :id "viewer-q-1" :action "send"
                                                                     :keys [["fake" "s0"]] :args (list :text "Queued text"))
                                                         10)))
        (should-not error)
        (should (plist-get reply :queued)))
      (let ((queued (seq-find (lambda (view) (equal (plist-get view :prompt) "Queued text"))
                              (drover-remote-schedule-test-views
                               (lambda (view) (equal (plist-get view :prompt) "Queued text"))))))
        (should queued)
        (should (equal (plist-get queued :by) "viewer"))
        (should (equal (plist-get queued :key) (drover-session-key (drover-remote-test-session "s0")))))
      ;; Not connected: listed still, as told last, its host's state told; nothing acted on.
      (spyglass-connection-drop-stream (drover-remote--peer-connection peer))
      (drover-remote-test-wait (lambda () (not (eq (drover-remote--peer-state peer) 'open))) 10)
      (let ((views (drover-remote-schedule-views)))
        (should (length= views 4))
        (should (seq-every-p (lambda (view) (numberp (plist-get view :stale))) views))
        (should (string-match-p "not connected"
                                (cadr (should-error (drover-schedule--act (car views) 'cancel) :type 'user-error)))))
      (should (string-match-p "not connected"
                              (cadr (should-error (drover-schedule-session-target session) :type 'user-error)))))))

(defun drover-remote-schedule-test-sent (id)
  "Return the texts the agent submitted to its session ID, oldest first."
  (seq-keep (lambda (call) (and (equal (aref call 0) "send") (equal (aref call 1) id) (aref call 2)))
            (append (plist-get (drover-remote-test-command "calls") :calls) nil)))

(ert-deftest drover-remote-schedule-test-chain-there ()
  "A chain for a session there is kept there: the second prompt goes after the turn the first starts."
  (drover-remote-schedule-test-with
    (let* ((session (drover-remote-test-session "s1"))
           (threads (drover-schedule-chain session '("/threads" "/turns"))))
      ;; Kept there, not here; its session works, so neither went.
      (should (equal (plist-get threads :host) "agent"))
      (should-not (drover-schedule--jobs))
      (let* ((views (drover-remote-schedule-test-views (lambda (view) (plist-get view :follows))))
             (turns (seq-find (lambda (view) (plist-get view :follows)) views)))
        (should (equal (plist-get turns :prompt) "/turns"))
        (should (equal (drover-schedule-view-when turns) "after the turn /threads starts"))
        (should (eq (drover-schedule-view-kind turns) 'turn))
        (should-not (drover-remote-schedule-test-sent "s1"))
        ;; Its turn ended: /threads goes, and /turns waits for the turn it starts.
        (drover-remote-test-command "change" :ids ["s1"] :status "idle" :now t)
        (should (drover-remote-test-wait (lambda () (drover-remote-schedule-test-sent "s1")) 30))
        (drover-remote-test-wait (lambda () (eq (plist-get (drover-remote-schedule-test-view (plist-get threads :id))
                                                           :status)
                                                'sent))
                                 20)
        (drover-remote-test-command "change" :ids ["s1"] :status "idle" :now t)
        (sleep-for 0.5)
        (should (equal (drover-remote-schedule-test-sent "s1") '("/threads")))
        (drover-remote-test-command "change" :ids ["s1"] :status "working" :now t)
        (drover-remote-test-command "change" :ids ["s1"] :status "done" :now t)
        (should (drover-remote-test-wait (lambda () (length= (drover-remote-schedule-test-sent "s1") 2)) 30))
        (should (equal (drover-remote-schedule-test-sent "s1") '("/threads" "/turns")))
        (drover-remote-test-wait (lambda () (eq (plist-get (drover-remote-schedule-test-view (plist-get turns :id))
                                                           :status)
                                                'sent))
                                 20)
        (should (eq (plist-get (drover-remote-schedule-test-view (plist-get turns :id)) :status) 'sent))
        ;; A chain of no known shape is refused, nothing scheduled.
        (pcase-let ((`(,_reply ,error)
                     (drover-remote--wait (drover-remote--peer "agent")
                                          (list :op "schedule" :id "viewer-chain-bad" :key (drover-remote--wire-key session)
                                                :text "/threads" :w "when turn ends" :then "/turns")
                                          10)))
          (should (string-match-p "no known shape" error)))))))

(ert-deftest drover-remote-schedule-test-work-through-there ()
  "A peer has a session work through its items: its owner sends its own prompts, and tells them."
  (drover-remote-schedule-test-with
    (let* ((peer (drover-remote--peer "agent"))
           (session (drover-remote-test-session "s1"))
           (outcome nil))
      (should (member "work-through" (gethash (drover-session-id session) (drover-remote--peer-ops peer))))
      (drover-remote--act "agent" "work-through" session nil
                          (lambda (_queued data) (setq outcome (list t data)))
                          (lambda (why) (setq outcome (list nil why))))
      (should (drover-remote-test-wait (lambda () outcome) 20))
      (should (equal outcome '(t ["/threads" "/turns"])))
      ;; Kept there, in order, who asked told; its session works, so neither went.
      (should-not (drover-schedule--jobs))
      (drover-remote-schedule-follow peer 'once)
      (let* ((views (drover-remote-schedule-test-views (lambda (view) (plist-get view :follows))))
             (threads (seq-find (lambda (view) (equal (plist-get view :prompt) "/threads")) views))
             (turns (seq-find (lambda (view) (equal (plist-get view :prompt) "/turns")) views)))
        (should (length= views 2))
        (should (equal (drover-schedule-view-when turns) "after the turn /threads starts"))
        (should (equal (plist-get threads :by) "viewer"))
        (should-not (drover-remote-schedule-test-sent "s1"))
        (drover-remote-test-command "change" :ids ["s1"] :status "idle" :now t)
        (should (drover-remote-test-wait (lambda () (drover-remote-schedule-test-sent "s1")) 30))
        (should (equal (drover-remote-schedule-test-sent "s1") '("/threads")))))))

(defun drover-remote-schedule-test-queue (text)
  "Put TEXT in this host's queue for the agent's session s1, and return the prompt.
As a prompt stored for the session of another host, which its host
takes once this one delivers it."
  (drover-schedule-deliver (list :link "agent-session://agent/fake/s1" :backend 'remote:agent
                                 :directory temporary-file-directory :title "Session s1")
                           text))

(defun drover-remote-schedule-test-until (job status)
  "Wait until JOB has STATUS, or its error matches STATUS, a regexp; return it."
  (should (drover-remote-test-wait (lambda ()
                                     (if (stringp status)
                                         (string-match-p status (or (plist-get job :error) ""))
                                       (eq (plist-get job :status) status)))
                                   40))
  job)

(ert-deftest drover-remote-schedule-test-lost-there ()
  "A prompt whose host went away as it took it is looked for there, and goes once.
Its host answers from what it did, not from this host's asking again."
  (drover-remote-schedule-test-with
    (let ((peer (drover-remote--peer "agent"))
          (drover-schedule--settle-seconds 1))
      (drover-remote-test-command "hold")
      (let ((job (drover-remote-schedule-test-queue "Check the build")))
        (should (drover-remote-test-wait (lambda () (drover-remote-schedule-test-sent "s1")) 20))
        (spyglass-connection-drop-stream (drover-remote--peer-dialed peer))
        (drover-remote-schedule-test-until job "may have gone")
        (should (eq (plist-get job :status) 'waiting))
        ;; Its front end there took it, and did not say so yet.
        (drover-remote-schedule-test-until job "still being sent there")
        (drover-remote-test-command "release")
        (drover-remote-schedule-test-until job 'sent)
        (should (equal (drover-remote-schedule-test-sent "s1") '("Check the build")))
        ;; Told by the action, its conversation was not read.
        (should (equal (plist-get (drover-remote-test-command "received") :looked) []))))))

(ert-deftest drover-remote-schedule-test-failed-there ()
  "A prompt its front end there fails to take goes on from the queue there, or fails here once refused."
  (drover-remote-schedule-test-with
    ;; It may have gone: its host has it, and looks for it.
    (drover-remote-test-command "received" :why "the service is away")
    (drover-remote-test-command "fail" :why "no connection to 127.0.0.1:28894 within 5 s")
    (let ((job (drover-remote-schedule-test-until (drover-remote-schedule-test-queue "Check the build") 'sent)))
      (drover-remote-schedule-follow (drover-remote--peer "agent") 'once)
      (let ((view (seq-find (lambda (view) (equal (plist-get view :prompt) "Check the build"))
                            (drover-remote-schedule-test-views
                             (lambda (view) (string-search "the service is away" (or (plist-get view :error) "")))))))
        (should (eq (plist-get view :status) 'waiting))
        (should (equal (drover-schedule--status-text view)
                       (concat "waiting: " (plist-get view :error)))))
      (let ((query (aref (plist-get (drover-remote-test-command "received") :looked) 0)))
        (should (equal (plist-get query :run) (plist-get job :run)))
        (should (equal (plist-get query :text) "Check the build"))
        (should (equal (plist-get query :backend) "fake"))
        (should (< (abs (- (plist-get query :since) (plist-get job :run-at))) 5)))
      ;; Asked here, it tells that it has it.
      (let ((answer nil))
        (drover-remote-schedule-received "agent" (drover-schedule--query job) (lambda (&rest found) (setq answer found)))
        (should (drover-remote-test-wait (lambda () answer) 10))
        (should (eq (car answer) 'received))))
    ;; Refused there, it fails here, and is not tried again.
    (drover-remote-test-command "fail" :why "No such agent" :fact "refused")
    (let ((job (drover-remote-schedule-test-until (drover-remote-schedule-test-queue "Refused") 'failed)))
      (should (equal (plist-get job :error) "No such agent"))
      ;; Saved as plain text, without what told the failure from another.
      (should-not (text-properties-at 0 (plist-get job :error)))
      (should-not (seq-find (lambda (view) (equal (plist-get view :prompt) "Refused"))
                            (gethash "agent" drover-remote-schedule--peers))))))

(ert-deftest drover-remote-schedule-test-received-there ()
  "A host tells whether a conversation of its own got a prompt, as its engine recorded it, by its clock."
  (drover-remote-schedule-test-with
    (let* ((query (list :engine 'fake :id "s1" :backend 'remote:agent :text "Check" :run "run-1" :since 5000.0))
           (peer (drover-remote--peer "agent"))
           (offset 0))
      (cl-flet ((ask (&rest changes)
                  (let ((answer nil)
                        (query (copy-sequence query)))
                    (cl-loop for (key value) on changes by #'cddr do (setq query (plist-put query key value)))
                    (drover-remote-schedule-received "agent" query (lambda (&rest found) (setq answer found)))
                    (should (drover-remote-test-wait (lambda () answer) 10))
                    answer)))
        (cl-letf (((symbol-function 'drover-remote-schedule--offset) (lambda (_) offset)))
          (setq offset 100)
          (drover-remote-test-command "received" :found "received" :at 5200.5)
          (should (equal (ask) '(received 5100.5)))
          (let ((asked (aref (plist-get (drover-remote-test-command "received") :looked) 0)))
            (should (equal (plist-get asked :id) "s1"))
            (should (= (plist-get asked :since) (- 5100.0 drover-remote-schedule--clock-margin))))
          (dolist (found '(absent gone))
            (drover-remote-test-command "received" :found (symbol-name found))
            (should (equal (ask) (list found))))
          (drover-remote-test-command "received" :found "untold" :why "too long")
          (should (equal (ask) '(untold "too long")))
          (drover-remote-test-command "received" :why "Torn file")
          (should (equal (ask) '(nil "Torn file")))
          ;; Nothing there reads an engine it does not know.
          (should (eq (car (ask :engine 'unknown)) 'untold))
          ;; What it cannot read as a question is no answer about the prompt.
          (should (equal (ask :run "no run at all!") '(nil "a prompt of no known shape")))
          ;; Away, it cannot be asked.
          (spyglass-connection-drop-stream (drover-remote--peer-connection peer))
          (drover-remote-test-wait (lambda () (not (eq (drover-remote--peer-state peer) 'open))) 10)
          (let ((answer nil))
            (drover-remote-schedule-received "agent" query (lambda (&rest found) (setq answer found)))
            (should (equal answer '(nil "agent is not connected")))
            (drover-remote-schedule-received "nowhere" query (lambda (&rest found) (setq answer found)))
            (should (equal answer '(nil "nowhere is not a peer")))))))))

(ert-deftest drover-remote-schedule-test-received-kept ()
  "A host whose queue holds a peer's prompt has it, though it started anew since; a peer that may only read is refused."
  (drover-test-with-engines
    (drover-test-register-engine 'fake :directory #'ignore
                                 :received (lambda (_query callback) (funcall callback 'absent)))
    (drover-test-with-state
      (drover-remote-test-owning (list (drover-test-session "a" :engine 'fake :engine-id "conv-a" :status 'idle))
        (let ((drover-schedule--queue (drover-schedule--queue-make :loaded t))
              (peer (drover-remote-test--peer state "laptop"))
              (access 'act)
              (told nil))
          (cl-letf (((symbol-function 'drover-remote--access) (lambda (_) access)))
            (cl-flet ((ask (run)
                        (drover-remote-schedule--on-received
                         state peer nil (list :run run :c ["fake" "conv-a"] :text "Go on" :since 1000.0)
                         (lambda (&rest answer) (setq told answer)))
                        told))
              (let ((job (drover-schedule-add-after-turn (list :link "agent-session:fake/conv-a" :backend 'fake
                                                               :directory temporary-file-directory :title "A")
                                                         "Go on" nil)))
                (should (equal (ask "run-1") '((:r "absent"))))
                (plist-put job :run "run-1")
                (should (equal (ask "run-1") '((:r "received" :at :false))))
                (should (equal (ask "run-2") '((:r "absent"))))
                (setq access 'read)
                (should (null (car (ask "run-1"))))
                (should (stringp (cadr told)))))))))))

(ert-deftest drover-remote-schedule-test-shared-event ()
  "A prompt sent there offers to wait for what it names; the shared event, seen here, releases it there."
  (drover-remote-schedule-test-with
    (let ((peer (drover-remote--peer "agent"))
          (session (drover-remote-test-session "s1"))
          (asked nil)
          (released nil)
          (questions nil))
      (drover-schedule-define-trigger 'reply "Slack reply" :shared t
                                      :read (lambda () "T1")
                                      :request (lambda (thread) (push thread asked) (concat "reply:" thread))
                                      :release (lambda (key) (push key released))
                                      :recognize (lambda (text) (and (string-search "thread-1" text) '("T1"))))
      (drover-remote-test-command "trigger" :name "reply" :label "Slack reply" :read t :shared t)
      ;; The prompt sent there names the thread: waiting for it is offered, and waited for there.
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (question) (push question questions) t)))
        (drover-note-sent-text session "Look at thread-1" nil))
      (should (equal questions (list (format "Tell %s after the next Slack reply: T1? "
                                             (drover-session-display-title session)))))
      (should-not (drover-schedule--jobs))
      (let ((waiting (seq-find (lambda (view) (eq (drover-schedule-view-kind view) 'event))
                               (drover-remote-schedule-test-views
                                (lambda (view) (eq (drover-schedule-view-kind view) 'event))))))
        (should (equal (plist-get waiting :value) "T1"))
        ;; Asked for here too, on its behalf: this host sees the thread.
        (drover-remote-test-wait (lambda () asked) 10)
        (should (equal asked '("T1")))
        (should (= (drover-schedule-waiting-count "reply:T1") 1))
        ;; It happens here: told there, which sends its prompt.
        (should (= 1 (drover-schedule-fire "reply:T1" nil "Two replies")))
        (should (drover-remote-test-wait
                 (lambda ()
                   (seq-some (lambda (call) (and (equal (aref call 0) "send") (equal (aref call 1) "s1")
                                                 (string-search "Two replies" (aref call 2))))
                             (append (plist-get (drover-remote-test-command "calls") :calls) nil)))
                 30))
        ;; Waited for there no more: withdrawn here.
        (drover-remote-test-wait (lambda () released) 10)
        (should (equal released '("reply:T1")))
        (should (= (drover-schedule-waiting-count "reply:T1") 0)))
      ;; An event it does not share is refused.
      (drover-remote-test-command "trigger" :name "agent-restart" :label "Agent restart")
      (dolist (name '("agent-restart" "nothing" "Not A Name"))
        (ert-info (name)
          (should (cadr (drover-remote--wait peer (list :op "fire" :tr name :ar :false :tx :false :cn :false) 10))))))))

(provide 'drover-remote-schedule-test)
;;; drover-remote-schedule-test.el ends here
