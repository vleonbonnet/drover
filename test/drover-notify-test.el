;;; drover-notify-test.el --- Tests of desktop notifications  -*- lexical-binding: t; -*-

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

;; The choice of the sessions notifying the user, and the desktop's
;; notifications of them: told once due, of the sessions chosen alone,
;; not while looked at, not for what needed the user before, removed as
;; the session no longer needs the user.

;;; Code:

(require 'drover-test-helpers)
(require 'drover-notify)

(defvar drover-notify-test--told nil
  "Notifications shown, newest first, as plists.")

(defvar drover-notify-test--removed nil
  "The identifiers of the notifications removed, newest first.")

(defmacro drover-notify-test-with (sessions &rest body)
  "Run BODY with the fake backend serving SESSIONS and `drover-notify-mode' on.
Notifications are recorded rather than shown; `looking' is the session
the user looks at, its identifier, or nil."
  (declare (indent 1) (debug t))
  `(drover-test-with-backend ,sessions
                             (drover-test-with-state
                              (let ((drover-notify-test--told nil)
                                    (drover-notify-test--removed nil)
                                    (looking nil)
                                    (drover-notify-delay 0)
                                    (drover-notify--state nil)
                                    (drover-notify-mode nil))
                                (ignore looking)
                                (let ((drover-notify-function
                                       (lambda (notification)
                                         (push notification drover-notify-test--told)
                                         (let ((id (plist-get notification :id)))
                                           (lambda () (push id drover-notify-test--removed)))))
                                      (drover-notify-looking-function
                                       (lambda (session) (equal (drover-session-id session) looking))))
                                  (unwind-protect
                                      (progn
                                        (drover-index)
                                        (drover-notify-mode 1)
                                        ,@body)
                                    (drover-notify-mode -1)))))))

(defun drover-notify-test--settle ()
  "Run what changed, then the timers due."
  (drover-changed-now)
  (let ((end (+ (float-time) 0.05)))
    (while (< (float-time) end)
      (accept-process-output nil 0.01))))

(defun drover-notify-test--change (sessions)
  "Make SESSIONS the fake backend's, and follow them."
  (setq drover-test-sessions sessions)
  (drover-backend-changed 'fake)
  (drover-notify-test--settle))

(defun drover-notify-test--told-ids ()
  "Return the identifiers of the sessions told, oldest first."
  (mapcar (lambda (notification) (cdr (plist-get notification :key))) (reverse drover-notify-test--told)))

(defun drover-notify-test--on (id)
  "Turn notifications on for session ID, and follow."
  (drover-set-notify (drover-index-session (cons 'fake id)) t)
  (drover-notify-test--settle))

(ert-deftest drover-notify-test-choice ()
  "None notifies by default; the choice is the tree's top's, kept for its conversation.
Records tell it; it is read again from its file."
  (drover-test-with-backend (list (drover-test-session "root" :engine 'fake :engine-id "e-root")
                                  (drover-test-session "sub" :parent "root"))
                            (drover-test-with-state
                             (drover-index)
                             (should-not (drover-notify-p (drover-index-session '(fake . "root"))))
                             (should-not (drover-notify-p (drover-index-session '(fake . "sub"))))
                             ;; Chosen from the subagent, for the top of its tree.
                             (let ((inhibit-message t))
                               (drover-toggle-notify (drover-index-session '(fake . "sub"))))
                             (should (drover-notify-p (drover-index-session '(fake . "root"))))
                             (should (drover-notify-p (drover-index-session '(fake . "sub"))))
                             (should-not (drover-notify-chosen-p (drover-index-session '(fake . "sub"))))
                             ;; The records take it in, those of the tree changed for views.
                             (let ((drover-changed-hook (list (lambda () (should (member '(fake . "sub") drover-changed-sessions))))))
                               (drover-changed-now))
                             (should (drover-session-notify (drover-index-session '(fake . "root"))))
                             (should-not (drover-session-notify (drover-index-session '(fake . "sub"))))
                             ;; Kept by conversation, read again.
                             (should (equal (mapcar #'car (drover-read-data (drover-notify-file) 1 :sessions)) '((fake . "e-root"))))
                             (setq drover--notify-on nil)
                             (should (drover-notify-p (drover-index-session '(fake . "sub"))))
                             ;; Off again.
                             (drover-set-notify (drover-index-session '(fake . "root")) nil)
                             (should-not (drover-notify-p (drover-index-session '(fake . "sub"))))
                             (should-not (drover-read-data (drover-notify-file) 1 :sessions)))))

(ert-deftest drover-notify-test-unreadable-file ()
  "A file of notifications that does not read is told once, and none notifies."
  (drover-test-with-backend (list (drover-test-session "a"))
                            (drover-test-with-state
                             (make-directory drover-state-directory t)
                             (write-region "(:version 9 :sessions nil)" nil (drover-notify-file) nil 'silent)
                             (let ((warned nil))
                               (cl-letf (((symbol-function 'drover-warn) (lambda (&rest args) (push args warned))))
                                 (drover-index)
                                 (should-not (drover-notify-p (drover-index-session '(fake . "a"))))
                                 (should-not (drover-notify-p (drover-index-session '(fake . "a")))))
                               (should (length= warned 1))))))

(ert-deftest drover-notify-test-told-when-chosen ()
  "A session chosen is told once it comes to need the user, the others never.
Its notification goes once it no longer does."
  (drover-notify-test-with (list (drover-test-session "a" :status 'working)
                                 (drover-test-session "b" :status 'working))
    (drover-notify-test--on "a")
    (should-not drover-notify-test--told)
    (drover-notify-test--change
     (list (drover-test-session "a" :status 'done :since (float-time) :brief "Fixed the redirect")
           (drover-test-session "b" :status 'done :since (float-time))))
    (should (equal (drover-notify-test--told-ids) '("a")))
    (let ((told (car drover-notify-test--told)))
      (should (eq (plist-get told :status) 'done))
      (should (equal (plist-get told :title) "Session a"))
      (should (equal (plist-get told :body) "Fixed the redirect"))
      (should (equal (plist-get told :id) "drover:fake:a"))
      (should (equal (plist-get told :form) '(drover-notify-visit '(fake . "a")))))
    ;; Nothing more while it stands so.
    (drover-notify-test--change drover-test-sessions)
    (should (length= drover-notify-test--told 1))
    ;; Seen: removed.
    (drover-notify-test--change (list (drover-test-session "a" :status 'idle)
                                      (drover-test-session "b" :status 'done :since (float-time))))
    (should (equal drover-notify-test--removed '("drover:fake:a")))))

(ert-deftest drover-notify-test-overdue-told-unchosen ()
  "A session running a command past its timeout is told, though not chosen, as overdue.
Its record tells it as the watch of stalls gives it, not run here."
  (let ((drover-stall-function nil))
    (drover-notify-test-with (list (drover-test-session "a" :status 'working))
      (drover-notify-test--change
       (list (drover-test-session "a" :status 'failed :turn 'working :since (float-time)
                                  :detail "Running past its 10 min timeout since 14:32: make test"
                                  :overdue "Running past its 10 min timeout since 14:32: make test")))
      (should (equal (drover-notify-test--told-ids) '("a")))
      (should (equal (plist-get (car drover-notify-test--told) :body)
                     "Overdue: Running past its 10 min timeout since 14:32: make test"))
      ;; Seen, the command runs on: removed.
      (drover-notify-test--change (list (drover-test-session "a" :status 'working)))
      (should (equal drover-notify-test--removed '("drover:fake:a"))))))

(ert-deftest drover-notify-test-requests ()
  "A request is told as such; another status replaces its notification."
  (drover-notify-test-with (list (drover-test-session "a" :status 'working))
    (drover-notify-test--on "a")
    (drover-notify-test--change
     (list (drover-test-session "a" :status 'waiting :since (float-time)
                                :requests '((:kind permission :summary "rm -rf build")))))
    (let ((told (car drover-notify-test--told)))
      (should (eq (plist-get told :kind) 'permission))
      (should (equal (plist-get told :body) "Permission: rm -rf build")))
    ;; Another request: told again, the first removed.
    (drover-notify-test--change
     (list (drover-test-session "a" :status 'waiting :since (float-time)
                                :requests '((:kind question :summary "Which branch?")))))
    (should (length= drover-notify-test--told 2))
    (should (equal drover-notify-test--removed '("drover:fake:a")))
    (should (equal (plist-get (car drover-notify-test--told) :body) "Asks: Which branch?"))
    ;; Failed.
    (drover-notify-test--change
     (list (drover-test-session "a" :status 'failed :since (float-time) :detail "Rate limited")))
    (should (equal (plist-get (car drover-notify-test--told) :body) "Failed: Rate limited"))))

(ert-deftest drover-notify-test-subagent ()
  "A subagent waiting is told with the top of its tree's choice, answered from there."
  (drover-notify-test-with (list (drover-test-session "root" :status 'working)
                                 (drover-test-session "sub" :status 'working :parent "root"))
    (drover-notify-test--on "root")
    (drover-notify-test--change
     (list (drover-test-session "root" :status 'working)
           (drover-test-session "sub" :status 'waiting :parent "root" :since (float-time)
                                :requests '((:kind question :summary "Go on?")))))
    (should (equal (drover-notify-test--told-ids) '("sub")))
    ;; Visited, it opens the top of its tree.
    (let ((drover-test-calls nil))
      (eval (plist-get (car drover-notify-test--told) :form) t)
      (should (equal (assq :open drover-test-calls) '(:open "root" nil))))
    ;; A subagent whose turn ended is not told: its parent is.
    (drover-notify-test--change
     (list (drover-test-session "root" :status 'working)
           (drover-test-session "sub" :status 'done :parent "root" :since (float-time))))
    (should (equal (drover-notify-test--told-ids) '("sub")))
    (should (equal drover-notify-test--removed '("drover:fake:sub")))))

(ert-deftest drover-notify-test-what-stood-before ()
  "What needed the user before is not told: before the choice, the mode, or a late report."
  (drover-notify-test-with (list (drover-test-session "a" :status 'done :since 100.0)
                                 (drover-test-session "b" :status 'working))
    ;; Chosen while it needs the user: what the user saw is not told.
    (drover-notify-test--on "a")
    (should-not drover-notify-test--told)
    ;; What comes after is.
    (drover-notify-test--change
     (list (drover-test-session "a" :status 'waiting :since (float-time)
                                :requests '((:kind question :summary "Next?")))
           (drover-test-session "b" :status 'working)))
    (should (equal (drover-notify-test--told-ids) '("a")))
    ;; Reported late, needing the user since before the mode: not told.
    (drover-notify-test--on "b")
    (drover-notify-test--change
     (append drover-test-sessions (list (drover-test-session "c" :status 'done :since 100.0))))
    (drover-notify-test--on "c")
    (should (equal (drover-notify-test--told-ids) '("a")))))

(ert-deftest drover-notify-test-looking ()
  "A session the user looks at is not told."
  (drover-notify-test-with (list (drover-test-session "a" :status 'working))
    (drover-notify-test--on "a")
    (setq looking "a")
    (drover-notify-test--change (list (drover-test-session "a" :status 'done :since (float-time))))
    (should-not drover-notify-test--told)
    ;; Nor told later for what was seen.
    (setq looking nil)
    (drover-notify-test--change drover-test-sessions)
    (should-not drover-notify-test--told)))

(ert-deftest drover-notify-test-passing-through ()
  "A status passing through before its delay tells nothing."
  (drover-notify-test-with (list (drover-test-session "a" :status 'working))
    (drover-notify-test--on "a")
    (let ((drover-notify-delay 0.3))
      (drover-notify-test--change
       (list (drover-test-session "a" :status 'waiting :since (float-time)
                                  :requests '((:kind permission :summary "ls")))))
      (drover-notify-test--change (list (drover-test-session "a" :status 'working)))
      (sleep-for 0.4)
      (drover-notify-test--settle)
      (should-not drover-notify-test--told))))

(ert-deftest drover-notify-test-off ()
  "Turned off, a session's notification goes; the mode off removes them all."
  (drover-notify-test-with (list (drover-test-session "a" :status 'working)
                                 (drover-test-session "b" :status 'working))
    (drover-notify-test--on "a")
    (drover-notify-test--on "b")
    (drover-notify-test--change (list (drover-test-session "a" :status 'done :since (float-time))
                                      (drover-test-session "b" :status 'done :since (float-time))))
    (should (equal (sort (drover-notify-test--told-ids) #'string<) '("a" "b")))
    (drover-set-notify (drover-index-session '(fake . "a")) nil)
    (drover-notify-test--settle)
    (should (equal drover-notify-test--removed '("drover:fake:a")))
    (drover-notify-mode -1)
    (should (equal drover-notify-test--removed '("drover:fake:b" "drover:fake:a")))))

(ert-deftest drover-notify-test-on-again ()
  "Turned on while on, as reloading drover does, the mode keeps what it told, and follows on."
  (should (get 'drover-notify-mode 'restart-on-reload))
  (drover-notify-test-with (list (drover-test-session "a" :status 'working))
    (drover-notify-test--on "a")
    (drover-notify-test--change (list (drover-test-session "a" :status 'done :since (float-time))))
    (should (equal (drover-notify-test--told-ids) '("a")))
    (drover-notify-mode 1)
    (drover-notify-test--settle)
    (should-not drover-notify-test--removed)
    (should (length= drover-notify-test--told 1))
    ;; Seen: removed, as before.
    (drover-notify-test--change (list (drover-test-session "a" :status 'idle)))
    (should (equal drover-notify-test--removed '("drover:fake:a")))))

(ert-deftest drover-notify-test-state-of-other-layout ()
  "A state another version of drover made is carried over, what it told kept and its timers armed anew.
As drover's files loaded anew while the mode runs leave it: what is
due is told still, through a timer of the state carried, that of the
state before cancelled."
  (let ((drover--layouts (copy-hash-table drover--layouts))
        (drover--past-layouts (make-hash-table :test #'eq :weakness 'key)))
    (drover-notify-test-with (list (drover-test-session "a" :status 'working)
                                   (drover-test-session "b" :status 'working))
      (drover-notify-test--on "a")
      (drover-notify-test--on "b")
      (drover-notify-test--change (list (drover-test-session "a" :status 'done :since (float-time))
                                        (drover-test-session "b" :status 'working)))
      (should (equal (drover-notify-test--told-ids) '("a")))
      (let ((drover-notify-delay 0.2))
        (drover-notify-test--change (list (drover-test-session "a" :status 'done :since (float-time))
                                          (drover-test-session "b" :status 'done :since (float-time)))))
      (let* ((type 'drover-notify--state)
             (now (mapcar #'car (cl-struct-slot-info type)))
             ;; As a drover whose state held a slot more defined it.
             (older (append (seq-take now 2) '(older) (nthcdr 2 now)))
             (state drover-notify--state)
             (timer (drover-notify--state-timer state)))
        (should (memq timer timer-list))
        (puthash type (cons older (list type)) drover--layouts)
        (setq drover-notify--state
              (apply #'record type (mapcar (lambda (slot)
                                             (cond ((eq slot 'stamp) (drover-layout type))
                                                   ((seq-position now slot) (aref state (seq-position now slot)))
                                                   (t slot)))
                                           (cdr older))))
        ;; This drover's file loaded anew.
        (drover-note-layout type)
        (should-not (drover-layout-current-p drover-notify--state type))
        (drover-notify-mode 1)
        (should (drover-layout-current-p drover-notify--state type))
        (should-not (memq timer timer-list))
        (should (memq (drover-notify--state-timer drover-notify--state) timer-list))
        (sleep-for 0.3)
        (drover-notify-test--settle)
        (should (equal (drover-notify-test--told-ids) '("a" "b")))
        (should-not drover-notify-test--removed)
        ;; Turned off, it removes what the state before told too.
        (drover-notify-mode -1)
        (should (equal (sort drover-notify-test--removed #'string<) '("drover:fake:a" "drover:fake:b")))))))

(defvar drover-notify-test--peer nil
  "The sessions of the fake proxy of the host \"core\".")

(defun drover-notify-test--peer (&rest records)
  "Make RECORDS, plists of `drover-session-create', the sessions of core's proxy, and follow."
  (setq drover-notify-test--peer
        (mapcar (lambda (properties) (apply #'drover-session-create :backend 'peer :host "core" properties))
                records))
  (drover-backend-changed 'peer)
  (drover-notify-test--settle))

(defmacro drover-notify-test-with-peer (&rest body)
  "Run BODY as `drover-notify-test-with' does, the host core's proxy registered, serving nothing yet."
  (declare (indent 0) (debug t))
  `(drover-notify-test-with nil
     (let ((drover-notify-test--peer nil))
       (drover-test-register-simple 'peer (lambda () drover-notify-test--peer) :remote "core")
       ,@body)))

(ert-deftest drover-notify-test-other-hosts ()
  "A session of another host is told here as its owner chose, its host named.
Its owner tells its own desktop: this one tells as it would of its own,
once, and not of one its owner did not choose."
  (drover-notify-test-with-peer
    (drover-notify-test--peer '(:id "x" :title "Fix" :status working :notify t)
                              '(:id "y" :status working))
    (should-not drover-notify-test--told)
    (drover-notify-test--peer `(:id "x" :title "Fix" :status waiting :notify t :since ,(float-time)
                                    :requests ((:kind permission :summary "git push")))
                              `(:id "y" :status done :since ,(float-time)))
    (should (equal (drover-notify-test--told-ids) '("x")))
    (let ((told (car drover-notify-test--told)))
      (should (equal (plist-get told :title) "Fix · core"))
      (should (equal (plist-get told :host) "core"))
      (should (equal (plist-get told :body) "Permission: git push"))
      (should (equal (plist-get told :form) '(drover-notify-visit '(peer . "x")))))
    ;; Its owner sends it again, unchanged: nothing more.
    (drover-notify-test--peer '(:id "x" :title "Fix" :status waiting :notify t
                                    :requests ((:kind permission :summary "git push"))))
    (should (length= drover-notify-test--told 1))
    ;; Answered there: removed here.
    (drover-notify-test--peer '(:id "x" :title "Fix" :status working :notify t))
    (should (equal drover-notify-test--removed '("drover:peer:x")))))

(ert-deftest drover-notify-test-other-host-unheard ()
  "A host not heard from for a while leaves what was told of it as it stood.
Back with its session needing the user as before, nothing is told
again; what needed the user while it was unheard, untold, is told once
it is back."
  (drover-notify-test-with-peer
    (drover-notify-test--peer '(:id "x" :status working :notify t))
    (drover-notify-test--peer `(:id "x" :status done :since ,(float-time) :notify t))
    (should (equal (drover-notify-test--told-ids) '("x")))
    ;; Unheard: the notification stays.
    (drover-notify-test--peer `(:id "x" :status done :since ,(float-time) :notify t :stale ,(float-time)))
    (should-not drover-notify-test--removed)
    ;; Back, as it was: not told again.
    (drover-notify-test--peer `(:id "x" :status done :since ,(float-time) :notify t))
    (should (length= drover-notify-test--told 1))
    (should-not drover-notify-test--removed)
    ;; Its host went unheard before its notification was due: told once back.
    (let ((drover-notify-delay 0.2))
      (drover-notify-test--peer `(:id "x" :status failed :since ,(float-time) :notify t))
      (drover-notify-test--peer `(:id "x" :status failed :since ,(float-time) :notify t :stale ,(float-time)))
      (sleep-for 0.3)
      (drover-notify-test--settle)
      (should (length= drover-notify-test--told 1))
      (drover-notify-test--peer `(:id "x" :status failed :since ,(float-time) :notify t))
      (sleep-for 0.3)
      (drover-notify-test--settle)
      (should (length= drover-notify-test--told 2))
      (should (eq (plist-get (car drover-notify-test--told) :status) 'failed)))))

(ert-deftest drover-notify-test-backend-back ()
  "A backend registered anew, as another host's proxy once the remote layer restarts, tells nothing again.
One not back within `drover-notify-unheard-wait' has its notifications removed."
  (drover-notify-test-with-peer
    (drover-notify-test--peer '(:id "x" :status working :notify t))
    (drover-notify-test--peer `(:id "x" :status done :since ,(float-time) :notify t))
    (should (equal (drover-notify-test--told-ids) '("x")))
    (let ((register (lambda ()
                      (drover-test-register-simple 'peer (lambda () drover-notify-test--peer) :remote "core")
                      (drover-backend-changed 'peer)
                      (drover-notify-test--settle))))
      ;; Gone, then back with the session as it was: nothing told nor removed.
      (drover-unregister-backend 'peer)
      (drover-notify-test--settle)
      (should-not drover-notify-test--removed)
      (funcall register)
      (should (length= drover-notify-test--told 1))
      (should-not drover-notify-test--removed)
      ;; Gone for good: removed once the wait is over.
      (let ((drover-notify-unheard-wait 0.1))
        (drover-unregister-backend 'peer)
        (drover-notify-test--settle)
        (should-not drover-notify-test--removed)
        (sleep-for 0.2)
        (drover-notify-test--settle)
        (should (equal drover-notify-test--removed '("drover:peer:x")))))))

(ert-deftest drover-notify-test-needing-shared ()
  "The desktop and the phones tell the same sessions needing the user.
A subagent whose turn ended needs nothing, its parent listed or not;
one waiting does, and so does the top of a tree; another host's alike."
  (drover-test-with-backend (list (drover-test-session "top" :status 'done)
                                  (drover-test-session "ended" :status 'done :parent "gone")
                                  (drover-test-session "asking" :status 'waiting :parent "gone")
                                  (drover-test-session "working" :status 'working))
    (drover-test-with-state
     (drover-test-register-simple 'peer (list (drover-session-create :backend 'peer :id "x" :host "core"
                                                                     :status 'waiting)
                                              (drover-session-create :backend 'peer :id "y" :host "core"
                                                                     :status 'waiting :stale 1.0))
                                  :remote "core")
     (drover-index)
     (should (equal (seq-filter (lambda (key) (drover-index-needing key))
                                '((fake . "top") (fake . "ended") (fake . "asking") (fake . "working")
                                  (peer . "x") (peer . "y")))
                    '((fake . "top") (fake . "asking") (peer . "x")))))))

(provide 'drover-notify-test)
;;; drover-notify-test.el ends here
