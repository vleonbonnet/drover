;;; drover-remote-owners-test.el --- Tests of the owners of work other hosts hold  -*- lexical-binding: t; -*-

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

;; One owner per item across hosts, through two batch Emacs: this one,
;; whose agent calls the tools as its session t, and the agent of
;; test/drover-remote-agent.el, which owns the sessions s0 and s1 and
;; keeps their lists.  A call on a session of the agent is checked
;; there, where the list holding its item is kept, and here, where an
;; item of this host's list may name it; a call on a session of this
;; host is checked on the agent too.  An agent of an older drover tells
;; nothing, and a call on its session is refused.

;;; Code:

(require 'drover-remote-test)
(require 'drover-remote-items-test)
(require 'drover-anvil-test)
(require 'drover-remote-owners)

(defmacro drover-remote-owners-test-with (&rest body)
  "Run BODY as `drover-remote-items-test-with' does, the tools called by t.
This host's sessions t and u run the conversations conv-t and conv-u
of the fake engine, which links name here, and take prompts."
  (declare (indent 0) (debug t))
  `(drover-test-with-engines
     (drover-remote-items-test-with nil
       (let ((drover-anvil-callers '(drover-anvil-test-caller))
             (anvil-server-request-meta '((fake.session . "t")))
             (drover-anvil--started (make-hash-table :test #'equal))
             (drover-anvil--sent (make-hash-table :test #'equal)))
         (drover-test-register-engine 'fake :directory #'ignore)
         (drover-anvil-test--register-agent-operations)
         (setq drover-test-sessions (list (drover-test-session "t" :engine 'fake :engine-id "conv-t" :status 'idle)
                                          (drover-test-session "u" :engine 'fake :engine-id "conv-u" :status 'idle)))
         (drover-backend-changed 'fake)
         (drover-changed-now)
         ,@body))))

(defun drover-remote-owners-test-refusal (key &rest arguments)
  "Return why drover-session-send to KEY with ARGUMENTS is refused, its job waited for."
  (cadr (should-error (apply #'drover-remote-items-test-tool #'drover-anvil--tool-send key arguments))))

(defconst drover-remote-owners-test-advice
  ".  Tell the user which session owns it, or, if the user should let this call act on it anyway, call drover-session-send again with override, saying why: the user is asked to allow it"
  "How a refusal of drover-session-send ends.")

(ert-deftest drover-remote-owners-test-call-there ()
  "A call on a session of another host is checked there: the item its list holds, and the task it served first."
  (drover-remote-owners-test-with
    (drover-remote-items-test-give)
    (drover-remote-test-command "item-take" :id "s0" :n 1 :to "agent-session:fake/s1" :title "Session s1")
    (drover-remote-test-synced 2 (lambda (session) (eq (drover-session-status session) 'idle)))
    (let ((why (drover-remote-owners-test-refusal "remote:agent/fake/s1" "Go on")))
      (should (string-prefix-p "Refused: another session owns this open work, and only its owner acts on it: " why))
      ;; Named as this host names them, with the agent's name.
      (should (string-search "[[agent-session://agent/fake/s1][Session s1]] owns item 1, “Cache key” (open), of the list of [[agent-session://agent/fake/s0][Session s0]], as the session that took it"
                             why))
      (should (string-search "[[agent-session://agent/fake/s1][Session s1]] owns the task [[id:H-WAITING][Hear from the vendor]] (blocked), as the first session serving it"
                             why))
      (should (string-suffix-p drover-remote-owners-test-advice why)))
    (should-not (drover-remote-test-calls "send"))
    ;; s0 took nothing and serves no task: prompted.
    (should (member (alist-get 'outcome (drover-remote-items-test-tool #'drover-anvil--tool-send "remote:agent/fake/s0" "Hi"))
                    '("sent" "queued")))
    ;; An override sends it, logged here.
    (should (member (alist-get 'outcome (drover-remote-items-test-tool #'drover-anvil--tool-send "remote:agent/fake/s1"
                                                                      "Go on" "The user asked for it"))
                    '("sent" "queued")))
    (should (equal (mapcar #'cadr (drover-remote-test-calls "send")) '("s0" "s1")))
    (should (seq-find (lambda (line)
                        (string-match-p "\tdrover-session-send\tcaller=fake/t\tsession=remote:agent/fake/s1\toverride\tThe user asked for it"
                                        line))
                      (drover-anvil-test-log)))
    ;; Its item done there, it owns the task alone.
    (drover-remote-test-command "items-set" :id "s0" :items [["Cache key" "done" :false 1]])
    (let ((why (drover-remote-owners-test-refusal "remote:agent/fake/s1" "Go on")))
      (should-not (string-search "item 1" why))
      (should (string-search "owns the task [[id:H-WAITING]" why)))))

(ert-deftest drover-remote-owners-test-held-here ()
  "A call on a session of another host is checked here too, where an item of this host's list names it."
  (drover-remote-owners-test-with
    (drover-items-set (drover-find 'fake "u")
                      (list (list :title "Port the parser" :status 'open
                                  :session (list :engine 'fake :id "s1" :host "agent" :title "Session s1"))))
    (should (equal (drover-remote-owners-test-refusal "remote:agent/fake/s1" "Go on")
                   (concat "Refused: another session owns this open work, and only its owner acts on it: "
                           "[[agent-session://agent/fake/s1][Session s1]] owns item 1, “Port the parser” (open), of the list of [[agent-session:fake/conv-u][Session u]], as the session that took it"
                           drover-remote-owners-test-advice)))
    (should-not (drover-remote-test-calls "send"))))

(ert-deftest drover-remote-owners-test-call-here-held-there ()
  "A call on a session of this host is checked on the other host, which holds an item it took."
  (drover-remote-owners-test-with
    (drover-remote-items-test-give)
    (drover-remote-test-command "item-take" :id "s0" :n 1 :to "agent-session://viewer/fake/conv-u" :title "Session u")
    (should (equal (drover-remote-owners-test-refusal "fake/u" "Go on")
                   (concat "Refused: another session owns this open work, and only its owner acts on it: "
                           "[[agent-session:fake/conv-u][Session u]] owns item 1, “Cache key” (open), of the list of [[agent-session://agent/fake/s0][Session s0]], as the session that took it"
                           drover-remote-owners-test-advice)))
    (should-not (assq :submit drover-test-calls))
    ;; The owner prompts itself.
    (let ((anvil-server-request-meta '((fake.session . "u"))))
      (should (equal (alist-get 'outcome (drover-remote-items-test-tool #'drover-anvil--tool-send "fake/u" "Note it"))
                     "sent")))))

(ert-deftest drover-remote-owners-test-request ()
  "The request owners is checked as it comes, and answers what the agent holds."
  (drover-remote-owners-test-with
    (drover-remote-items-test-give)
    (drover-remote-test-command "item-take" :id "s0" :n 1 :to "agent-session:fake/s1" :title "Session s1")
    (pcase-let ((`(,reply ,error) (drover-remote-items-test-ask '(:op "owners" :s "not a link"))))
      (should-not reply)
      (should (equal error "no session of known shape")))
    (pcase-let ((`(,reply ,error) (drover-remote-items-test-ask '(:op "owners"))))
      (should-not reply)
      (should (equal error "neither a session nor headings")))
    (pcase-let ((`(,reply ,error) (drover-remote-items-test-ask '(:op "owners" :h ["H-WAITING"]))))
      (should-not error)
      (let ((owned (mapcar #'drover-remote-owners--decode (append (plist-get reply :owned) nil))))
        (should (equal (mapcar (lambda (entry) (list (plist-get entry :kind) (plist-get entry :heading)
                                                     (plist-get (plist-get entry :owner) :id)
                                                     (plist-get (plist-get entry :owner) :host)))
                               owned)
                       '((task "H-WAITING" "s1" "agent"))))))))

;;;; Bots

(defun drover-remote-owners-test-run (agents)
  "Have this host's sessions run AGENTS, an alist (ID . AGENT), from now on."
  (setq drover-test-sessions
        (mapcar (lambda (session)
                  (let ((copy (drover-copy-record session)))
                    (setf (drover-session-agent copy) (cdr (assoc (drover-session-id session) agents)))
                    copy))
                drover-test-sessions))
  (drover-backend-changed 'fake)
  (drover-changed-now))

(defun drover-remote-owners-test-create-refusal (directory)
  "Return why a session started in DIRECTORY on the heading H-WAITING is refused, its job waited for."
  (cadr (should-error (drover-remote-items-test-tool #'drover-anvil--tool-create nil directory
                                                     "Take [[id:H-WAITING][the vendor]] on."))))

(ert-deftest drover-remote-owners-test-bot-here ()
  "Sessions of one bot of this host count as one owner of the work another host holds."
  (drover-remote-owners-test-with
    (drover-remote-test-command "items-set" :id "s0" :items [["Cache key" "open"] ["Vendor" "open" "H-WAITING"]])
    (dolist (number '(1 2))
      (drover-remote-test-command "item-take" :id "s0" :n number :to "agent-session://viewer/fake/conv-u"
                                  :title "Session u"))
    (let ((drover-owners-bot-agents '("pr-watch" "triage"))
          (item "[[agent-session:fake/conv-u][Session u]], a session of the bot pr-watch, owns item 1, “Cache key” (open), of the list of [[agent-session://agent/fake/s0][Session s0]], as the session that took it")
          (heading "[[agent-session:fake/conv-u][Session u]], a session of the bot pr-watch, owns item 2, “Vendor” (blocked), of the list of [[agent-session://agent/fake/s0][Session s0]], as the session that took it"))
      ;; t, another run of u's bot, prompts u, and starts a session on
      ;; the heading of an item u took, both held there.
      (drover-remote-owners-test-run '(("t" . "pr-watch") ("u" . "pr-watch")))
      (should (equal (alist-get 'outcome (drover-remote-items-test-tool #'drover-anvil--tool-send "fake/u" "Go on"))
                     "sent"))
      (should (equal (alist-get 'outcome (drover-remote-items-test-tool #'drover-anvil--tool-create nil dir
                                                                       "Take [[id:H-WAITING][the vendor]] on."))
                     "started"))
      ;; Another bot, and a session running no bot, are refused, u's bot named.
      (dolist (agent '("triage" "build"))
        (drover-remote-owners-test-run `(("t" . ,agent) ("u" . "pr-watch")))
        (should (equal (drover-remote-owners-test-refusal "fake/u" "Go on")
                       (concat "Refused: another session owns this open work, and only its owner acts on it: "
                               item "; " heading drover-remote-owners-test-advice)))
        (should (string-search heading (drover-remote-owners-test-create-refusal dir))))
      (should (equal (mapcar #'cdr (seq-filter (lambda (call) (eq (car call) :submit)) drover-test-calls))
                     (list (list "u" (drover-anvil-test-signed "Go on"))))))
    ;; Not listed as a bot here, u owns its work alone.
    (drover-remote-owners-test-run '(("t" . "pr-watch") ("u" . "pr-watch")))
    (should (string-search "[[agent-session:fake/conv-u][Session u]] owns item 1, “Cache key” (open)"
                           (drover-remote-owners-test-refusal "fake/u" "Go on")))
    (should (string-search "[[agent-session:fake/conv-u][Session u]] owns item 2, “Vendor” (blocked)"
                           (drover-remote-owners-test-create-refusal dir)))))

(ert-deftest drover-remote-owners-test-bot-there ()
  "A session of another host's bot is that host's: refused here, named with the bot that host tells."
  (drover-remote-owners-test-with
    (drover-remote-test-command "items-set" :id "s0" :items [["Cache key" "open"]])
    (drover-remote-test-command "item-take" :id "s0" :n 1 :to "agent-session:fake/s1" :title "Session s1")
    (drover-remote-test-command "change" :ids ["s1"] :agent "pr-watch" :status "idle" :now t)
    (should (drover-remote-test-wait (lambda () (equal (drover-session-agent (drover-remote-test-session "s1"))
                                                       "pr-watch"))))
    ;; An item of this host's list that s1 took.
    (drover-items-set (drover-find 'fake "u")
                      (list (list :title "Port the parser" :status 'open
                                  :session (list :engine 'fake :id "s1" :host "agent" :title "Session s1"))))
    (drover-remote-owners-test-run '(("t" . "pr-watch")))
    (let ((drover-owners-bot-agents '("pr-watch"))
          (there "[[agent-session://agent/fake/s1][Session s1]]%s owns item 1, “Cache key” (open), of the list of [[agent-session://agent/fake/s0][Session s0]], as the session that took it")
          (here "[[agent-session://agent/fake/s1][Session s1]]%s owns item 1, “Port the parser” (open), of the list of [[agent-session:fake/conv-u][Session u]], as the session that took it"))
      ;; The agent lists no bots, as an older drover: s1 is named alone.
      (should (equal (drover-remote-owners-test-refusal "remote:agent/fake/s1" "Go on")
                     (concat "Refused: another session owns this open work, and only its owner acts on it: "
                             (format here "") "; " (format there "") drover-remote-owners-test-advice)))
      ;; Its bot of the same name is not this host's: t is refused, s1
      ;; named with the bot the agent tells, held there and here.
      (drover-remote-test-command "bots" :names ["pr-watch"])
      (should (equal (drover-remote-owners-test-refusal "remote:agent/fake/s1" "Go on")
                     (let ((bot ", a session of the bot pr-watch,"))
                       (concat "Refused: another session owns this open work, and only its owner acts on it: "
                               (format here bot) "; " (format there bot) drover-remote-owners-test-advice))))
      (should-not (drover-remote-test-calls "send"))
      ;; The agent tells its bots, and the bot of its own session alone.
      (pcase-let ((`(,reply ,error) (drover-remote-items-test-ask '(:op "owners" :s "agent-session://agent/fake/s1"))))
        (should-not error)
        (should (equal (plist-get reply :b) ["pr-watch"]))
        (let ((owned (append (plist-get reply :owned) nil)))
          (should (equal (mapcar (lambda (data) (plist-get data :ob)) owned) '("pr-watch")))
          (should (equal (plist-get (plist-get (drover-remote-owners--decode (car owned) "agent") :owner) :bot)
                         "pr-watch"))
          (should-not (plist-get (plist-get (drover-remote-owners--decode (car owned) "other") :owner) :bot))))
      (should (equal (drover-remote-owners--bots ["a" 1 "" "a" "b"]) '("a" "b"))))))

(ert-deftest drover-remote-owners-test-bot-start-there ()
  "A session started on another host running one of its bots is refused here, as that host tells its bots."
  (drover-remote-owners-test-with
    (drover-remote-test-command "change" :ids ["s1"] :agent "pr-watch" :status "idle" :now t)
    (should (drover-remote-test-wait (lambda () (equal (drover-session-agent (drover-remote-test-session "s1"))
                                                       "pr-watch"))))
    ;; t runs this host's bot pr-watch, another bot than the agent's of that name.
    (drover-remote-owners-test-run '(("t" . "pr-watch")))
    (let ((drover-owners-bot-agents '("pr-watch"))
          (asked nil)
          (refused (lambda (tool kept)
                     (format "Refused: pr-watch is the agent of a bot of agent, and only that bot's own runs start sessions of it%s.  Tell the user, or, if the user should let this call start it anyway, call %s again with override, saying why: the user is asked to allow it"
                             (if kept ": a fork runs the agent of the session it forks, unless given another" "")
                             tool))))
      (cl-letf (((symbol-function 'drover-remote-start-later)
                 (lambda (name &rest _) (push name asked))))
        ;; The agent lists no bots: a session there running pr-watch is no bot's, and starts.
        (drover-anvil--tool-create nil "/work/" "Watch." nil nil "pr-watch" nil nil "agent")
        (should (drover-remote-test-wait (lambda () asked)))
        ;; The agent lists it: refused, nothing asked to start.
        (drover-remote-test-command "bots" :names ["pr-watch"])
        (setq asked nil)
        (should (equal (cadr (should-error (drover-remote-items-test-tool #'drover-anvil--tool-create nil "/work/" "Watch."
                                                                          nil nil "pr-watch" nil nil "agent")))
                       (funcall refused "drover-session-create" nil)))
        (should-not asked)
        ;; An override starts it.
        (drover-anvil--tool-create nil "/work/" "Watch." nil nil "pr-watch" nil nil "agent" "The user asked")
        (should (drover-remote-test-wait (lambda () asked))))
      ;; A fork of s1 runs its agent: refused, then forked there with an override.
      (should (equal (cadr (should-error (drover-remote-items-test-tool #'drover-anvil--tool-fork "remote:agent/fake/s1")))
                     (funcall refused "drover-session-fork" t)))
      (should-not (drover-remote-test-calls "fork"))
      (should (equal (alist-get 'outcome (drover-remote-items-test-tool #'drover-anvil--tool-fork "remote:agent/fake/s1"
                                                                       nil nil nil "The user asked"))
                     "forked"))
      (should (equal (mapcar #'cadr (drover-remote-test-calls "fork")) '("s1")))
      ;; Asked its bots alone, the agent tells them, owning nothing.
      (pcase-let ((`(,reply ,error) (drover-remote-items-test-ask '(:op "owners" :b t))))
        (should-not error)
        (should (equal (plist-get reply :b) ["pr-watch"]))
        (should (equal (plist-get reply :owned) []))))))

(provide 'drover-remote-owners-test)
;;; drover-remote-owners-test.el ends here
