;;; drover-owners-test.el --- Tests for the owners of items and tasks  -*- lexical-binding: t; -*-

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

;; One owner per item, on one host, through the tools of drover-anvil
;; on the fake backend and the Org fixture of drover-items-test: each
;; tool acting on a session that owns open work refused, the owner
;; named, and acting with an override, logged; an item done, and the
;; owner itself, acting; the first session serving a task owning it,
;; and a start of the task, a session linking it and a fork of it
;; refused.  test/drover-remote-owners-test.el checks the work other
;; hosts hold.

;;; Code:

(require 'ert)
(require 'drover-test-helpers)
;; Their fixtures: the caller of the tools, an Org file of headings, a
;; queue, the tool starting tasks waited for.
(require 'drover-anvil-test)
(require 'drover-anvil-task-test)
(require 'drover-items-test)
(require 'drover-owners)

(defmacro drover-owners-test-with (sessions &rest body)
  "Run BODY with the tools called by the fake session me, and SESSIONS more.
me runs in `directory', its conversation conv-me, and was created
first; links name the conversations of the fake engine.  The Org file
of `drover-items-test-org' is visited, the prompt queue empty."
  (declare (indent 1) (debug t))
  `(drover-test-with-engines
     (drover-test-register-engine 'fake :directory #'ignore)
     (drover-items-test-with-org
       (drover-anvil-test-with (cons (drover-test-session "me" :engine 'fake :engine-id "conv-me"
                                                          :directory directory :status 'working :created 1.0)
                                     ,sessions)
                               "me"
                               ,@body))))

(defun drover-owners-test-other (&rest properties)
  "Return the fake session other, of conversation conv-other, with PROPERTIES."
  (apply #'drover-test-session "other" :engine 'fake :engine-id "conv-other" :status 'working :created 2.0
         properties))

(defun drover-owners-test-take ()
  "Have the list of me hold item 1, open, which other took, and item 2, done, also its."
  (drover-items-test-set '(((title . "Fix the cache key") (status . "open") (session . "fake/other"))
                           ((title . "Old fix") (status . "done") (session . "fake/other")))))

(defmacro drover-owners-test-as (caller &rest body)
  "Run BODY with the tools called by the fake session CALLER, nil for none named."
  (declare (indent 1) (debug t))
  `(let ((anvil-server-request-meta (and ,caller (list (cons 'fake.session ,caller)))))
     ,@body))

(defun drover-owners-test-refusal (function &rest arguments)
  "Return why the tool FUNCTION called with ARGUMENTS is refused."
  (cadr (should-error (apply function arguments))))

(defconst drover-owners-test-item
  "[[agent-session:fake/conv-other][Session other]] owns item 1, “Fix the cache key” (open), of the list of [[agent-session:fake/conv-me][Session me]], as the session that took it"
  "How a refusal names item 1 of the list of me, which other took.")

(defun drover-owners-test-refused-p (why tool &rest owned)
  "Return non-nil when WHY is the refusal of TOOL naming OWNED, in order."
  (equal why (format "Refused: another session owns this open work, and only its owner acts on it: %s.  Tell the user which session owns it, or, if the user should let this call act on it anyway, call %s again with override, saying why: the user is asked to allow it"
                     (string-join owned "; ") tool)))

(defun drover-owners-test-logged (regexp)
  "Return the line of the tools' log REGEXP matches, or nil."
  (seq-find (lambda (line) (string-match-p regexp line)) (drover-anvil-test-log)))

;;;; Items

(ert-deftest drover-owners-test-send ()
  "A prompt to a session owning an open item is refused, the owner named; its owner and an override send it."
  (drover-owners-test-with (list (drover-owners-test-other))
    (drover-owners-test-take)
    (should (drover-owners-test-refused-p
             (drover-owners-test-refusal #'drover-anvil--tool-send "fake/other" "Go on")
             "drover-session-send" drover-owners-test-item))
    ;; Nothing went, and the refusal is logged; item 2 is done, and owned no more.
    (should-not (assq :submit drover-test-calls))
    (should (drover-owners-test-logged "\tdrover-session-send\tcaller=fake/me\tsession=fake/other\trefused\tRefused: "))
    ;; The owner prompts itself.
    (drover-owners-test-as "other"
      (should (equal (alist-get 'outcome (drover-anvil-test-json (drover-anvil--tool-send "fake/other" "Note this")))
                     "sent")))
    ;; An override sends it, logged with its reason.
    (should (equal (alist-get 'outcome (drover-anvil-test-json
                                        (drover-anvil--tool-send "fake/other" "Go on" "The user asked me to")))
                   "sent"))
    (should (equal (seq-filter (lambda (call) (eq (car call) :submit)) (reverse drover-test-calls))
                   (list '(:submit "other" "Note this") (list :submit "other" (drover-anvil-test-signed "Go on")))))
    (should (drover-owners-test-logged "\tdrover-session-send\tcaller=fake/me\tsession=fake/other\toverride\tThe user asked me to\\'"))
    ;; A blank override is none; one that is no text is refused.
    (should (drover-owners-test-refused-p
             (drover-owners-test-refusal #'drover-anvil--tool-send "fake/other" "Go on" " ")
             "drover-session-send" drover-owners-test-item))
    (should (string-match-p "\\`override is the reason"
                            (drover-owners-test-refusal #'drover-anvil--tool-send "fake/other" "Go on" t)))
    ;; Its item done, it owns no open work: anyone prompts it.
    (drover-items-test-set '(((id . 1) (title . "Fix the cache key") (status . "done"))))
    (setq drover-test-calls nil)
    (should (equal (alist-get 'outcome (drover-anvil-test-json (drover-anvil--tool-send "fake/other" "Thanks")))
                   "sent"))))

(ert-deftest drover-owners-test-each-tool ()
  "Answering, interrupting, archiving and scheduling for an owner are refused, and done with an override."
  (drover-owners-test-with (list (drover-owners-test-other :directory directory))
    (drover-anvil-test-with-schedule
      ;; The queue's fixture names the engines anew: links name the fake one's.
      (drover-test-register-engine 'fake :directory #'ignore)
      (setq drover-anvil-test-requests '(("other" (:id "p" :kind permission :choices ("once" "always" "reject")))))
      (drover-owners-test-take)
      (dolist (call `((drover-session-answer ,#'drover-anvil--tool-answer "fake/other" "p" "once" nil nil)
                      (drover-session-interrupt ,#'drover-anvil--tool-interrupt "fake/other")
                      (drover-schedule ,#'drover-anvil--tool-schedule "fake/other" "Later." "in 1h" nil)
                      (drover-session-archive ,#'drover-anvil--tool-archive "fake/other")))
        (pcase-let ((`(,tool ,function . ,arguments) call))
          (should (drover-owners-test-refused-p (apply #'drover-owners-test-refusal function arguments)
                                                (symbol-name tool) drover-owners-test-item))))
      ;; Nothing was done.
      (should-not (seq-filter (lambda (call) (memq (car call) '(:answer :interrupt :archive))) drover-test-calls))
      (should-not (drover-schedule--jobs))
      ;; With an override, each acts.
      (should (equal (alist-get 'outcome (drover-anvil-test-json
                                          (drover-anvil--tool-answer "fake/other" "p" "once" nil nil "Approved by the user")))
                     "answered"))
      (should (equal (alist-get 'outcome (drover-anvil-test-json
                                          (drover-anvil--tool-interrupt "fake/other" "The user said stop")))
                     "interrupted"))
      (should (equal (alist-get 'outcome (drover-anvil-test-json
                                          (drover-anvil--tool-schedule "fake/other" "Later." "in 1h" nil "The user wants it")))
                     "scheduled"))
      (should (length= (drover-schedule--jobs) 1))
      (should (equal (alist-get 'outcome (drover-anvil-test-json
                                          (drover-anvil--tool-archive "fake/other" "The user is done with it")))
                     "archived"))
      (dolist (tool '("drover-session-answer" "drover-session-interrupt" "drover-schedule" "drover-session-archive"))
        (should (drover-owners-test-logged (format "\t%s\tcaller=fake/me\tsession=fake/other\toverride\t" tool)))))))

(ert-deftest drover-owners-test-unknown-caller ()
  "A caller its client names not owns nothing: refused, told so."
  (drover-owners-test-with (list (drover-owners-test-other))
    (drover-owners-test-take)
    (drover-owners-test-as nil
      (should (string-search "only its owner acts on it (the caller is unknown: its client names no session, which owns nothing): "
                             (drover-owners-test-refusal #'drover-anvil--tool-send "fake/other" "Go on"))))
    (should-not (assq :submit drover-test-calls))))

;;;; Tasks

(ert-deftest drover-owners-test-task ()
  "The first session serving a task owns it while it is open: driving it, or starting the task, is refused."
  (drover-owners-test-with (list (drover-test-session "early" :engine 'fake :engine-id "conv-early" :created 10.0
                                                      :updated 50.0 :status 'working)
                                 (drover-test-session "late" :engine 'fake :engine-id "conv-late" :created 20.0
                                                      :updated 90.0 :status 'working)
                                 (drover-test-session "done" :engine 'fake :engine-id "conv-done" :created 5.0
                                                      :status 'working))
    (drover-task-note-session '(fake . "early") "H-TODO")
    (drover-task-note-session '(fake . "late") "H-TODO")
    (drover-task-note-session '(fake . "done") "H-DONE")
    (let ((task "[[agent-session:fake/conv-early][Session early]] owns the task [[id:H-TODO][Fix the cache key]] (open), as the first session serving it"))
      ;; Created first, whatever was active last.
      (should (drover-owners-test-refused-p (drover-owners-test-refusal #'drover-anvil--tool-send "fake/early" "Go on")
                                            "drover-session-send" task))
      (should (equal (alist-get 'outcome (drover-anvil-test-json (drover-anvil--tool-send "fake/late" "Go on")))
                     "sent"))
      ;; A task done is owned no more.
      (should (equal (alist-get 'outcome (drover-anvil-test-json (drover-anvil--tool-send "fake/done" "Go on")))
                     "sent"))
      ;; Starting the task again starts a session in its owner's place.
      (should (drover-owners-test-refused-p
               (cadr (should-error (drover-anvil-task-test-start "H-TODO")))
               "drover-task-start" task))
      (should (drover-owners-test-logged "\tdrover-task-start\tcaller=fake/me\tsession=-\trefused\tRefused: "))
      ;; An override, or the owner, passes, and meets what the heading leaves open.
      (should (string-match-p "neither a repository nor a folder"
                              (cadr (should-error (drover-anvil-task-test-start "H-TODO" nil nil nil nil "Asked")))))
      (drover-owners-test-as "early"
        (should (string-match-p "neither a repository nor a folder"
                                (cadr (should-error (drover-anvil-task-test-start "H-TODO"))))))
      ;; A task nobody serves has no owner.
      (should (string-match-p "neither a repository nor a folder"
                              (cadr (should-error (drover-anvil-task-test-start "H-STARTED"))))))))

(ert-deftest drover-owners-test-item-of-a-heading ()
  "Starting the task of a heading an open item of which another session took is refused, that session named."
  (drover-owners-test-with (list (drover-owners-test-other))
    (drover-items-test-set '(((title . "Port it") (status . "open") (heading . "H-STARTED") (session . "fake/other"))))
    (should (drover-owners-test-refused-p
             (cadr (should-error (drover-anvil-task-test-start "H-STARTED")))
             "drover-task-start"
             "[[agent-session:fake/conv-other][Session other]] owns item 1, “Port it” (open), of the list of [[agent-session:fake/conv-me][Session me]], as the session that took it"))))

(ert-deftest drover-owners-test-start-on-a-task ()
  "A session whose first prompt links an owned task, and a fork of one, are refused; others start."
  (drover-owners-test-with (list (drover-owners-test-other))
    (drover-task-note-session '(fake . "other") "H-TODO")
    (let ((task "[[agent-session:fake/conv-other][Session other]] owns the task [[id:H-TODO][Fix the cache key]] (open), as the first session serving it")
          (forks nil))
      (should (drover-owners-test-refused-p
               (drover-owners-test-refusal #'drover-anvil--tool-create nil nil "Take [[id:H-TODO][the cache key]] on.")
               "drover-session-create" task))
      (should-not (assq :create drover-test-calls))
      (should (equal (alist-get 'outcome (drover-anvil-test-json
                                          (drover-anvil--tool-create nil nil "Take [[id:H-TODO][the cache key]] on."
                                                                     nil nil nil nil nil nil "The user asked for it")))
                     "started"))
      (should (equal (alist-get 'outcome (drover-anvil-test-json (drover-anvil--tool-create nil nil "Look around.")))
                     "started"))
      (setf (alist-get 'fake drover--backends)
            (append (list :fork-hidden (lambda (session then _else)
                                         (push (drover-session-id session) forks)
                                         (let ((fork (drover-test-session (format "fork-%d" (length forks))
                                                                          :engine 'fake
                                                                          :engine-id (format "conv-fork-%d" (length forks)))))
                                           (setq drover-test-sessions (append drover-test-sessions (list fork)))
                                           (drover-backend-changed 'fake)
                                           (funcall then fork))))
                    (alist-get 'fake drover--backends)))
      ;; A fork linked to the task; the fork of the owner, whose task the fork serves.
      (should (drover-owners-test-refused-p
               (cadr (should-error (drover-anvil-task-test-answer (drover-anvil--tool-fork "fake/me" "H-TODO"))))
               "drover-session-fork" task))
      (should (drover-owners-test-refused-p
               (cadr (should-error (drover-anvil-task-test-answer (drover-anvil--tool-fork "fake/other"))))
               "drover-session-fork" task))
      (should-not forks)
      ;; The owner forks itself; an override forks.
      (drover-owners-test-as "other"
        (should (equal (alist-get 'outcome (drover-anvil-task-test-answer (drover-anvil--tool-fork))) "forked")))
      (should (equal (alist-get 'outcome (drover-anvil-task-test-answer
                                          (drover-anvil--tool-fork "fake/me" "H-TODO" nil nil "The user asked")))
                     "forked"))
      (should (equal forks '("me" "other"))))))

(ert-deftest drover-owners-test-held ()
  "What this host holds of a session's work, and of a heading's, as other hosts are told it."
  (drover-owners-test-with (list (drover-owners-test-other))
    (drover-owners-test-take)
    (drover-task-note-session '(fake . "other") "H-TODO")
    (let ((other (drover-owners-of-record (drover-find 'fake "other")))
          (held nil))
      (drover-owners-held (list :session other) (lambda (entries) (setq held entries)))
      (should (equal (mapcar (lambda (entry) (list (plist-get entry :kind) (plist-get entry :number)
                                                   (plist-get entry :heading) (plist-get entry :status)))
                             held)
                     '((item 1 nil open) (task nil "H-TODO" open))))
      (should (seq-every-p (lambda (entry) (drover-owners-same-p (plist-get entry :owner) other)) held))
      (drover-owners-held (list :headings '("H-TODO")) (lambda (entries) (setq held entries)))
      (should (equal (mapcar (lambda (entry) (plist-get entry :kind)) held) '(task)))
      (setq held 'unanswered)
      (drover-owners-held (list :headings '("H-NONE-SUCH")) (lambda (entries) (setq held entries)))
      (drover-test-wait-commands 10)
      (should-not held))))

;;;; Bots

(defun drover-owners-test-run (id agent &rest properties)
  "Return the fake session ID, of conversation conv-ID, running AGENT, with PROPERTIES."
  (apply #'drover-test-session id (append properties (list :engine 'fake :engine-id (concat "conv-" id)
                                                           :status 'working :agent agent :created 3.0))))

(defun drover-owners-test-switch (id agent)
  "Have the fake session ID run AGENT from now on, as switching its agent does."
  (setq drover-test-sessions
        (mapcar (lambda (session)
                  (if (equal (drover-session-id session) id)
                      (let ((copy (drover-copy-record session)))
                        (setf (drover-session-agent copy) agent)
                        copy)
                    session))
                drover-test-sessions))
  (drover-backend-changed 'fake)
  (drover-changed-now))

(defconst drover-owners-test-bot-item
  "[[agent-session:fake/conv-other][Session other]], a session of the bot pr-watch, owns item 1, “Fix the cache key” (open), of the list of [[agent-session:fake/conv-me][Session me]], as the session that took it"
  "How a refusal names item 1 of the list of me, which other, of the bot pr-watch, took.")

(ert-deftest drover-owners-test-bot ()
  "The sessions of one bot count as one owner: another run acts on what a run took; others are refused."
  (drover-owners-test-with (list (drover-owners-test-other :agent "pr-watch")
                                 (drover-owners-test-run "tuesday" "pr-watch")
                                 (drover-owners-test-run "triage" "triage")
                                 (drover-owners-test-run "plain" "build"))
    (drover-owners-test-take)
    (let ((drover-owners-bot-agents '("pr-watch" "triage")))
      ;; Another run of the bot prompts the run that took the item.
      (drover-owners-test-as "tuesday"
        (should (equal (alist-get 'outcome (drover-anvil-test-json (drover-anvil--tool-send "fake/other" "Go on")))
                       "sent")))
      ;; Another bot, and a session running no bot, are refused, the owner's bot named.
      (dolist (caller '("triage" "plain"))
        (drover-owners-test-as caller
          (should (drover-owners-test-refused-p
                   (drover-owners-test-refusal #'drover-anvil--tool-send "fake/other" "Go on")
                   "drover-session-send" drover-owners-test-bot-item))))
      (should (equal (mapcar #'cdr (seq-filter (lambda (call) (eq (car call) :submit)) drover-test-calls))
                     (list (list "other" (drover-owners-test-as "tuesday" (drover-anvil-test-signed "Go on"))))))
      ;; A run switched to another agent since owns its work alone, by the agent it runs now.
      (drover-owners-test-switch "other" "build")
      (drover-owners-test-as "tuesday"
        (should (drover-owners-test-refused-p
                 (drover-owners-test-refusal #'drover-anvil--tool-send "fake/other" "Go on")
                 "drover-session-send" drover-owners-test-item))))
    ;; An agent this host does not list as a bot owns as any session does.
    (drover-owners-test-switch "other" "pr-watch")
    (dolist (bots '(nil ("triage")))
      (let ((drover-owners-bot-agents bots))
        (drover-owners-test-as "tuesday"
          (should (drover-owners-test-refused-p
                   (drover-owners-test-refusal #'drover-anvil--tool-send "fake/other" "Go on")
                   "drover-session-send" drover-owners-test-item)))))))

(ert-deftest drover-owners-test-bot-task ()
  "A run of the bot whose earlier run serves a task first starts it; another bot is refused, the bot named."
  (drover-owners-test-with (list (drover-owners-test-run "monday" "pr-watch" :created 10.0)
                                 (drover-owners-test-run "tuesday" "pr-watch" :created 20.0)
                                 (drover-owners-test-run "triage" "triage" :created 30.0))
    (drover-task-note-session '(fake . "monday") "H-TODO")
    (let ((drover-owners-bot-agents '("pr-watch" "triage")))
      ;; The check passes, and the start meets what the heading leaves open.
      (drover-owners-test-as "tuesday"
        (should (string-match-p "neither a repository nor a folder"
                                (cadr (should-error (drover-anvil-task-test-start "H-TODO"))))))
      (drover-owners-test-as "triage"
        (should (drover-owners-test-refused-p
                 (cadr (should-error (drover-anvil-task-test-start "H-TODO")))
                 "drover-task-start"
                 "[[agent-session:fake/conv-monday][Session monday]], a session of the bot pr-watch, owns the task [[id:H-TODO][Fix the cache key]] (open), as the first session serving it")))
      ;; What this host tells its peers names the bot of its own session.
      (let ((held nil))
        (drover-owners-held (list :headings '("H-TODO")) (lambda (entries) (setq held entries)))
        (should (equal (mapcar (lambda (entry) (plist-get (plist-get entry :owner) :bot)) held) '("pr-watch")))))
    ;; Not listed as a bot, the earlier run owns the task alone.
    (drover-owners-test-as "tuesday"
      (should (drover-owners-test-refused-p
               (cadr (should-error (drover-anvil-task-test-start "H-TODO")))
               "drover-task-start"
               "[[agent-session:fake/conv-monday][Session monday]] owns the task [[id:H-TODO][Fix the cache key]] (open), as the first session serving it")))))

;;;; Starting a bot's session

(defconst drover-owners-test-bot-start
  "Refused: pr-watch is the agent of a bot, and only that bot's own runs start sessions of it"
  "How a refusal of a session started running pr-watch, a bot's agent, begins.")

(defun drover-owners-test-bot-refused-p (why tool &optional kept)
  "Return non-nil when WHY refuses TOOL a session running pr-watch, a bot's agent.
KEPT, for a fork running the agent of the session it forks."
  (equal why (format "%s%s.  Tell the user, or, if the user should let this call start it anyway, call %s again with override, saying why: the user is asked to allow it"
                     drover-owners-test-bot-start
                     (if kept ": a fork runs the agent of the session it forks, unless given another" "")
                     tool)))

(defun drover-owners-test-forking ()
  "Have the fake backend fork a session into the session fork-N, noted in `drover-test-calls'."
  (let ((count 0))
    (setf (alist-get 'fake drover--backends)
          (append (list :fork-hidden
                        (lambda (session then _else)
                          (push (list :fork-hidden (drover-session-id session)) drover-test-calls)
                          (let ((fork (drover-test-session (format "fork-%d" (cl-incf count)) :engine 'fake
                                                           :engine-id (format "conv-fork-%d" count))))
                            (setq drover-test-sessions (append drover-test-sessions (list fork)))
                            (drover-backend-changed 'fake)
                            (funcall then fork))))
                  (alist-get 'fake drover--backends)))))

(defun drover-owners-test-started (answer)
  "Return the outcome of ANSWER, a tool's answer, its job waited for."
  (alist-get 'outcome (drover-anvil-task-test-answer answer)))

(ert-deftest drover-owners-test-bot-start-create ()
  "A session running a bot's agent is started by that bot's own runs alone, or with an override."
  (drover-owners-test-with (list (drover-owners-test-run "tuesday" "pr-watch" :directory directory)
                                 (drover-owners-test-run "triage" "triage" :directory directory)
                                 (drover-owners-test-other))
    (let ((drover-owners-bot-agents '("pr-watch" "triage")))
      ;; A session running no bot, and a run of another bot, are refused: nothing starts.
      (dolist (caller '("me" "triage"))
        (drover-owners-test-as caller
          (should (drover-owners-test-bot-refused-p
                   (drover-owners-test-refusal #'drover-anvil--tool-create nil directory "Watch." nil nil "pr-watch")
                   "drover-session-create"))))
      (should-not (assq :create drover-test-calls))
      (should (drover-owners-test-logged "\tdrover-session-create\tcaller=fake/me\tsession=-\trefused\tRefused: pr-watch is the agent of a bot"))
      ;; Starting it on a task another session owns tells both.
      (drover-task-note-session '(fake . "other") "H-TODO")
      (should (equal (drover-owners-test-refusal #'drover-anvil--tool-create nil directory
                                                 "Take [[id:H-TODO][the cache key]] on." nil nil "pr-watch")
                     (concat drover-owners-test-bot-start ".  "
                             "Refused: another session owns this open work, and only its owner acts on it: "
                             "[[agent-session:fake/conv-other][Session other]] owns the task [[id:H-TODO][Fix the cache key]] (open), as the first session serving it.  "
                             "Tell the user which session owns it, or, if the user should let this call act on it anyway, call drover-session-create again with override, saying why: the user is asked to allow it")))
      ;; A run of the bot starts another, an override starts one, logged, and another agent starts.
      (drover-owners-test-as "tuesday"
        (should (equal (drover-owners-test-started (drover-anvil--tool-create nil directory "Watch." nil nil "pr-watch"))
                       "started")))
      (should (equal (drover-owners-test-started
                      (drover-anvil--tool-create nil directory "Watch." nil nil "pr-watch" nil nil nil "The user asked for a run now"))
                     "started"))
      (should (drover-owners-test-logged "\tdrover-session-create\tcaller=fake/me\tsession=-\toverride\tThe user asked for a run now\\'"))
      (should (equal (drover-owners-test-started (drover-anvil--tool-create nil directory "Look." nil nil "build"))
                     "started")))
    ;; Not listed as a bot, the agent starts as any.
    (should (equal (drover-owners-test-started (drover-anvil--tool-create nil directory "Watch." nil nil "pr-watch"))
                   "started"))
    (should (length= (seq-filter (lambda (call) (eq (car call) :create)) drover-test-calls) 4))))

(ert-deftest drover-owners-test-bot-start-task ()
  "The session of a task running a bot's agent is started by that bot's own runs alone, or with an override."
  (drover-owners-test-with (list (drover-owners-test-run "tuesday" "pr-watch"))
    (let ((drover-owners-bot-agents '("pr-watch")))
      (should (drover-owners-test-bot-refused-p
               (cadr (should-error (drover-anvil-task-test-start "H-STARTED" nil nil nil "pr-watch")))
               "drover-task-start"))
      (should (drover-owners-test-logged "\tdrover-task-start\tcaller=fake/me\tsession=-\trefused\tRefused: pr-watch is the agent of a bot"))
      ;; A run of the bot, an override and another agent pass, and meet what the heading leaves open.
      (dolist (call '(("tuesday" "pr-watch" nil) ("me" "pr-watch" "The user asked") ("me" "build" nil)))
        (drover-owners-test-as (car call)
          (should (string-match-p "neither a repository nor a folder"
                                  (cadr (should-error (drover-anvil-task-test-start "H-STARTED" nil nil nil
                                                                                    (nth 1 call) (nth 2 call)))))))))))

(ert-deftest drover-owners-test-bot-start-fork ()
  "A fork running a bot's agent, given or its original's, is made by that bot's own runs alone, or with an override."
  (drover-owners-test-with (list (drover-owners-test-run "monday" "pr-watch")
                                 (drover-owners-test-run "tuesday" "pr-watch")
                                 (drover-owners-test-run "plain" "build"))
    (drover-owners-test-forking)
    (let ((drover-owners-bot-agents '("pr-watch")))
      ;; A fork given the bot's agent, and a fork of a run of the bot, which keeps its agent, are refused.
      (should (drover-owners-test-bot-refused-p
               (cadr (should-error (drover-anvil-task-test-answer (drover-anvil--tool-fork "fake/plain" nil nil "pr-watch"))))
               "drover-session-fork"))
      (should (drover-owners-test-bot-refused-p
               (cadr (should-error (drover-anvil-task-test-answer (drover-anvil--tool-fork "fake/monday"))))
               "drover-session-fork" t))
      (should-not (assq :fork-hidden drover-test-calls))
      ;; Given another agent, a fork of a run is no bot's.
      (should (equal (drover-owners-test-started (drover-anvil--tool-fork "fake/monday" nil nil "build")) "forked"))
      ;; A run of the bot forks another run, and itself; an override forks, logged.
      (drover-owners-test-as "tuesday"
        (should (equal (drover-owners-test-started (drover-anvil--tool-fork "fake/monday")) "forked"))
        (should (equal (drover-owners-test-started (drover-anvil--tool-fork)) "forked")))
      (should (equal (drover-owners-test-started (drover-anvil--tool-fork "fake/monday" nil nil nil "The user wants a copy"))
                     "forked"))
      (should (drover-owners-test-logged "\tdrover-session-fork\tcaller=fake/me\tsession=fake/monday\toverride\tThe user wants a copy\\'"))
      (should (equal (mapcar #'cadr (seq-filter (lambda (call) (eq (car call) :fork-hidden)) (reverse drover-test-calls)))
                     '("monday" "monday" "tuesday" "monday"))))))

(ert-deftest drover-owners-test-bot-start-other-host ()
  "A session started on another host is checked against that host's bots; one that cannot tell refuses."
  (let ((there nil)
        (asked nil))
    (drover-owners-test-with (list (drover-owners-test-run "tuesday" "pr-watch"))
      (drover-anvil-test-with-peer there
        (cl-letf (((symbol-function 'drover-remote-start-later)
                   (lambda (name &rest _) (push name asked))))
          (let ((drover-owners-bot-agents '("pr-watch"))
                (drover-anvil-test-peer-bots '("pr-watch")))
            ;; Core's bot pr-watch: refused, even to a run of this host's pr-watch.
            (drover-owners-test-as "tuesday"
              (should (string-match-p "\\`Refused: pr-watch is the agent of a bot of [Cc]ore, and only that bot's own runs start sessions of it\\.  Tell the user"
                                      (drover-owners-test-refusal #'drover-anvil--tool-create nil "/work/" "Watch." nil nil
                                                                  "pr-watch" nil nil "core")))
              (should (string-match-p "\\`Refused: pr-watch is the agent of a bot of [Cc]ore"
                                      (cadr (should-error (drover-anvil-task-test-start "H-STARTED" nil nil "core" "pr-watch"))))))
            (should-not asked)
            ;; Core cannot tell its bots: refused, why told.
            (setq drover-anvil-test-peer-bots "it is not connected")
            (should (string-match-p "\\`Refused: only a bot's own runs start sessions of its agent, and [Cc]ore could not tell whether pr-watch is one of its bots: it is not connected\\.  Tell the user"
                                    (drover-owners-test-refusal #'drover-anvil--tool-create nil "/work/" "Watch." nil nil
                                                                "pr-watch" nil nil "core")))
            ;; Core lists no bots: it starts; nor is it asked for no agent.
            (setq drover-anvil-test-peer-bots nil)
            (drover-anvil--tool-create nil "/work/" "Watch." nil nil "pr-watch" nil nil "core")
            (setq drover-anvil-test-peer-bots "it is not connected")
            (drover-anvil--tool-create nil "/work/" "Watch." nil nil nil nil nil "core")
            (should (equal asked '("core" "core")))))
        ;; A task continuing in its place starts on the host of that place.
        (let ((attempts (list (list :host "core" :directory "c:/work/a/") (list :directory "/work/b/"))))
          (should (equal (drover-task-start-host (list :attempts (list (car attempts))) nil) "core"))
          (should-not (drover-task-start-host (list :attempts (cdr attempts)) '(:host "core")))
          (should (equal (drover-task-start-host nil '(:host "core")) "core"))
          (should (string-match-p "works in several places"
                                  (cadr (should-error (drover-task-start-host (list :attempts attempts) nil))))))))))

(provide 'drover-owners-test)
;;; drover-owners-test.el ends here
