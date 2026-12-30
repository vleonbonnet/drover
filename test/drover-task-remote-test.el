;;; drover-task-remote-test.el --- Tests of tasks of other hosts  -*- lexical-binding: t; -*-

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

;; A task of another host, started and finished by that host for this
;; one: a second batch Emacs over 127.0.0.1 (test/drover-remote-agent.el)
;; owns a repository made here, its worktrees and its sessions.

;;; Code:

(require 'drover-remote-test)
(require 'drover-task-test)

(defun drover-task-remote-test-ask (request &optional seconds)
  "Ask the agent REQUEST about a task; return (REPLY ERROR), waited for."
  (drover-task-test-call (lambda (callback)
                           (drover-remote-ask-task "agent" request
                                                   (lambda (reply error) (funcall callback (list reply error)))
                                                   (or seconds 60)))))

(defun drover-task-remote-test-start (slug)
  "Have the agent start the task of SLUG; return its reply, checked."
  (pcase-let ((`(,reply ,error)
               (drover-task-remote-test-ask (list :kind "start" :task (upcase slug) :title (concat "Task " slug)
                                                  :repo "test/repo" :mode "worktree" :slug slug :jira :false
                                                  :base "fresh" :carry :false :body "Do it."))))
    (should-not error)
    (should-not (plist-get reply :failure))
    reply))

(defmacro drover-task-remote-test-with-repo (&rest body)
  "Run BODY as `drover-task-test-with-repo' does, the agent stopped before the repository goes.
The agent works in the repository, and Windows removes no directory a
process still uses."
  (declare (indent 0) (debug t))
  `(drover-task-test-with-repo
     (unwind-protect (progn ,@body)
       (drover-remote-test-stop-agent))))

(ert-deftest drover-task-remote-test-start-and-finish ()
  "Another host starts a task in its repository, then finishes it, as this one asks."
  (drover-remote-test-with nil
    (drover-task-remote-test-with-repo
      (let ((process-environment (append (list "DROVER_AGENT_ACCESS=full" (concat "DROVER_AGENT_TASKS=" checkout))
                                         process-environment)))
        (drover-remote-test-connect (drover-remote-test-start-agent dir)))
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-granted (drover-remote--peer "agent")) 'full)))
      (let* ((reply (drover-task-remote-test-start "t1-fix"))
             (worktree (plist-get reply :worktree)))
        (should (equal worktree (expand-file-name "agent/worktrees/test-repo/t1-fix/" dir)))
        (should (equal (plist-get reply :branch) "t1-fix"))
        (should (equal (plist-get reply :base) (drover-task-test-git origin "rev-parse" "main")))
        (should (file-directory-p worktree))
        (should (equal (plist-get (drover-task-git-read-marker worktree) :id) "T1-FIX"))
        ;; Its session there, in no window, sent the task's prompt.
        (should (vectorp (plist-get reply :key)))
        (should (equal (car (car (drover-remote-test-calls "create"))) "create"))
        (should (equal (nth 1 (car (drover-remote-test-calls "create"))) worktree))
        (should (string-match-p "id:T1-FIX" (nth 2 (car (drover-remote-test-calls "prompt")))))
        ;; Finished there: merged in its checkout, cleaned up.
        (drover-task-test-commit worktree "fix.txt" "fixed\n" "Fix it")
        (pcase-let ((`(,finished ,error)
                     (drover-task-remote-test-ask (list :kind "finish" :task "T1-FIX" :title "Task t1-fix"
                                                        :repo "test/repo" :worktree worktree :directory worktree
                                                        :branch "t1-fix" :jira :false :pr :false :discard :false
                                                        ;; As the task's heading says: the repository says nothing.
                                                        :finish-method "merge"))))
          (should-not error)
          (should-not (plist-get finished :failure))
          (should (string-match-p "merged 1 commit into main" (plist-get finished :note)))
          (should (eq (plist-get finished :removed) t))
          (should-not (file-exists-p worktree))
          (should (equal (drover-task-test-git checkout "log" "-1" "--format=%s") "Merge t1-fix: Task t1-fix"))))
      ;; Uncommitted changes are told back, and lost only once this host says so.
      (let* ((reply (drover-task-remote-test-start "t2-draft"))
             (worktree (plist-get reply :worktree))
             (request (list :kind "finish" :task "T2-DRAFT" :title "Task t2-draft" :repo "test/repo"
                            :worktree worktree :directory worktree :branch "t2-draft"
                            :jira :false :pr :false :discard :false)))
        (drover-test-write (expand-file-name "draft.txt" worktree) "draft\n")
        (pcase-let ((`(,finished ,_) (drover-task-remote-test-ask request)))
          (should (equal (plist-get finished :dirty) "draft.txt"))
          (should (file-exists-p (expand-file-name "draft.txt" worktree))))
        (pcase-let ((`(,finished ,_) (drover-task-remote-test-ask (plist-put (copy-sequence request) :discard t))))
          (should-not (plist-get finished :failure))
          (should-not (file-exists-p worktree))
          (should (equal (drover-task-test-git checkout "show" "refs/drover/snapshots/t2-draft:draft.txt") "draft"))))
      ;; Never a worktree of another task, nor a directory of no repository it knows.
      (pcase-let ((`(,reply ,error)
                   (drover-task-remote-test-ask (list :kind "finish" :task "T9" :title "x" :repo "test/repo"
                                                      :worktree checkout :directory checkout :branch "main"
                                                      :jira :false :pr :false :discard t))))
        (should-not reply)
        (should (string-match-p "serves no task T9" error)))
      (pcase-let ((`(,reply ,error)
                   (drover-task-remote-test-ask (list :kind "start" :task "T3" :title "x" :repo "other/repo"
                                                      :mode "worktree" :slug "t3" :base "fresh"))))
        (should-not reply)
        (should (string-match-p "no repository other/repo" error))))))

(ert-deftest drover-task-remote-test-how ()
  "How its repository works on another host, the heading's word over it, is noted here, never asked.
While that host cannot read the instructions, it finishes no task whose
heading does not say how."
  (drover-remote-test-with nil
    (drover-task-remote-test-with-repo
      (drover-task-test-commit checkout "AGENTS.md" drover-task-test-agents "Agents")
      (with-environment-variables (("DROVER_AGENT_ACCESS" "full") ("DROVER_AGENT_TASKS" checkout))
        (drover-remote-test-connect (drover-remote-test-start-agent dir)))
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-granted (drover-remote--peer "agent")) 'full)))
      (drover-task-test-with-org
          "* TODO Task t8\n:PROPERTIES:\n:ID: T8\n:DROVER_REPO: test/repo\n:DROVER_FINISH: pr\n:DROVER_CHECKS: make test\n:END:\nDo it.\n"
        (let* ((marker (drover-task-org-marker "T8"))
               (how "How: finish pr (heading); setup none; checks make test (heading); AGENTS.md not read: the model could not be asked: no model in tests")
               (result (drover-task-test-call
                        (lambda (callback) (drover-task-start-quietly marker (list :host "agent") callback)))))
          (should-not (plist-get result :failure))
          (should (equal (plist-get result :note) how))
          (should (string-match-p (concat "- Note taken on .*\n +Worktree .* on agent\\.\n +" (regexp-quote how) "\\.$")
                                  (buffer-string)))
          (let ((worktree (plist-get result :directory)))
            (drover-task-test-commit worktree "fix.txt" "fixed\n" "Fix it")
            (pcase-let ((`(,reply ,error)
                         (drover-task-remote-test-ask
                          (list :kind "finish" :task "T8" :title "Task t8" :repo "test/repo" :worktree worktree
                                :directory worktree :branch (plist-get result :branch)
                                :jira :false :pr :false :discard :false))))
              (should-not reply)
              (should (string-match-p "AGENTS.md not read: .*give DROVER_FINISH on its heading" error)))
            (should (file-directory-p worktree))))))))

(ert-deftest drover-task-remote-test-access ()
  "A peer of act access starts tasks but finishes none; one of read access does neither."
  (drover-remote-test-with nil
    (drover-task-remote-test-with-repo
      (let ((process-environment (append (list "DROVER_AGENT_ACCESS=act" (concat "DROVER_AGENT_TASKS=" checkout))
                                         process-environment)))
        (drover-remote-test-connect (drover-remote-test-start-agent dir)))
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-granted (drover-remote--peer "agent")) 'act)))
      (let ((worktree (plist-get (drover-task-remote-test-start "t1") :worktree)))
        (pcase-let ((`(,reply ,error)
                     (drover-task-remote-test-ask (list :kind "finish" :task "T1" :title "x" :repo "test/repo"
                                                        :worktree worktree :directory worktree :branch "t1"
                                                        :jira :false :pr :false :discard t))))
          (should-not reply)
          (should (string-match-p "act access, which finishes no task" error))
          (should (file-directory-p worktree)))))))

(ert-deftest drover-task-remote-test-start-under-a-goal ()
  "Another host starts a task's session under a goal it runs, and another session in its place; a goal takes full access."
  (require 'drover-remote-goal)
  (drover-remote-test-with nil
    (drover-task-remote-test-with-repo
      (with-environment-variables (("DROVER_AGENT_ACCESS" "full") ("DROVER_AGENT_TASKS" checkout)
                                   ("DROVER_AGENT_LINKABLE" "1"))
        (drover-remote-test-connect (drover-remote-test-start-agent dir)))
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-granted (drover-remote--peer "agent")) 'full)))
      (let* ((goal (drover-remote-goal-wire-properties (list :commands '("test -f README") :sources '("given")
                                                             :baseline t :task "T4-GOAL")))
             (reply (pcase-let ((`(,reply ,error)
                                 (drover-task-remote-test-ask
                                  (list :kind "start" :task "T4-GOAL" :title "Task t4-goal" :repo "test/repo"
                                        :mode "worktree" :slug "t4-goal" :jira :false :base "fresh" :carry :false
                                        :body "Do it." :goal goal))))
                      (should-not error)
                      (should-not (plist-get reply :failure))
                      reply))
             (worktree (plist-get reply :worktree)))
        (should (stringp (plist-get reply :goal)))
        (should (vectorp (plist-get reply :key)))
        ;; Its first prompt tells the task, then the goal.
        (let ((prompt (nth 2 (car (drover-remote-test-calls "prompt")))))
          (should (string-match-p "id:T4-GOAL" prompt))
          (should (string-search "test -f README" prompt)))
        ;; The goal is the agent's, for this host's task, its baseline run there.
        (let ((there (seq-find (lambda (entry) (equal (aref entry 0) (plist-get reply :goal)))
                               (plist-get (drover-remote-test-command "goals") :goals))))
          (should there)
          (should (equal (aref there 3) "T4-GOAL"))
          (should (eq (aref there 4) :false))
          (should (member (aref there 1) '("setup" "waiting"))))
        ;; Another session in its place, under a goal too.
        (pcase-let ((`(,again ,error)
                     (drover-task-remote-test-ask (list :kind "session" :task "T4-GOAL" :title "Task t4-goal"
                                                        :repo "test/repo" :worktree worktree :in-place :false
                                                        :branch "t4-goal" :slug "t4-goal" :jira :false
                                                        :body "Again." :goal goal))))
          (should-not error)
          (should (stringp (plist-get again :goal)))
          (should (equal (nth 1 (car (drover-remote-test-calls "create"))) worktree)))
        ;; Never in the place of another task, nor without one.
        (pcase-let ((`(,reply ,error)
                     (drover-task-remote-test-ask (list :kind "session" :task "T9" :title "x" :repo "test/repo"
                                                        :worktree worktree :in-place :false))))
          (should-not reply)
          (should (string-match-p "serves no task T9" error)))
        (pcase-let ((`(,reply ,error)
                     (drover-task-remote-test-ask (list :kind "session" :task "T4-GOAL" :title "x" :repo "test/repo"
                                                        :worktree :false :in-place :false))))
          (should-not reply)
          (should (string-match-p "no place named" error)))))))

(ert-deftest drover-task-remote-test-goal-takes-full-access ()
  "A peer of act access starts a task's session, but none under a goal."
  (drover-remote-test-with nil
    (drover-task-remote-test-with-repo
      (with-environment-variables (("DROVER_AGENT_ACCESS" "act") ("DROVER_AGENT_TASKS" checkout))
        (drover-remote-test-connect (drover-remote-test-start-agent dir)))
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-granted (drover-remote--peer "agent")) 'act)))
      (pcase-let ((`(,reply ,error)
                   (drover-task-remote-test-ask (list :kind "start" :task "T5" :title "x" :repo "test/repo"
                                                      :mode "worktree" :slug "t5" :base "fresh"
                                                      :goal (list :commands ["true"])))))
        (should-not reply)
        (should (string-match-p "act access: a goal runs its checks here, which takes full" error))))))

(ert-deftest drover-task-remote-test-agent ()
  "Another host starts a task's session with the agent asked, and refuses one its harness does not offer."
  (drover-remote-test-with nil
    (drover-task-remote-test-with-repo
      (with-environment-variables (("DROVER_AGENT_ACCESS" "act") ("DROVER_AGENT_TASKS" checkout))
        (drover-remote-test-connect (drover-remote-test-start-agent dir)))
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-granted (drover-remote--peer "agent")) 'act)))
      (should (member "task-agent" (drover-remote--peer-caps (drover-remote--peer "agent"))))
      (cl-flet ((start (slug agent)
                  (drover-task-remote-test-ask (list :kind "start" :task (upcase slug) :title (concat "Task " slug)
                                                     :repo "test/repo" :mode "worktree" :slug slug :jira :false
                                                     :base "fresh" :carry :false :body "Do it." :agent agent)))
                (created ()
                  (mapcar (lambda (call) (list (nth 1 call) (nth 2 call))) (drover-remote-test-calls "create"))))
        ;; One its harness there does not offer: refused, those it offers named, nothing made.
        (pcase-let ((`(,reply ,error) (start "t1" "review")))
          (should-not reply)
          (should (string-match-p "\\`Fake offers no agent review in .*: it offers build, plan" error))
          (should-not (file-exists-p (expand-file-name "agent/worktrees/test-repo/t1/" dir)))
          (should-not (created)))
        ;; A name of no known shape.
        (pcase-let ((`(,reply ,error) (start "t1" (make-string 80 ?a))))
          (should-not reply)
          (should (string-match-p "no agent of a known shape" error)))
        ;; One it offers: its session runs it.
        (pcase-let* ((`(,reply ,error) (start "t1" "plan"))
                     (worktree (plist-get reply :worktree)))
          (should-not error)
          (should (file-directory-p worktree))
          (should (seq-find (lambda (call) (and (equal (car call) worktree) (string-prefix-p "fake plan " (cadr call))))
                            (created)))
          ;; Another session in its place, with its agent, or refused.
          (cl-flet ((session (agent)
                      (drover-task-remote-test-ask (list :kind "session" :task "T1" :title "Task t1" :repo "test/repo"
                                                         :worktree worktree :in-place :false :branch "t1"
                                                         :jira :false :slug "t1" :body "Do it." :agent agent))))
            (pcase-let ((`(,reply ,error) (session "review")))
              (should-not reply)
              (should (string-match-p "\\`Fake offers no agent review in .*: it offers build, plan" error)))
            (pcase-let ((`(,reply ,error) (session "build")))
              (should-not error)
              (should (vectorp (plist-get reply :key)))
              (should (seq-find (lambda (call) (and (equal (car call) worktree)
                                                    (string-prefix-p "fake build " (cadr call))))
                                (created))))))))))

(ert-deftest drover-task-remote-test-sweep ()
  "Another host lists its worktrees that may go, and removes one as this one asks, of full access.
Uncommitted changes are told back, and lost, kept in a snapshot, only
once this host says so; its list shows them with the others."
  (drover-remote-test-with nil
    (drover-task-remote-test-with-repo
      (let ((process-environment (append (list "DROVER_AGENT_ACCESS=full" (concat "DROVER_AGENT_TASKS=" checkout))
                                         process-environment)))
        (drover-remote-test-connect (drover-remote-test-start-agent dir)))
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-granted (drover-remote--peer "agent")) 'full)))
      (let* ((worktree (plist-get (drover-task-remote-test-start "t1-sweep") :worktree))
             (repos (pcase-let ((`(,reply ,error) (drover-task-remote-test-ask (list :kind "sweep"))))
                      (should-not error)
                      (drover-task--sweep-unwire (plist-get reply :repos))))
             ;; Named as Git names them, their links resolved: the
             ;; temporary directory of macOS is /private/var/... to it.
             (listed (seq-find (lambda (candidate) (drover-task-same-place-p (plist-get candidate :path) worktree))
                               (cdr (seq-find (lambda (repo) (drover-task-same-place-p (car repo) checkout)) repos))))
             (request (list :kind "sweep-remove" :checkout (car (seq-find (lambda (repo) (drover-task-same-place-p (car repo) checkout)) repos))
                            :worktree (plist-get listed :path) :discard :false :teardown-commands :false)))
        (should listed)
        (should (equal (plist-get listed :task) "T1-SWEEP"))
        (should (equal (plist-get listed :branch) "t1-sweep"))
        (drover-test-write (expand-file-name "draft.txt" worktree) "draft\n")
        (pcase-let ((`(,reply ,error) (drover-task-remote-test-ask request)))
          (should-not error)
          (should (equal (plist-get reply :dirty) "draft.txt"))
          (should (file-exists-p (expand-file-name "draft.txt" worktree))))
        ;; This host's list shows the agent's, and removes it there once agreed.
        (let ((asked nil))
          (cl-letf (((symbol-function 'display-buffer) #'ignore)
                    ((symbol-function 'yes-or-no-p) (lambda (prompt) (push prompt asked) t)))
            (drover-task-sweep)
            (with-current-buffer drover-task--sweep-buffer
              (unwind-protect
                  (progn
                    (drover-task-test-wait (lambda () (plist-get (alist-get "agent" drover-task--sweep-hosts nil nil #'equal)
                                                                 :found))
                                           60)
                    (goto-char (point-min))
                    (should (re-search-forward "^agent$" nil t))
                    (should (search-forward "t1-sweep" nil t))
                    (should (equal (car (get-text-property (point) 'drover-task-sweep)) "agent"))
                    (let ((inhibit-message t))
                      (drover-task-sweep-remove-at-point))
                    (drover-task-test-wait (lambda () (not (file-exists-p worktree))) 60)
                    (should-not (file-exists-p worktree))
                    ;; Asked first, then told its changes there, and asked again.
                    (should (length= asked 2))
                    (should (string-match-p "uncommitted changes on agent: draft.txt" (car asked))))
                (kill-buffer)))))
        (should (equal (drover-task-test-git checkout "show" "refs/drover/snapshots/t1-sweep:draft.txt") "draft")))
      ;; Never the main checkout.
      (pcase-let ((`(,reply ,_) (drover-task-remote-test-ask (list :kind "sweep-remove" :checkout checkout
                                                                   :worktree checkout :discard t))))
        (should (string-match-p "is no worktree of" (plist-get reply :failure))))
      (should (file-directory-p checkout)))))

(ert-deftest drover-task-remote-test-sweep-takes-full-access ()
  "A peer of act access has its worktrees swept by nobody else: asked, it refuses, and this host does not ask."
  (drover-remote-test-with nil
    (drover-task-remote-test-with-repo
      (let ((process-environment (append (list "DROVER_AGENT_ACCESS=act" (concat "DROVER_AGENT_TASKS=" checkout))
                                         process-environment)))
        (drover-remote-test-connect (drover-remote-test-start-agent dir)))
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-granted (drover-remote--peer "agent")) 'act)))
      (pcase-let ((`(,reply ,error) (drover-task-remote-test-ask (list :kind "sweep"))))
        (should-not reply)
        (should (string-match-p "act access: sweeping its worktrees takes full" error)))
      ;; Asked regardless, as an older viewer would: the owner refuses.
      (let ((answer nil))
        (drover-remote--request (drover-remote--peer "agent") (list :op "task" :kind "sweep")
                                (lambda (reply error) (setq answer (list reply error)))
                                (+ (float-time) 30) t)
        (drover-remote-test-wait (lambda () answer) 30)
        (should-not (car answer))
        (should (string-match-p "act access, which sweeps no worktree" (cadr answer)))))))

(defun drover-task-remote-test-fanout-answers ()
  "Return a `completing-read' choosing one attempt of the agent's fake harness, side by side.
Its own default model and agent, no goal."
  (let ((added nil))
    (lambda (prompt collection &optional _predicate _require _initial _history default &rest _)
      (cond
       ((string-match-p "\\`Attempts: " prompt) "Side by side: every attempt at once")
       ((string-match-p "\\`Side by side, " prompt) (if added "Start" (setq added "Add an attempt")))
       ((string-match-p "\\`Goal: " prompt) "No goal: the checks run as turns end")
       (default (if (consp default) (car default) default))
       (t (car (all-completions "" collection)))))))

(ert-deftest drover-task-remote-test-fanout ()
  "A task working on another host fans out there, as chosen here, where each attempt works written here.
That host makes the worktrees and starts the sessions, in no window;
what it may write on the heading is the place of the attempts it runs,
nothing else; a goal takes full access."
  (require 'drover-fanout)
  (require 'drover-remote-fanout)
  (drover-remote-test-with nil
    (drover-test-with-state
      (drover-task-remote-test-with-repo
        (with-environment-variables (("DROVER_AGENT_ACCESS" "act") ("DROVER_AGENT_TASKS" checkout))
          (drover-remote-test-connect (drover-remote-test-start-agent dir)))
        (should (drover-remote-test-wait (lambda () (member "fanout" (drover-remote--peer-caps (drover-remote--peer "agent"))))))
        (let* ((worktree (plist-get (drover-task-remote-test-start "t6-fan") :worktree))
               (second (expand-file-name "agent/worktrees/test-repo/t6-fan-2/" dir))
               (drover-fanout--table (drover-fanout--table-make))
               (drover-fanout-mode t))
          (drover-task-test-with-org
              (format "* TODO Task t6-fan\n:PROPERTIES:\n:ID: T6-FAN\n:DROVER_WORKTREE: %s\n:DROVER_BRANCH: t6-fan\n:DROVER_ATTEMPT_REPO: test/repo\n:DROVER_HOST: agent\n:END:\nDo it.\n"
                      worktree)
            (goto-char (point-min))
            (cl-letf (((symbol-function 'completing-read) (drover-task-remote-test-fanout-answers)))
              (drover-fanout))
            ;; Made there, written here: its place, and notes.
            (let ((marker (drover-task-org-marker "T6-FAN")))
              (should (drover-remote-test-wait (lambda () (org-entry-get marker "DROVER_WORKTREE_2")) 60))
              (should (equal (org-entry-get marker "DROVER_HOST_2") "agent"))
              (should (equal (org-entry-get marker "DROVER_BRANCH_2") "t6-fan-2"))
              (should (equal (file-name-as-directory (expand-file-name (org-entry-get marker "DROVER_WORKTREE_2")))
                             second))
              (should (string-match-p "Fan-out, side by side: attempt 1 .*, attempt 2 Fake" (buffer-string)))
              (should (string-match-p "Attempt 2 (Fake · its default model): Worktree" (buffer-string))))
            (should (file-directory-p second))
            (should (drover-remote-test-wait
                     (lambda () (seq-find (lambda (call) (equal (file-name-as-directory (nth 1 call)) second))
                                          (drover-remote-test-calls "create")))
                     30))
            ;; Nothing it does not run: another host's name, a property of no place, a task of none of its attempts.
            (let ((warned nil))
              (cl-letf (((symbol-function 'drover-warn)
                         (lambda (format-string &rest args) (push (apply #'format format-string args) warned))))
                (drover-task-remote-write "agent" 'read (list :task "T6-FAN" :props [["DROVER_HOST_3" "elsewhere"]]
                                                              :note "Moved"))
                (drover-task-remote-write "agent" 'read (list :task "T6-FAN" :props [["DROVER_GOAL_CHECKS" "rm -rf /"]]
                                                              :note :false))
                (drover-task-remote-write "other" 'read (list :task "T6-FAN" :props [] :note "Hello")))
              (should (length= warned 3))
              (should (string-match-p "may not write on the heading of task T6-FAN" (car warned)))
              (should-not (org-entry-get (drover-task-org-marker "T6-FAN") "DROVER_HOST_3"))
              (should-not (string-search "Moved" (buffer-string))))
            ;; Keeping one removes worktrees there, which act access does not.
            (should (string-match-p "act access, which does not keep a fan-out"
                                    (cadr (should-error (drover-remote-fanout--wait "agent" "T6-FAN" "keep"
                                                                                    (list :n 2 :discard :false))
                                                        :type 'user-error)))))
          ;; Not twice there; a goal takes full access.
          (pcase-let ((`(,reply ,error)
                       (drover-task-remote-test-ask
                        (list :kind "fanout" :task "T6-FAN" :title "Task t6-fan" :repo "test/repo" :worktree worktree
                              :branch "t6-fan" :mode "parallel" :first 3 :goal :false :body "Do it."
                              :choices (vector (list :b "fake" :e "fake" :l "Fake" :m :false :mn :false
                                                     :v :false :a :false))))))
            (should-not reply)
            (should (string-match-p "fanned out here already" error)))
          (pcase-let ((`(,reply ,error)
                       (drover-task-remote-test-ask (list :kind "fanout" :task "T6-FAN" :goal t))))
            (should-not reply)
            (should (string-match-p "act access: a goal runs its checks here, which takes full" error))))))))

(ert-deftest drover-task-remote-test-fanout-fresh-compare-keep ()
  "A task not started yet fans out on another host chosen here, and is compared, added to and kept from here.
That host makes its first worktree as a task's, draws the comparison,
which this host shows, shows how two attempts differ, takes more
attempts, and keeps one, the others going, telling the heading here."
  (require 'drover-fanout)
  (require 'drover-remote-fanout)
  (drover-remote-test-with nil
    (drover-test-with-state
      (drover-task-remote-test-with-repo
        (with-environment-variables (("DROVER_AGENT_ACCESS" "full") ("DROVER_AGENT_TASKS" checkout))
          (drover-remote-test-connect (drover-remote-test-start-agent dir)))
        (should (drover-remote-test-wait (lambda () (member "fanout" (drover-remote--peer-caps (drover-remote--peer "agent"))))))
        (should (drover-remote-test-wait (lambda () (drover-prompt--host-targets "agent"))))
        (let ((drover-fanout--table (drover-fanout--table-make))
              (drover-fanout-mode t)
              (adds 0))
          (drover-task-test-with-org
              "* TODO Task t7 fresh\n:PROPERTIES:\n:ID: T7-FRESH\n:DROVER_REPO: test/repo\n:END:\nDo it.\n"
            (goto-char (point-min))
            ;; C-u &: asked its host, then two attempts side by side, of that host's harness.
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (prompt collection &optional _predicate _require _initial _history default &rest _)
                         (cond
                          ((string-match-p "\\`Host: " prompt)
                           (seq-find (lambda (label) (not (string-search "this host" label)))
                                     (all-completions "" collection)))
                          ((string-match-p "\\`Attempts: " prompt) "Side by side: every attempt at once")
                          ((string-match-p "\\`Side by side, " prompt)
                           (if (< adds 2) (progn (cl-incf adds) "Add an attempt") "Start"))
                          ((string-match-p "\\`Goal: " prompt) "No goal: the checks run as turns end")
                          (default (if (consp default) (car default) default))
                          (t (car (all-completions "" collection))))))
                      ((symbol-function 'y-or-n-p) #'ignore))
              (drover-fanout '(4)))
            (let ((marker (drover-task-org-marker "T7-FRESH")))
              (should (drover-remote-test-wait (lambda () (org-entry-get marker "DROVER_WORKTREE_2")) 60))
              (should (equal (org-entry-get marker "DROVER_HOST") "agent"))
              (should (equal (org-entry-get marker "DROVER_HOST_2") "agent"))
              (should (string-match-p "Fan-out, side by side: attempt 1 Fake.*, attempt 2 Fake.*\n +How: finish none, the repository does not say"
                                      (buffer-string)))
              ;; Once, not with each worktree.
              (should (= (how-many "How: finish" (point-min) (point-max)) 1)))
            ;; & compares them, as that host draws them.
            (let ((buffer (save-window-excursion
                            (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
                              (drover-fanout))
                            (drover-remote-fanout--buffer "agent" "T7-FRESH"))))
              (unwind-protect
                  (with-current-buffer buffer
                    (should (derived-mode-p 'drover-remote-attempts-mode))
                    (should (drover-remote-test-wait (lambda () (string-search "#2 " (buffer-string))) 60))
                    (should (string-search "Attempts at Task t7 fresh" (buffer-string)))
                    (goto-char (point-min))
                    (search-forward "#2 ")
                    (should (eql (drover-attempts--number-at-point) 2))
                    (should (drover-remote-test-wait #'drover-remote-fanout--session-at-point 30))
                    (should (equal (drover-session-host (drover-remote-fanout--session-at-point)) "agent"))
                    ;; How #1 differs from #2: both as made, from one base.
                    (cl-letf (((symbol-function 'completing-read)
                               (lambda (_prompt collection &rest _) (car (all-completions "" collection))))
                              ((symbol-function 'display-buffer) #'ignore))
                      (drover-remote-fanout-diff))
                    (should (drover-remote-test-wait (lambda () (get-buffer "*drover attempts diff: Task t7 fresh #2→#1 on agent*")) 30))
                    (with-current-buffer "*drover attempts diff: Task t7 fresh #2→#1 on agent*"
                      (should (string-search "# No difference." (buffer-string)))
                      (kill-buffer))
                    ;; Two more join, the attempts chosen last, chosen here.
                    (setq adds 2)
                    (cl-letf (((symbol-function 'completing-read)
                               (lambda (prompt collection &optional _predicate _require _initial _history default &rest _)
                                 (cond
                                  ((string-match-p "\\`Side by side, " prompt)
                                   (if (< adds 2) (progn (cl-incf adds) "Add an attempt") "Start"))
                                  (default (if (consp default) (car default) default))
                                  (t (car (all-completions "" collection)))))))
                      (drover-remote-fanout-add-here))
                    (should (drover-remote-test-wait
                             (lambda () (org-entry-get (drover-task-org-marker "T7-FRESH") "DROVER_WORKTREE_3"))
                             60))
                    ;; #2 kept: the others go there, the heading tells it here.
                    (drover-remote-fanout-refresh)
                    (should (drover-remote-test-wait (lambda () (string-search "#3 " (buffer-string))) 60))
                    (goto-char (point-min))
                    (search-forward "#2 ")
                    (let ((first (expand-file-name (org-entry-get (drover-task-org-marker "T7-FRESH") "DROVER_WORKTREE")))
                          (second (org-entry-get (drover-task-org-marker "T7-FRESH") "DROVER_WORKTREE_2")))
                      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                                ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                        (drover-remote-fanout-keep))
                      ;; As the others go there, that host tells it, and the comparison asks anew.
                      (let ((told nil))
                        (let ((tell (lambda (host task) (push (list host task) told))))
                          (advice-add 'drover-remote-fanout-changed :before tell)
                          (unwind-protect
                              (should (drover-remote-test-wait (lambda () (member '("agent" "T7-FRESH") told)) 60))
                            (advice-remove 'drover-remote-fanout-changed tell))))
                      (let ((marker (drover-task-org-marker "T7-FRESH")))
                        (should (drover-remote-test-wait
                                 (lambda () (with-current-buffer (marker-buffer marker)
                                              (string-match-p "Kept attempt 2" (buffer-string))))
                                 90))
                        (should (equal (org-entry-get marker "DROVER_WORKTREE") second))
                        (should-not (org-entry-get marker "DROVER_WORKTREE_2"))
                        (should-not (org-entry-get marker "DROVER_WORKTREE_3"))
                        (should-not (file-directory-p first)))))
                (kill-buffer buffer)))))))))

;;;; Headings, wherever they are held

(defmacro drover-task-remote-test-writing (&rest body)
  "Run BODY as a host fanning out tasks of its peers, writing on their headings.
In `drover-remote-test-with', with a state and ID locations of its own,
empty: this host holds no heading but those BODY visits.  No write is
kept at first; `asked' holds the requests about headings asked of
peers, (PEER . OP) each, newest first."
  (declare (indent 0) (debug t))
  `(drover-remote-test-with nil
     (drover-test-with-state
       (let ((drover-remote-writes--writes 'unread)
             (drover-remote-writes--sending nil)
             (drover-remote-writes--retries nil)
             (org-id-locations (make-hash-table :test #'equal))
             (org-id-files nil)
             (org-id-locations-file (expand-file-name "id-locations" dir))
             (org-agenda-files nil)
             (asked nil))
         (let ((record (lambda (peer message &rest _)
                         (when (member (plist-get message :op) '("heading" "task-write"))
                           (push (cons (drover-remote--peer-name peer) (plist-get message :op)) asked)))))
           (advice-add 'drover-remote--request :before record)
           (unwind-protect
               (progn ,@body)
             (advice-remove 'drover-remote--request record)))))))

(defun drover-task-remote-test-heading (id &optional host)
  "Return the Org heading of the task ID, its first attempt on HOST if given."
  (format "* TODO Task %s\n:PROPERTIES:\n:ID: %s\n%s:END:\n" id id
          (if host (format ":DROVER_WORKTREE: /w/1\n:DROVER_HOST: %s\n" host) "")))

(defun drover-task-remote-test-write (task peer &optional note)
  "Write where attempt 2 of TASK works, and NOTE, as a fan-out of it this host runs for PEER.
NOTE is \"Attempt 2 of TASK\" by default.  Return what
`drover-fanout--write' returns."
  (require 'drover-fanout)
  (drover-fanout--write (list :task task :peer peer :title (concat "Task " task))
                        (list (cons "DROVER_WORKTREE_2" "/w/2") (cons "DROVER_HOST_2" drover-host))
                        (or note (format "Attempt 2 of %s" task))))

(defun drover-task-remote-test-holds-p (file text)
  "Return non-nil when FILE, of a peer, holds TEXT and attempt 2's worktree."
  (let ((content (with-temp-buffer (insert-file-contents file) (buffer-string))))
    (and (string-search text content)
         (string-match-p "^[ \t]*:DROVER_WORKTREE_2:[ \t]+/w/2$" content))))

(defun drover-task-remote-test-delivered-p (file task text)
  "Return non-nil once FILE, of a peer, holds TEXT, and no write of TASK waits."
  (and (not (drover-remote-writes--next task))
       (not (member task drover-remote-writes--sending))
       (drover-task-remote-test-holds-p file text)))

(ert-deftest drover-task-remote-test-write-for-another ()
  "A peer writes on a heading here the attempts it runs for another host only with act or full access.
Only the properties of the attempts it runs, as for the hosts it was
asked by; without :for, as an older drover writes, as before."
  (drover-task-test-with-org (drover-task-remote-test-heading "T9")
    (let ((write (list :task "T9" :for "phone" :note "Attempt 2"
                       :props [["DROVER_WORKTREE_2" "/w/2"] ["DROVER_HOST_2" "core"]]))
          (warned nil))
      (cl-letf (((symbol-function 'drover-warn) (lambda (&rest args) (push (apply #'format args) warned))))
        (should (string-match-p "runs none of its attempts, and has read access here"
                                (drover-task-remote-write "core" 'read write)))
        (should (drover-task-remote-write "core" 'act (plist-put (copy-sequence write) :for :false)))
        (should (string-match-p "no attempt of its"
                                (drover-task-remote-write "core" 'act (plist-put (copy-sequence write) :props
                                                                                 [["DROVER_HOST_2" "reaver"]]))))
        (should-not (org-entry-get (drover-task-org-marker "T9") "DROVER_WORKTREE_2"))
        (should (length= warned 3))
        (should-not (drover-task-remote-write "core" 'act write))
        (should-not (drover-task-remote-write "reaver" 'full (list :task "T9" :for "phone" :props [] :note "Hi"))))
      (should (equal (org-entry-get (drover-task-org-marker "T9") "DROVER_WORKTREE_2") "/w/2"))
      (should (string-search "Attempt 2" (buffer-string)))
      (should (string-search "Hi" (buffer-string))))))

(ert-deftest drover-task-remote-test-headings-here-or-asker ()
  "A fan-out run for a peer writes on its task's heading here when this host holds it, else on the peer that asked.
That peer, telling the capability \"headings\", is asked whether it
holds the heading first; a heading held nowhere waits."
  (require 'drover-remote-writes)
  (drover-task-remote-test-writing
    (with-environment-variables (("DROVER_AGENT_HEADINGS" "1"))
      (drover-remote-test-connect (drover-remote-test-start-agent dir)))
    (should (drover-remote-test-wait (lambda () (member "headings" (drover-remote--peer-caps (drover-remote--peer "agent"))))))
    (let ((file (plist-get (drover-remote-test-command
                            "org" :name "tasks.org"
                            :text (concat (drover-task-remote-test-heading "T-ASK" "viewer")
                                          (drover-task-remote-test-heading "T-HERE")))
                           :file)))
      ;; Held here too: written here, nothing asked.
      (drover-task-test-with-org (drover-task-remote-test-heading "T-HERE")
        (should (drover-task-remote-test-write "T-HERE" "agent"))
        (should (equal (org-entry-get (drover-task-org-marker "T-HERE") "DROVER_WORKTREE_2") "/w/2"))
        (should (string-search "Attempt 2 of T-HERE" (buffer-string))))
      (should-not asked)
      (should-not (drover-remote-writes--next "T-HERE"))
      ;; Held by the peer that asked: asked, then written there.
      (drover-task-remote-test-write "T-ASK" "agent")
      (should (drover-remote-test-wait
                 (lambda () (drover-task-remote-test-delivered-p file "T-ASK" "Attempt 2 of T-ASK")) 30))
      (should (equal (reverse asked) '(("agent" . "heading") ("agent" . "task-write"))))
      (should-not (drover-remote-writes--next "T-ASK"))
      (should-not (drover-task-remote-test-holds-p file "Attempt 2 of T-HERE"))
      ;; Held nowhere: asked, and kept.
      (setq asked nil)
      (drover-task-remote-test-write "T-NONE" "agent")
      (should (drover-remote-test-wait (lambda () (and asked (not (member "T-NONE" drover-remote-writes--sending))))
                                       30))
      (should (equal asked '(("agent" . "heading"))))
      (should (drover-remote-writes--next "T-NONE")))))

(ert-deftest drover-task-remote-test-headings-third-peer ()
  "The heading of a task fanned out for a phone's app is written by the Emacs holding it, once that connects.
The app, a viewer telling no \"headings\", is never asked.  The Emacs
holding the heading owns no sessions: it registers no backend, loads
no list, is not subscribed to, and takes the writes of a peer of act
access for another host."
  (require 'drover-remote-writes)
  (drover-task-remote-test-writing
    (with-environment-variables (("DROVER_AGENT_CAPS" "viewer,actions,task,fanout"))
      (drover-remote-test-connect (drover-remote-test-start-agent dir)))
    (should (drover-remote-test-wait (lambda () (drover-remote--viewer-p (drover-remote--peer "agent")))))
    ;; No holder connected: kept.
    (drover-task-remote-test-write "T-PHONE" "agent")
    (should-not asked)
    (should (drover-remote-writes--next "T-PHONE"))
    ;; The phone's Emacs holds it, the file in its ID locations, not visited.
    (let* ((home (file-name-as-directory (expand-file-name "holder" dir)))
           (file (expand-file-name "tasks.org" home)))
      (drover-test-write file (drover-task-remote-test-heading "T-PHONE"))
      (drover-test-write (expand-file-name "id-locations" home) (prin1-to-string (list (list file "T-PHONE"))))
      (let ((registration (with-environment-variables (("DROVER_AGENT_BARE" "1") ("DROVER_AGENT_HEADINGS" "1")
                                                       ("DROVER_AGENT_ACCESS" "act"))
                            (drover-remote-test-start-another dir "holder"))))
        (setopt drover-remote-peers (append drover-remote-peers `(("holder" :dial t :local ,registration))))
        (drover-remote-reconfigure))
      (should (drover-remote-test-wait
                 (lambda () (drover-task-remote-test-delivered-p file "T-PHONE" "Attempt 2 of T-PHONE")) 30))
      (should-not (drover-remote-writes--next "T-PHONE"))
      (should (equal (reverse asked) '(("holder" . "heading") ("holder" . "task-write"))))
      ;; Connected, it takes the next at once.
      (setq asked nil)
      (drover-task-remote-test-write "T-PHONE" "agent" "Attempt 2 failed")
      (should (drover-remote-test-wait
                 (lambda () (drover-task-remote-test-delivered-p file "T-PHONE" "Attempt 2 failed")) 30))
      (should (equal (reverse asked) '(("holder" . "heading") ("holder" . "task-write"))))
      ;; Owning no sessions: told, not subscribed to, nothing of a desktop loaded.
      (let ((holder (drover-remote--peer "holder")))
        (should (member "viewer" (drover-remote--peer-caps holder)))
        (should (seq-some (lambda (event) (string-match-p "a viewer, owning no sessions" (nth 2 event)))
                          (drover-remote--peer-history holder)))
        (should-not (drover-remote--peer-epoch holder)))
      (let ((drover-remote-test-agent-name "holder"))
        (dolist (feature '("drover-list" "drover-notify" "drover-fanout"))
          (should-not (eq (plist-get (drover-remote-test-command "feature" :name feature) :loaded) t)))))))

(provide 'drover-task-remote-test)
;;; drover-task-remote-test.el ends here
