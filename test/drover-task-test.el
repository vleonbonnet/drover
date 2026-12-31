;;; drover-task-test.el --- Tests of tasks: headings, worktrees, colours  -*- lexical-binding: t; -*-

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

;; Tasks over repositories made here, a bare repository their origin,
;; and Org files written here, never the user's: worktrees made from a
;; fresh origin, the ignored files `.worktreeinclude' names, setups
;; succeeding and failing, locks, each way of finishing (a local merge,
;; a merge pushed to the bare origin, a pull request through a stub of
;; gh), conflicts, snapshots and dirty worktrees, branches deleted once
;; merged; headings found by ID and ORIG_ID, their projects, what drover
;; writes on them and what it leaves alone; the palette of projects; the
;; list grouping and filtering by task and project.

;;; Code:

(require 'drover-test-helpers)
(require 'org-id)
(require 'drover-task)
(require 'drover-list)

(defvar drover-opencode-database)

;; Never the user's ID locations: neither read, nor written as this Emacs ends.
(setopt org-id-locations-file (drover-test-temporary-file "drover-task-test-ids"))
(setq org-id-locations (make-hash-table :test #'equal))
(remove-hook 'kill-emacs-hook #'org-id-locations-save)

;;;; Helpers

(defun drover-task-test-wait (predicate &optional seconds)
  "Run timers and processes until PREDICATE returns non-nil, SECONDS at most."
  (let ((deadline (+ (float-time) (or seconds 30)))
        value)
    (while (and (not (setq value (funcall predicate))) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    value))

(defun drover-task-test-call (function &rest arguments)
  "Call FUNCTION with ARGUMENTS and a callback; return what the callback got."
  (let ((box (list 'pending)))
    (apply function (append arguments (list (lambda (value) (setcar box value)))))
    (drover-task-test-wait (lambda () (not (eq (car box) 'pending))) 60)
    (should-not (eq (car box) 'pending))
    (car box)))

(defun drover-task-test-git (directory &rest arguments)
  "Run Git with ARGUMENTS in DIRECTORY; return its output, trimmed, or fail."
  (with-temp-buffer
    (let ((default-directory (file-name-as-directory directory)))
      (unless (zerop (apply #'call-process "git" nil t nil arguments))
        (error "git %s: %s" (string-join arguments " ") (buffer-string)))
      (string-trim (buffer-string)))))

(defun drover-task-test-git-ok-p (directory &rest arguments)
  "Return non-nil when Git with ARGUMENTS succeeds in DIRECTORY."
  (let ((default-directory (file-name-as-directory directory)))
    (zerop (apply #'call-process "git" nil nil nil arguments))))

(defun drover-task-test-commit (directory file content message)
  "Write CONTENT to FILE in DIRECTORY and commit it with MESSAGE."
  (unless (and directory (file-directory-p directory))
    (error "Test repository directory is missing"))
  (drover-test-write (expand-file-name file directory) content)
  (drover-task-test-git directory "add" "--" file)
  (drover-task-test-git directory "commit" "-q" "-m" message))

(defmacro drover-task-test-with-repo (&rest body)
  "Run BODY with a repository: `origin', bare, and `checkout', its clone.
`root' is the temporary directory holding them, deleted after;
`drover-task-repositories' names the checkout \"test/repo\", whose
worktrees go under root's worktrees/.  Git's identity and defaults are
the test's own, not the user's: its home and current directory are root."
  (declare (indent 0) (debug t))
  `(let* ((root (file-name-as-directory (file-truename (make-temp-file "drover-task-test" t))))
          (default-directory root)
          (origin (expand-file-name "origin.git/" root))
          (checkout (expand-file-name "repo/" root))
          (process-environment (append (list (concat "HOME=" root) "GIT_CONFIG_NOSYSTEM=1"
                                             "GIT_AUTHOR_NAME=Test" "GIT_AUTHOR_EMAIL=test@example.com"
                                             "GIT_COMMITTER_NAME=Test" "GIT_COMMITTER_EMAIL=test@example.com")
                                       process-environment))
          (drover-host "test")
          (drover-task-path-aliases nil)
          (drover-task-worktree-root (expand-file-name "worktrees/" root))
          (drover-task-repositories `(("test/repo" :checkout ,checkout)))
          (drover-task--noted (make-hash-table :test #'equal))
          (drover-task--infos (make-hash-table :test #'equal))
          (org-id-locations (make-hash-table :test #'equal))
          (org-id-files nil))
     (unwind-protect
         (progn
           (drover-task-test-git root "init" "-q" "--bare" "-b" "main" origin)
           (drover-task-test-git root "clone" "-q" origin checkout)
           (drover-task-test-git checkout "config" "pull.rebase" "true")
           (drover-task-test-commit checkout "README" "hello\n" "First")
           (drover-task-test-git checkout "push" "-q" "origin" "main")
           (drover-task-test-git checkout "remote" "set-head" "origin" "main")
           ,@body)
       (drover-test-wait-commands 10)
       (delete-directory root t))))

(defun drover-task-test-plan (checkout &rest more)
  "Return a plan of a task in a worktree of CHECKOUT, with MORE over it."
  (append more
          (list :id "TASK-1" :title "Fix the login" :jira "TASK-1" :slug "TASK-1-fix-the-login"
                :kind 'worktree :repo "test/repo" :entry (drover-task-repository "test/repo")
                :checkout checkout :target "main" :branch-prefix "" :base-choice 'fresh :hidden t)))

(defun drover-task-test-prepare (plan)
  "Make the place of PLAN, waited for; return (PLAN . WHY)."
  (drover-task-test-call #'drover-task-prepare plan))

(defun drover-task-test-worktree (checkout path)
  "Return the entry of `git worktree list' of CHECKOUT for PATH, as a plist."
  (seq-find (lambda (worktree) (drover-task-same-file-p (plist-get worktree :path) path))
            (drover-task-git-parse-worktrees
             (drover-task-test-git checkout "worktree" "list" "--porcelain"))))

;;;; Names and paths

(ert-deftest drover-task-test-fixture-isolated ()
  "Failed setup cannot make later fixture writes land in the user's checkout."
  (drover-task-test-with-repo
    (should (equal default-directory root))
    (should-error (drover-task-test-commit nil "leaked" "data" "Leak"))
    (should-not (file-exists-p (expand-file-name "leaked" root)))))

(ert-deftest drover-task-test-slug ()
  "A task's name: its Jira key, then the words of its title, cut between words."
  (should (equal (drover-task-slug "Fix the login redirect, again!" "RNDSEC-12")
                 "RNDSEC-12-fix-the-login-redirect-again"))
  (let ((drover-task-slug-length 20))
    (should (equal (drover-task-slug "Fix the login redirect, again!" "RNDSEC-12")
                   "RNDSEC-12-fix-the-login"))
    (should (equal (drover-task-slug "RNDSEC-12 Onboard Kondukto" "RNDSEC-12") "RNDSEC-12-onboard-kondukto"))
    (should (equal (drover-task-slug "Être à l'heure") "etre-a-l-heure"))
    (should (equal (drover-task-slug "Supercalifragilisticexpialidocious and more") "supercalifragilistic"))
    (should (equal (drover-task-slug "!!!") "task"))))

(ert-deftest drover-task-test-parse-worktrees-prunable ()
  "A worktree Git lists prunable is, unless Git for Windows misread MSYS2's path.
MSYS2's Git writes the worktrees it adds as /c/..., which Git for
Windows reads as a directory under the drive's root."
  (let ((root (file-name-as-directory (file-truename (make-temp-file "drover-task-prunable" t)))))
    (cl-flet ((listing (&rest paths)
                (mapconcat (lambda (path)
                             (concat "worktree " (directory-file-name path) "\nHEAD 0123abcd\nbranch refs/heads/x\n"
                                     "prunable gitdir file points to non-existent location\n"))
                           paths "\n"))
              (msys (directory)
                (if (string-match "\\`\\([a-zA-Z]\\):/" directory)
                    (concat "/" (downcase (match-string 1 directory)) "/" (substring directory (match-end 0)))
                  directory)))
      (unwind-protect
          (let ((live (expand-file-name "live/" root))
                (gone (expand-file-name "gone/" root)))
            (make-directory live t)
            (write-region "gitdir: elsewhere\n" nil (expand-file-name ".git" live) nil 'silent)
            ;; Spelled as this host spells it, Git's verdict holds.
            (should (seq-every-p (lambda (worktree) (plist-get worktree :prunable))
                                 (drover-task-git-parse-worktrees (listing live gone))))
            (when (eq system-type 'windows-nt)
              (pcase-let ((`(,kept ,pruned) (drover-task-git-parse-worktrees (listing (msys live) (msys gone)))))
                (should (drover-task-same-file-p (plist-get kept :path) live))
                (should (equal (plist-get kept :branch) "x"))
                (should-not (plist-get kept :prunable))
                (should (drover-task-same-file-p (plist-get pruned :path) gone))
                (should (plist-get pruned :prunable)))))
        (delete-directory root t)))))

(ert-deftest drover-task-test-canonical ()
  "One directory, however spelt: aliases, MSYS's /c/, a drive's letter."
  (let ((drover-task-path-aliases '(("/Users/val/Documents/" . "/Users/val/local/"))))
    (should (equal (drover-task-canonical "/Users/val/Documents/source/repo/")
                   (expand-file-name "/Users/val/local/source/repo/")))
    (should (drover-task-same-file-p "/Users/val/Documents/source/repo" "/Users/val/local/source/repo/"))
    (should-not (drover-task-same-file-p "/Users/val/Documents/x" "/Users/val/local/y")))
  (let ((system-type 'windows-nt))
    (should (equal (drover-task--native-name "/c/Users/val/repo/") "c:/Users/val/repo/"))
    (should (equal (drover-task--native-name "/C") "c:/"))
    (should (equal (drover-task--native-name "C:/Users/val/repo/") "c:/Users/val/repo/"))
    (should (equal (drover-task--native-name "c:/Users/val/repo/") "c:/Users/val/repo/")))
  (let ((system-type 'darwin))
    (should (equal (drover-task--native-name "/c/Users/") "/c/Users/"))))

(ert-deftest drover-task-test-same-place-through-a-link ()
  "A directory named through a link is the place Git names by its real path.
As macOS's temporary directory, /var/... to drover, /private/var/... to
Git: told apart by name, one place with the link resolved."
  (let* ((root (file-name-as-directory (file-truename (make-temp-file "drover-task-link" t))))
         (real (expand-file-name "real/" root))
         (link (expand-file-name "link" root)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "work" real) t)
          (skip-unless (ignore-errors (make-symbolic-link (directory-file-name real) link) t))
          (should-not (drover-task-same-file-p (expand-file-name "link/work/" root) (expand-file-name "work/" real)))
          (should (drover-task-same-place-p (expand-file-name "link/work/" root) (expand-file-name "work/" real)))
          (should (equal (drover-task-real-name (expand-file-name "link/work/" root)) (expand-file-name "work/" real)))
          ;; Missing, it keeps its name.
          (should (equal (drover-task-real-name (expand-file-name "link/gone/" root))
                         (expand-file-name "link/gone/" root)))
          (should-not (drover-task-same-place-p (expand-file-name "link/work/" root) (expand-file-name "link/gone/" root))))
      (delete-directory root t))))

(ert-deftest drover-task-test-repository-names ()
  "A repository's name from its remote: OWNER/NAME on a forge, its base name else."
  (should (equal (drover-task-git-repository-name "git@github.com:10gen/secateur.git") "10gen/secateur"))
  (should (equal (drover-task-git-repository-name "https://github.com/vleonbonnet/drover") "vleonbonnet/drover"))
  (should (equal (drover-task-git-repository-name "/Volumes/Interceptor/Tech/configuration/emacs") "emacs")))

;;;; Worktrees

(ert-deftest drover-task-test-git-reads-without-a-lock ()
  "Git reading the status of a repository holds no lock, which it would leave once killed.
A named pipe as its excludes file stops it where it would hold one."
  (skip-unless (and (not (eq system-type 'windows-nt)) (executable-find "mkfifo")))
  (drover-task-test-with-repo
    (let* ((pipe (expand-file-name "excludes" root))
           (trace (expand-file-name "trace" root))
           (drover-command-shell nil)
           (id nil))
      (call-process "mkfifo" nil nil nil pipe)
      (drover-task-test-git checkout "config" "core.excludesFile" pipe)
      (unwind-protect
          (progn
            (with-environment-variables (("GIT_TRACE2_EVENT" trace))
              (setq id (drover-task-git checkout '("status" "--porcelain=v1") #'ignore)))
            (should (drover-task-test-wait
                     (lambda ()
                       (and (file-exists-p trace)
                            (with-temp-buffer
                              (insert-file-contents trace)
                              (search-forward "\"category\":\"status\",\"label\":\"index\"" nil t))))))
            (should (drover-command-live-p id))
            (should-not (file-exists-p (expand-file-name ".git/index.lock" checkout))))
        (drover-command-cancel id)))))

(ert-deftest drover-task-test-worktree-from-fresh-origin ()
  "A worktree is made from origin's default branch fetched, on a named branch, locked, marked."
  (drover-task-test-with-repo
    ;; Origin moves on after the checkout was cloned: the task starts from there.
    (let ((other (expand-file-name "other/" root)))
      (drover-task-test-git root "clone" "-q" origin other)
      (drover-task-test-commit other "NEWS" "news\n" "Second")
      (drover-task-test-git other "push" "-q" "origin" "main"))
    (let* ((fresh (drover-task-test-git origin "rev-parse" "main"))
           (made nil)
           (outcome (drover-task-test-call (lambda (plan callback)
                                             (drover-task-prepare plan callback (lambda (plan) (setq made plan))))
                                           (drover-task-test-plan checkout)))
           (plan (car outcome))
           (worktree (plist-get plan :worktree)))
      (should-not (cdr outcome))
      (should made)
      (should (equal (plist-get plan :base) fresh))
      (should (equal (plist-get plan :base-ref) "origin/main"))
      (should (equal (plist-get plan :branch) "TASK-1-fix-the-login"))
      (should (equal worktree (expand-file-name "worktrees/test-repo/TASK-1-fix-the-login/" root)))
      (should (file-exists-p (expand-file-name "NEWS" worktree)))
      (should (equal (drover-task-test-git worktree "rev-parse" "--abbrev-ref" "HEAD") "TASK-1-fix-the-login"))
      (let ((entry (drover-task-test-worktree checkout worktree)))
        (should (string-match-p "\\`drover: task TASK-1 Fix the login" (plist-get entry :locked))))
      (should (equal (drover-task-git-read-marker worktree) '(:id "TASK-1" :setup ok)))
      ;; A second task of the same name gets another.
      (let ((second (car (drover-task-test-prepare (drover-task-test-plan checkout)))))
        (should (equal (plist-get second :branch) "TASK-1-fix-the-login-2"))))))

(ert-deftest drover-task-test-worktree-from-head-without-origin ()
  "Origin out of reach: the task starts from HEAD, and says so."
  (drover-task-test-with-repo
    (drover-task-test-git checkout "remote" "set-url" "origin" (expand-file-name "nowhere.git" root))
    (drover-task-test-commit checkout "LOCAL" "local\n" "Local")
    (let* ((plan (car (drover-task-test-prepare (drover-task-test-plan checkout)))))
      (should (equal (plist-get plan :base-ref) "HEAD"))
      (should (equal (plist-get plan :base) (drover-task-test-git checkout "rev-parse" "HEAD")))
      (should (string-match-p "based on HEAD" (plist-get plan :base-note))))))

(ert-deftest drover-task-test-worktree-sibling-and-prefix ()
  "A repository's worktrees beside its checkout, its branches prefixed."
  (drover-task-test-with-repo
    (let* ((drover-task-repositories `(("test/repo" :checkout ,checkout :branch-prefix "val.leon/")))
           (plan (car (drover-task-test-prepare
                       (drover-task-test-plan checkout :branch-prefix "val.leon/" :slug "topic"
                                              :placement 'sibling)))))
      (should (equal (plist-get plan :worktree) (expand-file-name "repo-topic/" root)))
      (should (equal (plist-get plan :branch) "val.leon/topic")))))

(ert-deftest drover-task-test-carry-changes ()
  "The checkout's uncommitted changes carried into the worktree, the checkout left as it was."
  (drover-task-test-with-repo
    (drover-test-write (expand-file-name "README" checkout) "changed\n")
    (let ((plan (car (drover-task-test-prepare (drover-task-test-plan checkout :carry t)))))
      (should (equal (with-temp-buffer (insert-file-contents (expand-file-name "README" (plist-get plan :worktree)))
                                       (buffer-string))
                     "changed\n"))
      (should (equal (with-temp-buffer (insert-file-contents (expand-file-name "README" checkout)) (buffer-string))
                     "changed\n")))))

(ert-deftest drover-task-test-worktreeinclude ()
  "Only the files `.worktreeinclude' names that Git ignores are copied, nothing overwritten."
  (drover-task-test-with-repo
    (drover-task-test-commit checkout ".gitignore" ".env\nsecret.txt\nnode_modules/\n" "Ignore")
    (drover-task-test-commit checkout ".worktreeinclude" ".env\nconfig.local\nnode_modules/\n" "Include")
    (drover-task-test-git checkout "push" "-q" "origin" "main")
    (drover-test-write (expand-file-name ".env" checkout) "TOKEN=1\n")
    (drover-test-write (expand-file-name "secret.txt" checkout) "secret\n")
    ;; Named, but not ignored: never copied, it could be committed.
    (drover-test-write (expand-file-name "config.local" checkout) "local\n")
    (drover-test-write (expand-file-name "node_modules/a/index.js" checkout) "module\n")
    (let* ((plan (car (drover-task-test-prepare (drover-task-test-plan checkout))))
           (worktree (plist-get plan :worktree)))
      (should (file-exists-p (expand-file-name ".env" worktree)))
      (should (file-exists-p (expand-file-name "node_modules/a/index.js" worktree)))
      (should-not (file-exists-p (expand-file-name "secret.txt" worktree)))
      (should-not (file-exists-p (expand-file-name "config.local" worktree)))
      (should (equal (drover-task-test-git worktree "status" "--porcelain") "")))))

(ert-deftest drover-task-test-setup ()
  "The setup runs in the worktree before any session; a failure says so and starts none."
  (drover-task-test-with-repo
    (let* ((plan (car (drover-task-test-prepare
                       (drover-task-test-plan checkout :setup '("echo \"$DROVER_TASK\" > setup-ran" "echo done")))))
           (worktree (plist-get plan :worktree)))
      (should (equal (with-temp-buffer (insert-file-contents (expand-file-name "setup-ran" worktree))
                                       (buffer-string))
                     "TASK-1\n"))
      (should (eq (plist-get (drover-task-git-read-marker worktree) :setup) 'ok))
      (should (string-match-p "Setup done" (with-current-buffer (plist-get plan :buffer) (buffer-string)))))
    (let* ((outcome (drover-task-test-prepare (drover-task-test-plan checkout :slug "failing"
                                                                     :setup '("echo before" "exit 3" "echo never"))))
           (worktree (plist-get (car outcome) :worktree)))
      (should (string-match-p "\\`setup: exit 3 failed (exit 3)" (cdr outcome)))
      (should (plist-get (car outcome) :made))
      (should (file-directory-p worktree))
      (should (eq (plist-get (drover-task-git-read-marker worktree) :setup) 'failed))
      (should-not (string-match-p "never" (with-current-buffer (plist-get (car outcome) :buffer) (buffer-string)))))))

(ert-deftest drover-task-test-session-started-after-setup ()
  "A session starts in the worktree once made, its first prompt linking the heading."
  (drover-test-with-backend nil
    (drover-task-test-with-repo
      (let* ((drover-task-harness '(:backend fake :engine fake))
             (plan (car (drover-task-test-prepare (drover-task-test-plan checkout))))
             (session (drover-task-test-call #'drover-task-start-session plan t)))
        (should (drover-session-p session))
        (should (equal (drover-session-directory session) (plist-get plan :worktree)))
        (pcase-let ((`(:create ,directory fake ,options) (car (last drover-test-calls))))
          (should (equal directory (plist-get plan :worktree)))
          (should (equal (plist-get options :title) "Fix the login")))
        (let ((sent (seq-find (lambda (call) (eq (car call) :send)) drover-test-calls)))
          (should (equal (drover-task-prompt-id (nth 2 sent)) "TASK-1")))
        ;; Serving the task, by what it was started for and by its worktree.
        (should (equal (drover-task-id-of session) "TASK-1"))
        (remhash (drover-session-key session) drover-task--noted)
        (drover-task--changed)
        (should (equal (drover-task-id-of session) "TASK-1"))))))

;;;; Finishing

(defun drover-task-test-finish (plan &rest more)
  "Finish PLAN, with MORE over it, waited for; return the outcome."
  (drover-task-test-call #'drover-task-finish-plan
                         (append more (list :cleanup t :exists t) plan)
                         t))

(ert-deftest drover-task-test-finish-merge ()
  "Merged into the checkout's target, then the worktree and branch gone, a snapshot kept."
  (drover-task-test-with-repo
    (let* ((plan (car (drover-task-test-prepare (drover-task-test-plan checkout))))
           (worktree (plist-get plan :worktree))
           (branch (plist-get plan :branch)))
      (drover-task-test-commit worktree "fix.txt" "fixed\n" "Fix it")
      (let ((tip (drover-task-test-git worktree "rev-parse" "HEAD"))
            (outcome (drover-task-test-finish plan :method 'merge)))
        (should-not (plist-get outcome :failure))
        (should (plist-get outcome :removed))
        (should (string-match-p "merged 1 commit into main" (plist-get outcome :note)))
        (should (equal (drover-task-test-git checkout "log" "-1" "--format=%s")
                       "Merge TASK-1-fix-the-login: Fix the login (TASK-1)"))
        (should (file-exists-p (expand-file-name "fix.txt" checkout)))
        (should-not (file-exists-p worktree))
        (should-not (drover-task-test-git-ok-p checkout "rev-parse" "--verify" "--quiet" (concat "refs/heads/" branch)))
        (should (equal (drover-task-test-git checkout "rev-parse" (concat "refs/drover/snapshots/" branch)) tip))))))

(ert-deftest drover-task-test-finish-merge-push ()
  "Merged, checked and pushed to origin; checks failing push nothing."
  (drover-task-test-with-repo
    (let* ((plan (car (drover-task-test-prepare (drover-task-test-plan checkout :checks '("test -f fix.txt"))))))
      (drover-task-test-commit (plist-get plan :worktree) "fix.txt" "fixed\n" "Fix it")
      (let ((outcome (drover-task-test-finish plan :method 'merge-push)))
        (should-not (plist-get outcome :failure))
        (should (string-match-p "pushed" (plist-get outcome :note)))
        (should (equal (drover-task-test-git origin "rev-parse" "main")
                       (drover-task-test-git checkout "rev-parse" "main")))))
    (let* ((before (drover-task-test-git origin "rev-parse" "main"))
           (plan (car (drover-task-test-prepare (drover-task-test-plan checkout :slug "second"
                                                                       :checks '("test -f nothing-here"))))))
      (drover-task-test-commit (plist-get plan :worktree) "more.txt" "more\n" "More")
      (let ((outcome (drover-task-test-finish plan :method 'merge-push)))
        (should (string-match-p "checks failed, not pushed" (plist-get outcome :failure)))
        (should (equal (drover-task-test-git origin "rev-parse" "main") before))
        ;; Kept: the user fixes it.
        (should (file-directory-p (plist-get plan :worktree)))))))

(ert-deftest drover-task-test-finish-conflicts ()
  "A branch conflicting with its target is found before anything changes."
  (drover-task-test-with-repo
    (let* ((plan (car (drover-task-test-prepare (drover-task-test-plan checkout))))
           (worktree (plist-get plan :worktree)))
      (drover-task-test-commit worktree "README" "theirs\n" "Theirs")
      (drover-task-test-commit checkout "README" "ours\n" "Ours")
      (let ((head (drover-task-test-git checkout "rev-parse" "HEAD"))
            (outcome (drover-task-test-finish plan :method 'merge)))
        (should (string-match-p "conflicts with main in README" (plist-get outcome :failure)))
        (should (equal (drover-task-test-git checkout "rev-parse" "HEAD") head))
        (should (file-directory-p worktree))))))

(ert-deftest drover-task-test-finish-dirty-snapshot ()
  "Uncommitted changes the user agreed to lose are kept in the snapshot, the worktree removed."
  (drover-task-test-with-repo
    (let* ((plan (car (drover-task-test-prepare (drover-task-test-plan checkout))))
           (worktree (plist-get plan :worktree))
           (branch (plist-get plan :branch)))
      (drover-task-test-commit worktree "started.txt" "started\n" "Started")
      (drover-test-write (expand-file-name "draft.txt" worktree) "draft\n")
      (drover-test-write (expand-file-name "README" worktree) "edited\n")
      (let ((outcome (drover-task-test-finish plan :method nil :dirty '("README" "draft.txt"))))
        (should-not (plist-get outcome :failure))
        (should-not (file-exists-p worktree))
        (let ((ref (concat "refs/drover/snapshots/" branch)))
          (should (equal (drover-task-test-git checkout "show" (concat ref ":draft.txt")) "draft"))
          (should (equal (drover-task-test-git checkout "show" (concat ref ":README")) "edited")))
        ;; Not merged: the branch stays.
        (should (string-match-p (format "branch %s kept" branch) (plist-get outcome :note)))
        (should (drover-task-test-git-ok-p checkout "rev-parse" "--verify" "--quiet" (concat "refs/heads/" branch)))))))

(ert-deftest drover-task-test-finish-refuses-dirty-unconfirmed ()
  "Without the user's word, a dirty worktree is not removed: git refuses, nothing is lost."
  (drover-task-test-with-repo
    (let* ((plan (car (drover-task-test-prepare (drover-task-test-plan checkout))))
           (worktree (plist-get plan :worktree)))
      (drover-test-write (expand-file-name "draft.txt" worktree) "draft\n")
      (let ((outcome (drover-task-test-finish plan :method nil)))
        (should (string-match-p "git worktree remove failed" (plist-get outcome :failure)))
        (should (file-exists-p (expand-file-name "draft.txt" worktree)))))))

(defun drover-task-test-gh (root script)
  "Write a stub of gh in ROOT running SCRIPT, a shell script; return its name."
  (drover-test-program (expand-file-name "bin/gh" root) script))

(ert-deftest drover-task-test-finish-pull-request ()
  "Pushed and a pull request opened; cleaned up only once merged, a squashed branch deleted."
  (drover-task-test-with-repo
    (let* ((log (expand-file-name "gh.log" root))
           (drover-task-gh-program
            (drover-task-test-gh root (format "echo \"$@\" >> %s\necho https://github.com/test/repo/pull/7\n"
                                              (shell-quote-argument log))))
           (plan (car (drover-task-test-prepare (drover-task-test-plan checkout :body "The details."))))
           (worktree (plist-get plan :worktree))
           (branch (plist-get plan :branch)))
      (drover-task-test-commit worktree "fix.txt" "fixed\n" "Fix it")
      (let ((outcome (drover-task-test-call #'drover-task-finish-plan
                                            (append (list :method 'pr :cleanup nil :exists t) plan) t)))
        (should (equal (plist-get outcome :pr) "https://github.com/test/repo/pull/7"))
        (should (equal (drover-task-test-git origin "rev-parse" branch) (drover-task-test-git worktree "rev-parse" "HEAD")))
        (should (string-match-p "pr create --base main --head TASK-1-fix-the-login --title Fix the login (TASK-1) --body The details."
                                (with-temp-buffer (insert-file-contents log) (buffer-string))))
        (should (file-directory-p worktree)))
      ;; Squash-merged, its remote branch deleted: Git does not know, the pull request does.
      (drover-task-test-git checkout "push" "-q" "origin" "--delete" branch)
      (drover-task-test-git checkout "branch" "--unset-upstream" branch)
      (let* ((tip (drover-task-test-git worktree "rev-parse" "HEAD"))
             (outcome (drover-task-test-finish (append (list :pr "https://github.com/test/repo/pull/7") plan)
                                               :method 'pr :pr-state (list :state "MERGED" :head tip))))
        (should-not (plist-get outcome :failure))
        (should-not (file-exists-p worktree))
        (should-not (drover-task-test-git-ok-p checkout "rev-parse" "--verify" "--quiet" (concat "refs/heads/" branch)))))))

;;;; Org headings

(defmacro drover-task-test-with-org (content &rest body)
  "Run BODY in the buffer of `file', a fresh Org file of CONTENT Org knows.
See `drover-test-with-org-file'."
  (declare (indent 1) (debug t))
  `(let ((drover-task-org--replaced (make-hash-table :test #'equal))
         (org-log-into-drawer t)
         (org-todo-keywords '((sequence "TODO(t!)" "STARTED(s!)" "|" "DONE(d!)" "CANCELED(c!)"))))
     (drover-test-with-org-file ,content ,@body)))

(defconst drover-task-test-ejira
  "#+TITLE: Tracker
* Epic
:PROPERTIES:
:ID:       RNDSEC-1
:TYPE:     ejira-epic
:END:
** TODO [#1] Onboard the scanner
:PROPERTIES:
:ID:       RNDSEC-42
:ORIG_ID:  0B1E5E9C-0000-4000-8000-000000000042
:TYPE:     ejira-task
:Status:   To Do
:LocalHash: abc
:END:
The description, pushed to Jira.
- a checklist item
*** Comments
**** A comment
:PROPERTIES:
:TYPE:     ejira-comment
:END:
Said once.
"
  "An Org file of tasks as ejira writes them.")

(ert-deftest drover-task-test-heading-by-id-and-orig-id ()
  "A heading is found by its ID and by the ID ejira replaced, never by reading every file."
  (drover-task-test-with-org drover-task-test-ejira
    (cl-letf (((symbol-function 'org-id-update-id-locations)
               (lambda (&rest _) (error "Every file read"))))
      ;; Org knows nothing of an ORIG_ID: drover does once it read the heading.
      (should-not (drover-task-org-marker "0B1E5E9C-0000-4000-8000-000000000042"))
      (let ((info (drover-task-org-read (drover-task-org-marker "RNDSEC-42"))))
        (should (equal (plist-get info :jira) "RNDSEC-42"))
        (should (plist-get info :ejira))
        (should (equal (plist-get info :category) "work"))
        (should (equal (plist-get info :orig-id) "0B1E5E9C-0000-4000-8000-000000000042")))
      (dolist (id '("RNDSEC-42" "0B1E5E9C-0000-4000-8000-000000000042"))
        (let ((marker (drover-task-org-marker id)))
          (should marker)
          (should (equal (org-with-point-at marker (org-get-heading t t t t)) "Onboard the scanner"))))
      (should-not (drover-task-org-marker "NOWHERE-1"))
      ;; Its file not visited, it is visited, but where only buffers count.
      (kill-buffer (find-buffer-visiting file))
      (should-not (drover-task-org-marker "RNDSEC-42" t))
      (should (drover-task-org-marker "RNDSEC-42")))))

(ert-deftest drover-task-test-heading-lookup-reads-once ()
  "A buffer is read once for all the IDs looked for in it, found or not, until it changes."
  (drover-task-test-with-org drover-task-test-ejira
    (with-current-buffer (find-buffer-visiting file)
      (let ((reads 0)
            (search (symbol-function 're-search-forward)))
        (cl-letf (((symbol-function 're-search-forward)
                   (lambda (regexp &rest arguments)
                     (when (string-match-p "ID" regexp)
                       (cl-incf reads))
                     (apply search regexp arguments))))
          (dotimes (n 20)
            (should-not (drover-task-org--position (format "NOWHERE-%d" n))))
          (should (drover-task-org--position "RNDSEC-42"))
          ;; One look for each property line, and one that finds no more.
          (should (<= reads 4)))))))

(ert-deftest drover-task-test-heading-position-as-org ()
  "A heading is found where `org-find-property' finds it, as its buffer changes."
  (drover-task-test-with-org
      (concat drover-task-test-ejira
              "* Not in a drawer\n:ID: LOOSE\n"
              "#+begin_example\n:ID: RNDSEC-9\n#+end_example\n"
              "* Later, in one\n:PROPERTIES:\n:ID:   LOOSE  \n:END:\n"
              "* Twice\n:PROPERTIES:\n:id: rndsec-42\n:END:\n"
              "* Replaced\n:PROPERTIES:\n:ORIG_ID: SWAP\n:END:\n"
              "* Current\n:PROPERTIES:\n:ID: SWAP\n:END:\n")
    (with-current-buffer (find-buffer-visiting file)
      (cl-flet ((check ()
                  (dolist (id '("RNDSEC-1" "RNDSEC-42" "rndsec-42" "0b1e5e9c-0000-4000-8000-000000000042"
                                "LOOSE" "RNDSEC-9" "SWAP" "NEW" "NOWHERE"))
                    (should (equal (list id (drover-task-org--position id))
                                   (list id (org-with-wide-buffer
                                             (or (org-find-property "ID" id)
                                                 (org-find-property "ORIG_ID" id)))))))))
        (check)
        (should (drover-task-org--position "LOOSE"))
        (should-not (drover-task-org--position "RNDSEC-9"))
        (goto-char (point-min))
        (insert "* New\n:PROPERTIES:\n:ID: NEW\n:END:\n")
        (check)
        (should (eql (drover-task-org--position "NEW") (point-min)))
        ;; Narrowed elsewhere, it is found all the same.
        (narrow-to-region (point) (point-max))
        (check)
        (widen)
        (delete-region (point-min) (point))
        (check)
        (should-not (drover-task-org--position "NEW"))
        (set-buffer-modified-p nil)))))

(ert-deftest drover-task-test-heading-found-by-ripgrep ()
  "A heading of a file of the agenda the ID locations do not hold is found by ripgrep."
  (skip-unless (executable-find "rg"))
  (let* ((directory (file-name-as-directory (make-temp-file "drover-task-org" t)))
         (file (expand-file-name "other.org" directory))
         (org-id-track-globally t)
         (org-id-locations-file (expand-file-name "id-locations" directory))
         (drover-task-org--replaced (make-hash-table :test #'equal))
         (org-id-locations (make-hash-table :test #'equal))
         (org-id-files nil)
         (org-agenda-files (list file)))
    (unwind-protect
        (progn
          (drover-test-write file drover-task-test-ejira)
          (let ((old "0B1E5E9C-0000-4000-8000-000000000042"))
            (should-not (drover-task-org-marker old))
            (let ((marker (drover-task-test-call #'drover-task-org-find old)))
              (should marker)
              (should (equal (org-with-point-at marker (org-entry-get nil "ID")) "RNDSEC-42")))
            ;; Found once, it is found at once, by either ID.
            (should (drover-task-org-marker old))
            (should (drover-task-org-marker "RNDSEC-42"))
            ;; A command waits for what is not found at once.
            (clrhash org-id-locations)
            (should (drover-task-org-marker-wait "RNDSEC-1"))
            (should-not (drover-task-org-marker-wait "NOWHERE-1"))))
      (when-let* ((buffer (find-buffer-visiting file))) (kill-buffer buffer))
      (delete-directory directory t))))

;;;; The heading point refers to

(defun drover-task-test-heading-id (task)
  "Return the ID of the heading TASK, a task point refers to, names."
  (org-entry-get (drover-task-org-heading-marker task) "ID"))

(ert-deftest drover-task-test-at-point-in-org ()
  "In Org, point refers to the heading a link at point names, else to the one it is under."
  (drover-task-test-with-org "Before\n* TODO [#1] Fix the scanner [1/2] :tag:\n:PROPERTIES:\n:ID: fix\n:END:\nSee [[id:other][the other task]], [[*Other  task]], [[#other-c]] and [[https://example.com][a page]].\n* DONE Other task\n:PROPERTIES:\n:ID: other\n:CUSTOM_ID: other-c\n:END:\n"
    (cl-flet ((at (text)
                (goto-char (point-min))
                (search-forward text)
                (drover-task-org-at-point)))
      (goto-char (point-min))
      (should-not (drover-task-org-at-point))
      ;; In Org, the commands take the heading, and tell there is none.
      (should (drover-task-org-here-p))
      (should-error (drover-task-org-heading-marker) :type 'user-error)
      (let ((task (at "See")))
        (should (eq (plist-get task :source) 'heading))
        (should (equal (plist-get task :title) "Fix the scanner [1/2]"))
        (should (equal (drover-task-test-heading-id task) "fix")))
      (let ((task (at "the other")))
        (should (eq (plist-get task :source) 'link))
        (should (equal (plist-get task :id) "other"))
        (should (equal (plist-get task :title) "the other task"))
        (should (equal (drover-task-test-heading-id task) "other")))
      ;; Searches of this buffer's headings, by title and by CUSTOM_ID.
      (let ((task (at "[[*Oth")))
        (should (equal (plist-get task :title) "Other  task"))
        (should (equal (drover-task-test-heading-id task) "other")))
      (should (equal (drover-task-test-heading-id (at "#other")) "other"))
      ;; A link to no heading leaves the heading point is under.
      (should (equal (plist-get (at "a pa") :source) 'heading))
      ;; A heading searched for and not found is told.
      (goto-char (point-max))
      (insert "* Last\n[[*Nowhere]]\n")
      (should-error (drover-task-org-heading-marker (at "Nowh")) :type 'user-error)
      (set-buffer-modified-p nil))))

(ert-deftest drover-task-test-at-point-outside-org ()
  "Outside Org, point refers to the heading a link at point names, wrapped on lines too."
  (drover-task-test-with-org "* Fix the scanner\n:PROPERTIES:\n:ID: fix\n:END:\n** TODO Child [50%]\n:PROPERTIES:\n:ID: kid-id\n:CUSTOM_ID: kid\n:END:\n"
    (with-temp-buffer
      (setq default-directory directory)
      (insert "Plan:\n- [[id:fix][Fix the\n  scanner]] first\n- then [[file:work.org::*child]]\n"
              "- [[./work.org::#kid]] also\n- id:fix plain\n- <id:kid-id> angle\n- [[*Child]] internal\n"
              "- [[https://example.com]]\n- [[file:missing.org::*Child]]\nnothing\n")
      (cl-flet ((at (text)
                  (goto-char (point-min))
                  (search-forward text)
                  (drover-task-org-at-point)))
        (let ((task (at "scan")))
          (should (equal (plist-get task :id) "fix"))
          (should (equal (plist-get task :title) "Fix the scanner")))
        (let ((task (at "chil")))
          (should (equal (plist-get task :file) file))
          (should (equal (plist-get task :title) "child"))
          (should (equal (drover-task-test-heading-id task) "kid-id")))
        (should (equal (drover-task-test-heading-id (at "#ki")) "kid-id"))
        (should (equal (plist-get (at "id:f") :id) "fix"))
        (should (equal (plist-get (at "<id:k") :id) "kid-id"))
        ;; A search of a buffer's own headings means nothing outside Org.
        (should-not (at "[[*Chi"))
        (should-not (at "example"))
        (should-error (drover-task-org-heading-marker (at "missing")) :type 'user-error)
        (should-not (at "nothing"))
        (should-not (drover-task-org-here-p))
        (should-error (drover-task-org-heading-marker) :type 'user-error)))))

(ert-deftest drover-task-test-at-point-in-agenda ()
  "In the agenda, point refers to the entry of its line, whatever links the line shows."
  (require 'org-agenda)
  (drover-task-test-with-org "* TODO Check the roof\n:PROPERTIES:\n:ID: roof\n:END:\n* Other\n:PROPERTIES:\n:ID: other\n:END:\n"
    (let ((heading (copy-marker (point-min))))
      (with-temp-buffer
        (org-agenda-mode)
        (let ((inhibit-read-only t))
          (insert "Daily agenda\n"
                  (propertize "  work: TODO Check the roof, see [[id:other][Other]]\n" 'org-hd-marker heading)))
        (goto-char (point-min))
        (should-not (drover-task-org-at-point))
        (should (drover-task-org-here-p))
        (should-error (drover-task-org-heading-marker) :type 'user-error)
        (forward-line 1)
        (search-forward "Oth")
        (let ((task (drover-task-org-at-point)))
          (should (eq (plist-get task :source) 'agenda))
          (should (equal (plist-get task :title) "Check the roof"))
          (should (equal (drover-task-test-heading-id task) "roof")))
        (should (equal (org-entry-get (drover-task-org-heading-marker) "ID") "roof"))))))

(ert-deftest drover-task-test-commands-on-a-link ()
  "On a link to a heading, the task commands act on its task, over the session at point."
  (drover-test-with-state
    (drover-test-with-backend (list (drover-test-session "a" :engine 'opencode :engine-id "ses_a"))
      (let ((drover-task--links nil)
            (drover-task--noted (make-hash-table :test #'equal)))
        (drover-task-test-with-org "* TODO Fix the scanner\n:PROPERTIES:\n:ID: fix\n:END:\n"
          (let ((session (car (drover-sessions))))
            (with-temp-buffer
              (setq-local drover-session-at-point-function (lambda () session))
              (insert "Next: [[id:fix][Fix the scanner]].\nNo link here.\n")
              (goto-char (point-min))
              (search-forward "Fix the")
              (should (drover-task-org-here-p))
              (should (equal (org-entry-get (car (drover-task--finish-context)) "ID") "fix"))
              (should (equal (catch 'planned
                               (cl-letf (((symbol-function 'drover-task--plan-for)
                                          (lambda (marker _ask) (throw 'planned (org-entry-get marker "ID")))))
                                 (drover-task-start)))
                             "fix"))
              ;; The session is linked at once, nothing asked; again, unlinked.
              (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (error "Asked"))))
                (drover-task-link-session)
                (should (equal (drover-task-id-of session) "fix"))
                (drover-task-link-session)
                (should-not (drover-task-id-of session)))
              ;; Off the link, the session's own task: none.
              (forward-line 1)
              (should-not (drover-task-org-here-p))
              (should-error (drover-task--finish-context) :type 'user-error))
            ;; On the heading, the session is asked, unlinked as it serves none.
            (let ((offered nil))
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_prompt choices &rest _) (car (setq offered (all-completions "" choices))))))
                (drover-task-link-session))
              (should (equal offered '("Session a")))
              (should (equal (drover-task-id-of session) "fix")))))))))

(ert-deftest drover-task-test-projects-are-categories ()
  "A task's project is its Org category: the file's name, else #+CATEGORY, else :CATEGORY:."
  (drover-task-test-with-org "#+CATEGORY: secateur\n* TODO A\n:PROPERTIES:\n:ID: a\n:END:\n* B\n:PROPERTIES:\n:CATEGORY: aegis\n:END:\n** TODO C\n:PROPERTIES:\n:ID: c\n:END:\n"
    (should (equal (plist-get (drover-task-org-read (drover-task-org-marker "a")) :category) "secateur"))
    (should (equal (plist-get (drover-task-org-read (drover-task-org-marker "c")) :category) "aegis")))
  (drover-task-test-with-org "* TODO A\n:PROPERTIES:\n:ID: a\n:END:\n"
    (should (equal (plist-get (drover-task-org-read (drover-task-org-marker "a")) :category) "work"))))

(ert-deftest drover-task-test-titles-plain ()
  "A task's title is plain text, its links their descriptions, its name of words alone."
  (drover-task-test-with-org "* TODO Read: [[mu4e:msgid:0100019d3e@x.com][Welcome aboard]] now\n:PROPERTIES:\n:ID: a\n:END:\n"
    (goto-char (point-min))
    (put-text-property (point) (line-end-position) 'line-prefix "**")
    (let ((title (plist-get (drover-task-org-read (drover-task-org-marker "a")) :title)))
      (should (equal title "Read: Welcome aboard now"))
      (should-not (text-properties-at 0 title))
      (should (equal (drover-task-slug title) "read-welcome-aboard-now")))))

(ert-deftest drover-task-test-writes-only-its-own ()
  "Drover writes DROVER_ properties and a LOGBOOK note, and nothing else of the heading."
  (drover-task-test-with-org drover-task-test-ejira
    (let* ((marker (drover-task-org-marker "RNDSEC-42"))
           (before (buffer-string))
           (headings (count-matches "^\\*+ " (point-min) (point-max)))
           (pushing 'unbound))
      (defvar ejira-push-on-save)
      (let ((ejira-push-on-save t))
        (add-hook 'before-save-hook (lambda () (setq pushing ejira-push-on-save)) nil t)
        (should (drover-task-org-write marker '(("DROVER_WORKTREE" . "~/w/x") ("DROVER_BRANCH" . "x"))
                                       "Worktree ~/w/x on branch x.")))
      ;; Saved as a change ejira counts and does not review.
      (should-not pushing)
      (should-not (buffer-modified-p))
      (should (equal (count-matches "^\\*+ " (point-min) (point-max)) headings))
      (org-with-point-at marker
        (should (equal (org-entry-get nil "DROVER_WORKTREE") "~/w/x"))
        (should (equal (org-entry-get nil "Status") "To Do"))
        (should (equal (org-entry-get nil "LocalHash") "abc"))
        (should (equal (org-get-todo-state) "TODO"))
        (should (equal (org-get-heading t t t t) "Onboard the scanner"))
        ;; The note in the drawer, the description after it unchanged.
        (should (equal (drover-task-org-body) "The description, pushed to Jira.\n- a checklist item")))
      (should (string-match-p ":LOGBOOK:\n- Note taken on \\[[^]]+\\] \\\\\\\\\n  Worktree ~/w/x on branch x.\n:END:\nThe description"
                              (buffer-string)))
      (should (equal (with-temp-buffer (insert before)
                                       (goto-char (point-min))
                                       (re-search-forward "^\\*\\*\\* Comments")
                                       (buffer-substring (point) (point-max)))
                     (progn (goto-char (point-min))
                            (re-search-forward "^\\*\\*\\* Comments")
                            (buffer-substring (point) (point-max)))))
      ;; Nothing but its own properties.
      (should-error (drover-task-org-write marker '(("Status" . "Done"))))
      (should-error (drover-task-org-write marker '(("ID" . "X"))))
      ;; Deleting.
      (drover-task-org-write marker '(("DROVER_BRANCH")))
      (should-not (org-entry-get marker "DROVER_BRANCH")))))

(ert-deftest drover-task-test-unsaved-edits-stay-unsaved ()
  "A buffer the user was editing is written but not saved: the user saves it."
  (drover-task-test-with-org "* TODO A\n:PROPERTIES:\n:ID: a\n:END:\n"
    (goto-char (point-max))
    (insert "user's draft\n")
    (should-not (drover-task-org-write (drover-task-org-marker "a") '(("DROVER_HOST" . "test"))))
    (should (buffer-modified-p))
    (should (equal (org-entry-get (drover-task-org-marker "a") "DROVER_HOST") "test"))))

(ert-deftest drover-task-test-worktree-copy ()
  "A heading of a worktree's copy of a task file is refused, that of the file is not.
A lookup by ID never reads the copy, visited as it may be."
  (drover-task-test-with-repo
    (drover-task-test-commit checkout "todo.org" "* TODO A\n:PROPERTIES:\n:ID: a\n:END:\n" "Tasks")
    (let* ((plan (car (drover-task-test-prepare (drover-task-test-plan checkout))))
           (file (expand-file-name "todo.org" checkout))
           (copy (expand-file-name "todo.org" (plist-get plan :worktree)))
           (org-agenda-files (list file))
           (buffers (mapcar #'find-file-noselect (list copy file))))
      (unwind-protect
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (error "Asked"))))
            (should (drover-task-org-copy-p copy))
            (should-not (drover-task-org-copy-p file))
            (should-not (drover-task-org-marker "a" t))
            (with-current-buffer (car buffers)
              (goto-char (point-min))
              (should-error (drover-task-org-heading-marker) :type 'user-error))
            (with-current-buffer (cadr buffers)
              (goto-char (point-min))
              (should (drover-task-org-heading-marker)))
            ;; One the user has in the agenda is a file like another.
            (let ((org-agenda-files (list copy)))
              (should-not (drover-task-org-copy-p copy))))
        (mapc #'kill-buffer buffers)))))

(ert-deftest drover-task-test-agenda-before-a-copy ()
  "Of the files holding a heading, that of the agenda is taken, not one Org's scan came across."
  (skip-unless (executable-find "rg"))
  (drover-task-test-with-tree
    (let ((copies (mapcar (lambda (name) (expand-file-name name root)) '("a/todo.org" "z/todo.org")))
          (drover-task-org--replaced (make-hash-table :test #'equal)))
      (dolist (file copies)
        (drover-test-write file "* A\n:PROPERTIES:\n:ID: new\n:ORIG_ID: old\n:END:\n"))
      (setq org-id-files copies)
      (dolist (file copies)
        (clrhash org-id-locations)
        (clrhash drover-task-org--replaced)
        (let* ((org-agenda-files (list file))
               (marker (drover-task-test-call #'drover-task-org-find "old")))
          (should (equal (buffer-file-name (marker-buffer marker)) file)))))))

(ert-deftest drover-task-test-visited-by-another-name ()
  "A buffer visiting a file through a link is found by the real name Org's scan recorded."
  (skip-when (eq system-type 'windows-nt))
  (drover-task-test-with-tree
    (let ((file (expand-file-name "real/a.org" root))
          (link (expand-file-name "alias" root)))
      (drover-test-write file "* A\n:PROPERTIES:\n:ID: a\n:END:\n")
      (make-symbolic-link (expand-file-name "real" root) link)
      (find-file-noselect (expand-file-name "a.org" link))
      (org-id-add-location "a" file)
      (drover-task-test-counting root
        (should (drover-task-org-marker "a" t))
        (should-not drover-task-test--operations)))))

(ert-deftest drover-task-test-submodule-is-no-copy ()
  "A submodule's .git is a file too, and its files are no copies."
  (drover-task-test-with-tree
    (let ((module (expand-file-name "sub/a.org" root))
          (worktree (expand-file-name "wt/a.org" root)))
      (drover-test-write module "* A\n")
      (drover-test-write worktree "* A\n")
      (drover-test-write (expand-file-name "sub/.git" root) "gitdir: ../.git/modules/sub\n")
      (drover-test-write (expand-file-name "wt/.git" root) "gitdir: /elsewhere/.git/worktrees/wt\n")
      (should-not (drover-task-git-linked-p module))
      (should (drover-task-git-linked-p worktree)))))

(ert-deftest drover-task-test-file-out-of-the-agenda ()
  "A command on a heading of a file Org does not know offers it to the agenda, or stops."
  (drover-task-test-with-org "* TODO A\n:PROPERTIES:\n:ID: a\n:END:\n"
    (let ((org-agenda-files nil)
          (asked nil)
          (answer nil))
      (clrhash org-id-locations)
      (setq org-id-files nil)
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (prompt) (push prompt asked) answer))
                ((symbol-function 'org-store-new-agenda-file-list)
                 (lambda (files) (setopt org-agenda-files files))))
        (goto-char (point-min))
        ;; Declined, the command stops, and Org knows no more than before.
        (should-error (drover-task-org-heading-marker) :type 'user-error)
        (should (length= asked 1))
        (should (string-match-p "work\\.org is not in your agenda" (car asked)))
        (should-not org-agenda-files)
        (should-not org-id-files)
        ;; Accepted, the file joins the agenda, and the heading is found by its ID.
        (setq asked nil answer t)
        (should (drover-task-org-heading-marker))
        (should (drover-task-org-agenda-file-p file))
        (should (drover-task-org-marker "a" t))
        (should (drover-task-org-heading-marker))
        (should (length= asked 1))
        (let ((org-agenda-files nil))
          ;; A file of the ID locations is known to Org too.
          (should (drover-task-org-heading-marker))
          (should (length= asked 1))
          (clrhash org-id-locations)
          (setq org-id-files nil)
          ;; What adds it may refuse, its own file being edited: the command stops.
          (cl-letf (((symbol-function 'org-store-new-agenda-file-list) #'ignore))
            (should-error (drover-task-org-heading-marker) :type 'user-error)))))))

(ert-deftest drover-task-test-agenda-file-by-any-name ()
  "A file is of the agenda by its name, in a directory of it, and through a link."
  (drover-task-test-with-tree
    (let ((file (expand-file-name "notes/a.org" root))
          (link (expand-file-name "alias" root)))
      (drover-test-write file "* A\n")
      (dolist (entries (list (list file) (list (expand-file-name "notes/" root)) (list (expand-file-name "notes" root))))
        (let ((org-agenda-files entries))
          (should (drover-task-org-agenda-file-p file))
          (should-not (drover-task-org-agenda-file-p (expand-file-name "other/a.org" root)))))
      (let ((org-agenda-files (list (expand-file-name "notes/" root))))
        (should-not (drover-task-org-agenda-file-p (expand-file-name "notes/a.org_archive" root))))
      (unless (eq system-type 'windows-nt)
        (make-symbolic-link (expand-file-name "notes" root) link)
        (dolist (entries (list (list file) (list (expand-file-name "notes/" root))))
          (let ((org-agenda-files entries))
            (should (drover-task-org-agenda-file-p (expand-file-name "a.org" link)))))))))

;;;; Lookups that leave the file system alone

(defvar drover-task-test--operations nil
  "The file operations `drover-task-test--count' saw, newest first, with their files.")

(defconst drover-task-test--name-operations
  '(expand-file-name file-name-directory file-name-nondirectory file-name-as-directory
    directory-file-name file-name-sans-versions substitute-in-file-name
    unhandled-file-name-directory abbreviate-file-name file-remote-p file-local-name
    get-file-buffer file-name-case-insensitive-p)
  "File operations computing on names alone, which `drover-task-test--count' leaves out.")

(defun drover-task-test--count (operation &rest arguments)
  "Note OPERATION on ARGUMENTS, as a file name handler, and carry it out."
  (unless (memq operation drover-task-test--name-operations)
    (push (cons operation (car arguments)) drover-task-test--operations))
  (let ((inhibit-file-name-handlers (cons 'drover-task-test--count
                                          (and (eq inhibit-file-name-operation operation)
                                               inhibit-file-name-handlers)))
        (inhibit-file-name-operation operation))
    (apply operation arguments)))

(defmacro drover-task-test-counting (root &rest body)
  "Run BODY noting in `drover-task-test--operations' each file operation under ROOT."
  (declare (indent 1) (debug t))
  `(let ((file-name-handler-alist (cons (cons (concat "\\`" (regexp-quote ,root)) #'drover-task-test--count)
                                        file-name-handler-alist))
         (drover-task-test--operations nil))
     ,@body))

(defmacro drover-task-test-with-tree (&rest body)
  "Run BODY with `root', a temporary directory, deleted after with the buffers visiting it."
  (declare (indent 0) (debug t))
  `(let ((root (file-name-as-directory (file-truename (make-temp-file "drover-task-tree" t))))
         (org-id-locations (make-hash-table :test #'equal))
         (org-id-files nil)
         (org-agenda-files nil))
     (unwind-protect
         (progn ,@body)
       (dolist (buffer (buffer-list))
         (when (and (buffer-file-name buffer) (string-prefix-p root (buffer-file-name buffer)))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (drover-test-wait-commands 10)
       (delete-directory root t))))

(defun drover-task-test-visit (file &optional content)
  "Write CONTENT, or a heading, to FILE and visit it in Org mode; return its buffer."
  (drover-test-write file (or content "* TODO A\n"))
  (with-current-buffer (find-file-noselect file)
    (org-mode)
    (current-buffer)))

(ert-deftest drover-task-test-lookup-asks-no-file ()
  "A heading Org does not know is looked for in no Org buffer, nor its file asked about.
Files of the agenda and others alike: a network share answers each
question late, and what is not in the ID locations is ripgrep's to find."
  (drover-task-test-with-tree
    (let* ((files (mapcar (lambda (i) (expand-file-name (format "area%d/notes/f%d.org" (% i 3) i) root))
                          (number-sequence 0 11)))
           (org-agenda-files (seq-take files 6)))
      (dolist (file files)
        (drover-task-test-visit file (format "* TODO A\n:PROPERTIES:\n:ID: %s\n:END:\n" (file-name-base file))))
      (org-id-add-location "f0" (car files))
      (drover-task-test-counting root
        (should-not (drover-task-org-marker "absent" t))
        (should-not (drover-task-org-marker "f11"))
        (should (drover-task-org-marker "f0"))
        (setq drover-task--pending (list "absent-1" "f0" "absent-2"))
        (cl-letf* ((searched nil)
                   ((symbol-function 'drover-task--search) (lambda (id) (push id searched)))
                   ;; Time stands still: all three are read, however slow the machine.
                   (now (float-time))
                   ((symbol-function 'float-time) (lambda (&optional _) now))
                   (drover-task--infos (make-hash-table :test #'equal)))
          (drover-task--read-pending)
          (should (equal searched '("absent-2" "absent-1")))
          (should (equal (plist-get (gethash "f0" drover-task--infos) :title) "A")))
        (when (timerp drover-task--timer)
          (cancel-timer drover-task--timer)
          (setq drover-task--timer nil))
        (should-not drover-task--pending)
        (should-not drover-task-test--operations)))))

(defun drover-task-test--stalled (operation &rest arguments)
  "Signal `file-error' for OPERATION on ARGUMENTS, but those on names alone.
As a network share that stalls answers, at once."
  (if (memq operation drover-task-test--name-operations)
      (let ((inhibit-file-name-handlers (cons 'drover-task-test--stalled inhibit-file-name-handlers))
            (inhibit-file-name-operation operation))
        (apply operation arguments))
    (signal 'file-error (list "Share stalled" (car arguments)))))

(ert-deftest drover-task-test-stalled-share ()
  "A share that stalls leaves its heading pending, read once it answers."
  (drover-task-test-with-tree
    (let* ((share (file-name-as-directory (expand-file-name "share" root)))
           (file (expand-file-name "a.org" share))
           (drover-task--pending (list "there"))
           (drover-task--infos (make-hash-table :test #'equal))
           (drover-task--timer nil))
      (drover-test-write file "* TODO A\n:PROPERTIES:\n:ID: there\n:END:\n")
      (org-id-add-location "there" file)
      (cl-letf (((symbol-function 'drover-task--search) #'ignore))
        (let ((file-name-handler-alist (cons (cons (concat "\\`" (regexp-quote share)) #'drover-task-test--stalled)
                                             file-name-handler-alist)))
          (drover-task--read-pending)
          ;; Pending still, not taken for missing; read again later.
          (should (equal drover-task--pending '("there")))
          (should-not (gethash "there" drover-task--infos))
          (should (timerp drover-task--timer)))
        (cancel-timer drover-task--timer)
        (setq drover-task--timer nil)
        ;; The share answers again.
        (drover-task--read-pending)
        (should-not drover-task--pending)
        (should (equal (plist-get (gethash "there" drover-task--infos) :title) "A"))
        (when (timerp drover-task--timer)
          (cancel-timer drover-task--timer))))))

(ert-deftest drover-task-test-repository-resolution ()
  "DROVER_REPO, inherited, first; then the repository of the Org file; then a folder linked."
  (drover-task-test-with-repo
    (let ((drover-task-repositories `(("test/repo" :checkout ,checkout)
                                      ("other/repo" :checkout ,root))))
      (drover-task-test-with-org (format "* Project\n:PROPERTIES:\n:DROVER_REPO: other/repo\n:END:\n** TODO Child\n:PROPERTIES:\n:ID: child\n:END:\n* TODO Alone\n:PROPERTIES:\n:ID: alone\n:END:\n[[file:%s][Project folder]]\n" root)
        (let* ((child (drover-task-org-marker "child"))
               (alone (drover-task-org-marker "alone")))
          (should (equal (car (drover-task--resolve-repository (drover-task-org-read child) child nil)) "other/repo"))
          (should (eq (drover-task--resolve-repository (drover-task-org-read alone) alone nil) 'folder))
          (should (equal (plist-get (drover-task-org-read alone) :folder) root))
          ;; The child's worktree is its own, not inherited.
          (drover-task-org-write (drover-task-org-marker "child") '(("DROVER_WORKTREE" . "/w")))
          (should-not (plist-get (drover-task-org-read (drover-task-org-marker "alone")) :attempts)))))
    ;; An Org file in a repository: that repository.
    (let ((org (expand-file-name "notes.org" checkout)))
      (drover-test-write org "* TODO In repo\n:PROPERTIES:\n:ID: inrepo\n:END:\n")
      (with-current-buffer (find-file-noselect org)
        (unwind-protect
            (let ((marker (point-min-marker)))
              (should (equal (car (drover-task--resolve-repository (drover-task-org-read marker) marker nil))
                             "test/repo")))
          (kill-buffer))))))

(ert-deftest drover-task-test-mark-done ()
  "Marked done the normal Org way, as ejira's review then offers the transition."
  (drover-task-test-with-org "* TODO A\n:PROPERTIES:\n:ID: a\n:END:\n"
    (should (equal (drover-task-org-mark-done (drover-task-org-marker "a")) "DONE"))
    (goto-char (point-min))
    (should (looking-at "\\* DONE A"))
    (should-not (buffer-modified-p))))

(ert-deftest drover-task-test-prompt-ids ()
  "The heading a first prompt links, in Org or in Markdown."
  (should (equal (drover-task-prompt-id "Work on [[id:RNDSEC-42][Onboard]]. Plan it.") "RNDSEC-42"))
  (should (equal (drover-task-prompt-id "Work on [Onboard](id:0B1E5E9C-0000-4000-8000-000000000042).")
                 "0B1E5E9C-0000-4000-8000-000000000042"))
  (should-not (drover-task-prompt-id "No link [[file:x][y]] here, id:nothing"))
  ;; What a prompt quotes names no task of its own: an item of another session's list, a
  ;; block of its buffer, in Markdown or in Org, a fence longer than what it holds, a quote
  ;; the first prompt's 2000 characters cut.
  (should-not (drover-task-prompt-id
               (concat "From agent session [[agent-session:opencode/ses_1][Meeting review]]:\n"
                       "```markdown\n> /threads\n```\n\nWhich session works on these?\n\n"
                       "From agent session [[agent-session:opencode/ses_1][Meeting review]]:\n"
                       "- Item 4, open: Set up the workstation\n  Heading: [[id:H-SETUP][Setup]]\n\n"
                       "Quoting the item duplicates lines.")))
  (should-not (drover-task-prompt-id "From buffer *notes* line 3:\n#+begin_src markdown\nSee [[id:H-NOTE]]\n#+end_src\n"))
  (should-not (drover-task-prompt-id "From agent session \"Old\":\n````markdown\n```\n[Task](id:H-OLD)\n```\n````\n"))
  (should-not (drover-task-prompt-id "From [[file:/tmp/a.org::4][a.org:4]]:\n```org\n** TODO [[id:H-CUT][cut"))
  ;; Its own words still name one, before a quote or after it.
  (should (equal (drover-task-prompt-id
                  (concat "Work on [[id:H-MINE][Mine]].\n\nFrom agent session [[agent-session:a/b][B]]:\n"
                          "```markdown\n[[id:H-THEIRS]]\n```\n"))
                 "H-MINE"))
  (should (equal (drover-task-prompt-id
                  (concat "From buffer x line 1:\n```\n[[id:H-THEIRS]]\n```\n\nNow do [[id:H-MINE][it]]."))
                 "H-MINE"))
  ;; An agent's prompt, after the line naming it, is no quote; a line ending in a colon alone
  ;; names no source.
  (should (equal (drover-task-prompt-id
                  "From agent session [[agent-session:a/b][B]], not the user:\n\nWork on [[id:H-AGENT][it]].")
                 "H-AGENT"))
  (should (equal (drover-task-prompt-id "From now on:\n- [[id:H-LIST][first]]\n") "H-LIST"))
  (let ((text (drover-task-prompt (list :id "a" :title "Fix [it]" :kind 'folder :directory "/tmp/x/"
                                        :body "Body."))))
    (should (string-prefix-p "Work on [[id:a][Fix it]]." text))
    (should (string-suffix-p "The task:\n\nBody." text))))

;;;; Colours

(defmacro drover-task-test-with-theme (colors &rest body)
  "Run BODY with a theme giving the faces of COLORS, an alist (FACE . COLOR), in force."
  (declare (indent 1) (debug t))
  `(let ((custom-enabled-themes nil)
         (drover-task-palette--current nil)
         (drover-task-palette-faces (mapcar #'car ,colors)))
     (cl-letf (((symbol-function 'face-foreground)
                (lambda (face &rest _) (cdr (assq face ,colors))))
               ((symbol-function 'face-background)
                (lambda (&rest _) "#101010")))
       ,@body)))

(ert-deftest drover-task-test-palette-from-theme ()
  "The palette: the theme's colours, in order, greys, near ones and dark ones left out."
  (drover-task-test-with-theme '((font-lock-keyword-face . "#ff5f5f") (font-lock-string-face . "#5fd75f")
                                 (font-lock-comment-face . "#808080") (font-lock-type-face . "#ff6060")
                                 (font-lock-constant-face . "#202040") (font-lock-function-name-face . "#5f87ff"))
    (should (equal (mapcar #'car (drover-task-palette)) '("#ff5f5f" "#5fd75f" "#5f87ff")))
    ;; More projects than colours: more made, each apart from the others.
    (let ((palette (drover-task-palette 12)))
      (should (= (length palette) 12))
      (should (equal (mapcar #'car (seq-take palette 3)) '("#ff5f5f" "#5fd75f" "#5f87ff")))
      (seq-do-indexed (lambda (entry index)
                        (dotimes (other index)
                          (should (> (drover-task-palette-delta (cdr entry) (cdr (aref palette other))) 0.03))))
                      palette)
      ;; The same, made again.
      (setq drover-task-palette--current nil)
      (should (equal (mapcar #'car (drover-task-palette 12)) (mapcar #'car palette))))))

(ert-deftest drover-task-test-slots-stable ()
  "A project keeps its slot, kept across Emacs sessions; another theme colours it alike."
  (drover-test-with-state
    (let ((drover-task-palette--slots nil))
      (should (= (drover-task-palette-slot "secateur") 0))
      (should (= (drover-task-palette-slot "aegis") 1))
      (should (= (drover-task-palette-slot "secateur") 0))
      (setq drover-task-palette--slots nil)
      (should (= (drover-task-palette-slot "aegis") 1))
      (should (= (drover-task-palette-slot "emacs") 2))
      (drover-task-test-with-theme '((font-lock-keyword-face . "#ff5f5f") (font-lock-string-face . "#5fd75f"))
        (should (equal (drover-task-project-color "secateur") "#ff5f5f"))
        (should (equal (drover-task-project-color "aegis") "#5fd75f")))
      (drover-task-test-with-theme '((font-lock-keyword-face . "#0000ff") (font-lock-string-face . "#ffaa00"))
        (should (equal (drover-task-project-color "secateur") "#0000ff"))
        (should (equal (drover-task-project-color "aegis") "#ffaa00"))))))

;;;; Lists

(ert-deftest drover-task-test-list-groups-and-filters ()
  "Sessions grouped by task and by its project, filtered by project, its pill in its colour."
  (drover-test-with-state
    (drover-test-with-backend (list (drover-test-session "a" :directory "/tmp/a/" :project "repo")
                                    (drover-test-session "b" :directory "/tmp/b/" :project "repo")
                                    (drover-test-session "c" :directory "/tmp/c/" :project "repo"))
      (let ((drover-task--noted (make-hash-table :test #'equal))
            (drover-task--links (make-hash-table :test #'equal))
            (drover-task--infos (make-hash-table :test #'equal))
            (drover-task-palette--slots (make-hash-table :test #'equal))
            (drover-task-mode t)
            (drover-session-task-function #'drover-task--session-task))
        (drover-task-test-with-theme '((font-lock-keyword-face . "#ff5f5f") (font-lock-string-face . "#5fd75f"))
          (drover-task-note-session '(fake . "a") "T1")
          (drover-task-note-session '(fake . "b") "T2")
          (dolist (entry '(("T1" "Fix the login" "secateur") ("T2" "Onboard" "aegis")))
            (puthash (car entry) (list :id (car entry) :title (nth 1 entry) :category (nth 2 entry)
                                       :tick (cons (current-buffer) (buffer-chars-modified-tick)))
                     drover-task--infos)
            (drover-task--take (car entry) (gethash (car entry) drover-task--infos)))
          (let* ((sessions (drover-sessions))
                 (a (seq-find (lambda (s) (equal (drover-session-id s) "a")) sessions))
                 (c (seq-find (lambda (s) (equal (drover-session-id s) "c")) sessions)))
            (should (equal (drover-session-view-project a) "secateur"))
            (should (equal (drover-session-view-project c) "repo"))
            (should (equal (plist-get (drover-session-task a) :face) '(:foreground "#ff5f5f")))
            (let ((drover-group-by 'task))
              (should (equal (mapcar #'car (drover-view-groups))
                             '((task "T1" . "Fix the login") (task "T2" . "Onboard") (task)))))
            (let ((drover-group-by 'project))
              (should (equal (sort (mapcar #'cdar (drover-view-groups)) #'string<) '("aegis" "repo" "secateur"))))
            (let ((drover-filter '(:project "aegis")))
              (should (equal (mapcar (lambda (node) (drover-session-id (drover-node-session node)))
                                     (cdar (drover-view-groups)))
                             '("b"))))
            (should (equal (drover-group-label 'task '("T1" . "Fix the login")) "Fix the login"))
            (should (equal (drover-group-label 'task nil) "No task"))
            ;; The pill in the project's colour, kept alone where room is short.
            (let ((text (drover-list--location-text a "secateur")))
              (should (string-match-p "secateur" text))
              (should (drover-list--kept-head text))
              (should (equal (get-text-property 0 'font-lock-face text) '(:foreground "#ff5f5f"))))
            (should (equal (substring-no-properties (drover-list--location-text c "repo")) "repo"))
            (should-not (drover-list--kept-head (drover-list--location-text c "repo"))))
          ;; Another theme: the same slots, its colours.
          (cl-letf (((symbol-function 'face-foreground)
                     (lambda (face &rest _) (cdr (assq face '((font-lock-keyword-face . "#0000ff")
                                                               (font-lock-string-face . "#ffaa00")))))))
            (drover-task--theme-changed)
            (should (equal (plist-get (drover-task-view "T1") :face) '(:foreground "#0000ff")))
            (should (equal (plist-get (drover-task-view "T2") :face) '(:foreground "#ffaa00")))))))))

(ert-deftest drover-task-test-links-by-hand ()
  "A session linked by hand serves its task, across Emacs sessions; unlinked, no longer."
  (drover-test-with-state
    (drover-test-with-backend (list (drover-test-session "a" :engine 'opencode :engine-id "ses_a"))
      (let ((drover-task--links nil)
            (drover-task--noted (make-hash-table :test #'equal))
            (session (car (drover-sessions))))
        (should-not (drover-task-id-of session))
        (drover-task-link session "T1")
        (setq drover-task--links nil)
        (should (equal (drover-task-id-of session) "T1"))
        (drover-task-link session nil)
        (setq drover-task--links nil)
        (should-not (drover-task-id-of session))))))

(ert-deftest drover-task-test-first-prompt-links ()
  "A session serves the task its first prompt links, whatever prompts come after.
Its backend, or the engine recording its conversation, tells its first
prompt (see `drover-session-first-prompt')."
  (drover-test-with-backend nil
    (let ((drover-task--prompts (make-hash-table :test #'eq :weakness 'key))
          (prompts '(("e1" . "Work on [[id:T1][Fix]]. Plan it.") ("e2" . "Hello"))))
      (drover-test-register-simple 'firsts nil
                                   :first-prompt (lambda (session)
                                                   (alist-get (drover-session-engine-id session) prompts
                                                              nil nil #'equal)))
      (should (equal (drover-task--prompt-id (drover-session-create :backend 'firsts :id "a" :engine-id "e1"))
                     "T1"))
      (should-not (drover-task--prompt-id (drover-session-create :backend 'firsts :id "b" :engine-id "e2")))
      ;; Of another host, its owner's to tell.
      (should-not (drover-task--prompt-id (drover-session-create :backend 'firsts :id "c" :engine-id "e1"
                                                                 :host "core"))))))

;;;; From a heading to the end

(defconst drover-task-test-agents
  "# Agents\n\nWhen a task is done, merge its branch into main locally. Never push.\n\nRun `sh check.sh` before finishing.\n"
  "The AGENTS.md of the fixture's repository.")

(defun drover-task-test-model (_prompt _system callback)
  "Answer as a model reading `drover-task-test-agents', for CALLBACK."
  (funcall callback
           (list :text (concat "{\"checks\": [{\"command\": \"sh check.sh\", \"evidence\": \"Run `sh check.sh` before finishing.\"}],"
                               " \"setup\": [], \"finish\": {\"method\": \"merge\", \"evidence\": \"When a task is done, merge its branch into main locally. Never push.\"},"
                               " \"worktree\": {\"placement\": \"\", \"evidence\": \"\"}}"))))

(ert-deftest drover-task-test-how-from-the-repository ()
  "How a task works is the repository's, its heading overriding it, never asked about."
  (drover-task-test-with-repo
    (drover-task-test-commit checkout "AGENTS.md" drover-task-test-agents "Agents")
    (let ((drover-repo--cache 'unread)
          (drover-repo-generate-function #'drover-task-test-model))
      (drover-task-test-with-org "* Work\n:PROPERTIES:\n:DROVER_SETUP: make deps\n:END:\n** TODO Fix\n:PROPERTIES:\n:ID: fix\n:END:\n"
        (let ((marker (drover-task-org-marker "fix")))
          (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (error "Asked"))))
            (let ((how (drover-task-how (drover-task-read marker "fix") checkout)))
              (should (eq (plist-get how :finish) 'merge))
              (should (equal (plist-get how :setup) '("make deps")))
              (should (equal (plist-get how :checks) '("sh check.sh")))
              (should-not (plist-get how :placement))
              (should-not (plist-get how :finish-unknown)))
            ;; Nor once the instructions changed.
            (drover-task-test-commit checkout "AGENTS.md" (concat drover-task-test-agents "\nMore.\n") "More")
            (should (eq (plist-get (drover-task-how (drover-task-read marker "fix") checkout) :finish) 'merge))))))))

(ert-deftest drover-task-test-review-how ()
  "How a task works shows with its sources when asked; what changes goes on its heading alone."
  (drover-task-test-with-repo
    (drover-task-test-commit checkout "AGENTS.md" drover-task-test-agents "Agents")
    (let ((drover-repo--cache 'unread)
          (drover-repo-generate-function #'drover-task-test-model)
          (answers (list "Finish otherwise for this task" "pr" "Setup otherwise for this task" "Done"))
          (offered nil)
          (prompts nil))
      ;; A heading without an ID is no task yet: it is given none.
      (drover-task-test-with-org "* Work\n:PROPERTIES:\n:DROVER_REPO: test/repo\n:DROVER_SETUP: make deps\n:END:\n** TODO Fix\n"
        (goto-char (point-min))
        (re-search-forward "Fix")
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (prompt &rest _) (push prompt prompts) (pop answers)))
                  ((symbol-function 'read-string) (lambda (_prompt initial &rest _) (setq offered initial) "make all")))
          (drover-task-review-how))
        (should-not answers)
        (should (equal offered "make deps"))
        (let ((first (car (last prompts))))
          (should (string-match-p "Finish: merged into the main branch here, not pushed — AGENTS.md: “When a task is done" first))
          (should (string-match-p "Checks:\n  sh check.sh  — AGENTS.md" first)))
        (should (string-match-p "Finish: a pull request, which people merge — the task's heading" (car prompts)))
        (should (equal (org-entry-get nil "DROVER_FINISH") "pr"))
        (should (equal (org-entry-get nil "DROVER_SETUP") "make all"))
        (should-not (org-entry-get nil "ID"))
        (should-not (org-entry-get (point-min) "DROVER_FINISH"))
        (should (equal (org-entry-get (point-min) "DROVER_SETUP") "make deps")))
      (drover-task-test-with-org (format "* Read\n:PROPERTIES:\n:DROVER_FOLDER: %s\n:END:\n" root)
        (should (string-match-p "works in a folder, of no repository"
                                (cadr (should-error (drover-task-review-how) :type 'user-error)))))
      (let ((drover-task-repositories '(("test/repo" :checkout (("core" . "/r/"))))))
        (drover-task-test-with-org "* Fix\n:PROPERTIES:\n:DROVER_REPO: test/repo\n:END:\n"
          (should (string-match-p "\\`No checkout of test/repo on this host"
                                  (cadr (should-error (drover-task-review-how) :type 'user-error)))))))))

(ert-deftest drover-task-test-how-note ()
  "The line noting how a task works tells each command with its files, or the heading."
  (let ((facts '(:documents ("AGENTS.md")
                 :finish (:method merge-push :source "AGENTS.md: “push main”")
                 :setup ((:command "npm ci" :source "package-lock.json"))
                 :checks ((:command "npm test" :source "AGENTS.md: “test”")
                          (:command "make lint" :source "AGENTS.md: “lint”")))))
    (should (equal (drover-task--how-note facts nil)
                   "How: finish merge-push (AGENTS.md); setup npm ci (package-lock.json); checks npm test && make lint (AGENTS.md)"))
    (should (equal (drover-task--how-note facts '(:finish pr :setup ("true") :checks nil))
                   "How: finish pr (heading); setup true (heading); checks none (heading)"))
    (should-not (drover-task--finish-unknown facts nil)))
  (should (equal (drover-task--how-note nil nil)
                 "How: finish none, the repository does not say; setup none; checks none"))
  (should-not (drover-task--finish-unknown nil nil))
  ;; Instructions not read: said, and how the work lands is not known but from the heading.
  (let ((unread '(:documents ("AGENTS.md") :note "no model"
                  :checks ((:command "npm test" :source "package.json script test")))))
    (should (equal (drover-task--how-note unread nil)
                   "How: finish not known; setup none; checks npm test (package.json); AGENTS.md not read: no model"))
    (should (string-match-p "give DROVER_FINISH on its heading" (drover-task--finish-unknown unread nil)))
    (should (string-match-p "give DROVER_CHECKS on its heading"
                            (drover-task--finish-unknown unread '(:finish merge-push))))
    (should-not (drover-task--finish-unknown unread '(:finish merge-push :checks ("make test"))))
    (should-not (drover-task--finish-unknown unread '(:finish pr)))
    (should-not (drover-task--finish-unknown unread '(:finish none))))
  ;; Of worktrees alone, and bounded.
  (should (equal (drover-task--with-how-note "Made." '(:kind worktree :how-note "How: x")) "Made.\nHow: x."))
  (should (equal (drover-task--with-how-note "Made." '(:kind in-place :how-note "How: x")) "Made."))
  (should (<= (length (drover-task--how-note `(:checks ((:command ,(make-string 4000 ?a) :source "x"))) nil))
              (1+ drover-task--how-note-limit))))

(ert-deftest drover-task-test-overrides-parsed ()
  "A heading's overrides read as drover takes them; what does not parse is left out."
  (should (equal (drover-task--overrides '(:finish "Merge-Push" :placement "sibling" :checks "a && b"
                                          :target "release/1.0" :teardown "x"))
                 '(:finish merge-push :placement sibling :checks ("a" "b") :teardown ("x") :target "release/1.0")))
  (should-not (drover-task--overrides '(:finish "squash" :placement "elsewhere" :target "a b")))
  (should (equal (drover-task--how '(:finish (:method pr :source "x")
                                     :checks ((:command "c" :source "Makefile target c")))
                                   '(:finish none))
                 '(:finish nil :placement nil :setup nil :checks ("c") :teardown nil :target nil
                   :how-note "How: finish none (heading); setup none; checks c (Makefile)" :finish-unknown nil)))
  (should (equal (drover-task--message-overrides '(:finish-method "merge" :check-commands "make test" :setup-commands :false))
                 '(:finish merge :checks ("make test")))))

(ert-deftest drover-task-test-start-and-finish-from-heading ()
  "A heading's task started, continued and finished: its worktree, sessions, notes and state."
  (drover-test-with-backend nil
    (drover-task-test-with-repo
      (drover-task-test-commit checkout "AGENTS.md" drover-task-test-agents "Agents")
      (drover-task-test-git checkout "push" "-q" "origin" "main")
      (let ((drover-task-harness '(:backend fake :engine fake))
            (drover-task-mode t)
            (drover-session-task-function #'drover-task--session-task)
            (drover-repo--cache 'unread)
            (drover-repo-generate-function #'drover-task-test-model))
        (drover-task-test-with-org "* Work\n:PROPERTIES:\n:DROVER_REPO: test/repo\n:END:\n** TODO Fix the login\n:PROPERTIES:\n:ID: 5A0E0000-0000-4000-8000-000000000001\n:END:\nIt fails after the redirect.\n"
          (goto-char (point-min))
          (re-search-forward "Fix the login")
          ;; How the repository works is noted, never asked.
          (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (error "Asked"))))
            (drover-task-start))
          (should (drover-task-test-wait (lambda () (seq-find (lambda (call) (eq (car call) :send)) drover-test-calls))))
          (let* ((marker (drover-task-org-marker "5A0E0000-0000-4000-8000-000000000001"))
                 (worktree (expand-file-name "worktrees/test-repo/fix-the-login/" root))
                 (session (car drover-test-sessions)))
            (org-with-point-at marker
              (should (equal (org-entry-get nil "DROVER_WORKTREE") (abbreviate-file-name worktree)))
              (should (equal (org-entry-get nil "DROVER_BRANCH") "fix-the-login"))
              (should (equal (org-entry-get nil "DROVER_HOST") "test"))
              (should (equal (org-entry-get nil "DROVER_BASE") (drover-task-test-git origin "rev-parse" "main")))
              ;; Not inherited from the parent, nor written there.
              (should-not (org-entry-get (point-min) "DROVER_WORKTREE")))
            (should (string-match-p "- Note taken on .*\n +Worktree .*fix-the-login/ on branch fix-the-login, from origin/main.*\n +How: finish merge (AGENTS.md); setup none; checks sh check.sh (AGENTS.md)\\.$"
                                    (buffer-string)))
            (should-not (buffer-modified-p))
            (should (equal (drover-session-directory session) worktree))
            (let ((sent (nth 2 (seq-find (lambda (call) (eq (car call) :send)) drover-test-calls))))
              (should (string-match-p "id:5A0E0000-0000-4000-8000-000000000001" sent))
              (should (string-match-p "It fails after the redirect." sent)))
            ;; The list shows it with its task.
            (should (equal (plist-get (drover-task--session-task session) :title) "Fix the login"))
            (should (equal (plist-get (drover-task--session-task session) :project) "work"))
            ;; Continued: another session in the same worktree.
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt choices &rest _) (seq-find (lambda (choice) (string-prefix-p "New session" choice))
                                                                   (all-completions "" choices)))))
              (goto-char (point-max))
              (drover-task-start))
            (should (drover-task-test-wait (lambda () (= (length drover-test-sessions) 2))))
            (should (equal (drover-session-directory (nth 1 drover-test-sessions)) worktree))
            (should (= (length (drover-task-sessions (drover-task-read marker))) 2))
            ;; Finished: merged, cleaned up, the sessions archived, the heading done.
            (drover-task-test-commit worktree "fix.txt" "fixed\n" "Fix it")
            ;; Not while its instructions cannot be read: it would go unmerged.
            (let ((drover-repo--cache nil)
                  (drover-repo-generate-function
                   (lambda (_prompt _system callback) (funcall callback '(:failure "no model")))))
              (should (string-match-p "left as it is: AGENTS.md not read: the model could not be asked: no model"
                                      (cadr (should-error (drover-task-finish) :type 'user-error))))
              (should (file-directory-p worktree)))
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
              (drover-task-finish))
            (should (drover-task-test-wait (lambda () (not (file-exists-p worktree)))))
            (should (drover-task-test-wait (lambda () (org-with-point-at marker (equal (org-get-todo-state) "DONE")))))
            (org-with-point-at marker
              (should-not (org-entry-get nil "DROVER_WORKTREE"))
              (should-not (org-entry-get nil "DROVER_BRANCH")))
            (should (string-match-p "merged 1 commit into main" (buffer-string)))
            (should (equal (drover-task-test-git checkout "log" "-1" "--format=%s")
                           "Merge fix-the-login: Fix the login"))
            (should (= (length (seq-filter (lambda (call) (eq (car call) :archive)) drover-test-calls)) 2))))))))

;;;; Sweeping

(defun drover-task-test-swept (checkout)
  "Return the worktrees of CHECKOUT a sweep of this host lists, by their directories' names."
  (let ((found (drover-task-test-call #'drover-task-sweep-list)))
    (mapcar (lambda (worktree)
              (cons (file-name-nondirectory (directory-file-name (plist-get worktree :path))) worktree))
            (cdr (seq-find (lambda (entry) (drover-task-same-file-p (car entry) checkout)) found)))))

(ert-deftest drover-task-test-sweep-lists ()
  "A sweep lists the linked worktrees of the repositories, never the main checkout, and what each is."
  (drover-test-with-backend nil
    (drover-task-test-with-repo
      (let* ((plan (car (drover-task-test-prepare (drover-task-test-plan checkout))))
             (worktree (plist-get plan :worktree))
             (gone (expand-file-name "gone/" root)))
        (drover-task-test-git checkout "worktree" "add" "-q" "--detach" (expand-file-name "agents/" root))
        (drover-task-test-git checkout "worktree" "add" "-q" "-b" "gone" gone)
        (drover-task-test-git checkout "worktree" "lock" "--reason" "kept for later" (expand-file-name "agents/" root))
        (delete-directory gone t)
        (let ((swept (drover-task-test-swept checkout)))
          (should (equal (sort (mapcar #'car swept) #'string<)
                         (sort (list "agents" "gone" (file-name-nondirectory (directory-file-name worktree)))
                               #'string<)))
          (let ((task (alist-get (file-name-nondirectory (directory-file-name worktree)) swept nil nil #'equal)))
            (should (equal (plist-get task :task) "TASK-1"))
            (should (equal (plist-get task :branch) (plist-get plan :branch)))
            (should (equal (drover-task--sweep-verdict task) "task TASK-1"))
            (puthash "TASK-1" (list :id "TASK-1" :title "Fix the login" :done t) drover-task--infos)
            (should (equal (drover-task--sweep-verdict task) "its task Fix the login is done: finish it")))
          (let ((agents (alist-get "agents" swept nil nil #'equal)))
            (should-not (plist-get agents :branch))
            (should (equal (plist-get agents :locked) "kept for later"))
            (should (equal (drover-task--sweep-verdict agents) "locked: kept for later")))
          (let ((gone (alist-get "gone" swept nil nil #'equal)))
            (should (plist-get gone :gone))
            (should (plist-get gone :prunable))
            (should (equal (drover-task--sweep-verdict gone) "prunable: its directory is gone"))))
        ;; What travels to a peer comes back as it was.
        (let ((found (drover-task-test-call #'drover-task-sweep-list)))
          (should (equal (drover-task--sweep-unwire
                          (plist-get (json-parse-string (json-serialize (list :repos (drover-task--sweep-wire found)))
                                                        :object-type 'plist :array-type 'array
                                                        :false-object :false :null-object nil)
                                     :repos))
                         found))
          (should (equal (drover-task--sweep-unwire (list :x)) nil))
          (should (equal (drover-task--sweep-unwire [(:checkout "/r/" :worktrees [(:path 3) (:path "/r/w/" :task 7)])])
                         '(("/r/" (:path "/r/w/" :branch nil :locked nil :prunable nil :gone nil :task nil))))))))))

(ert-deftest drover-task-test-sweep-removes ()
  "A worktree a sweep lists goes as finishing cleans up: told its changes first, then kept in a snapshot.
Its teardown runs; its branch goes once merged; a worktree whose
directory is gone goes alike; nothing else is removed."
  (drover-test-with-backend nil
    (drover-task-test-with-repo
      (let* ((plan (car (drover-task-test-prepare (drover-task-test-plan checkout))))
             (worktree (plist-get plan :worktree))
             (branch (plist-get plan :branch))
             (agents (expand-file-name "agents/" root))
             (gone (expand-file-name "gone/" root))
             (warned nil))
        (drover-task-test-git checkout "worktree" "add" "-q" "--detach" agents)
        (drover-task-test-git checkout "worktree" "add" "-q" "-b" "gone" gone)
        (delete-directory gone t)
        (drover-task-test-commit worktree "started.txt" "started\n" "Started")
        (drover-test-write (expand-file-name "draft.txt" worktree) "draft\n")
        (cl-letf (((symbol-function 'drover-warn) (lambda (&rest args) (push (apply #'format args) warned))))
          ;; Its changes told, nothing done.
          (should (equal (drover-task-test-call #'drover-task-sweep-remove checkout worktree nil)
                         '(:dirty ("draft.txt"))))
          (should (file-exists-p (expand-file-name "draft.txt" worktree)))
          ;; Agreed: kept in a snapshot, its teardown run, removed, its branch kept.
          (let ((outcome (drover-task-test-call #'drover-task-sweep-remove checkout worktree
                                                '(:discard t :teardown ("exit 3")))))
            (should-not (plist-get outcome :failure))
            (should (plist-get outcome :removed))
            (should (string-match-p (format "snapshot refs/drover/snapshots/%s" branch) (plist-get outcome :note)))
            (should (string-match-p (format "branch %s kept" branch) (plist-get outcome :note)))
            (should-not (file-exists-p worktree))
            (should (equal (drover-task-test-git checkout "show" (concat "refs/drover/snapshots/" branch ":draft.txt"))
                           "draft"))
            (should (seq-find (lambda (line) (string-prefix-p "Teardown of" line)) warned))))
        ;; Its directory gone: what Git keeps of it goes, its branch merged deleted.
        (let ((outcome (drover-task-test-call #'drover-task-sweep-remove checkout gone nil)))
          (should (plist-get outcome :removed))
          (should (string-match-p "branch gone deleted" (plist-get outcome :note)))
          (should-not (drover-task-test-worktree checkout gone)))
        ;; Never the main checkout, nor a repository no sweep lists.
        (should (string-match-p "is no worktree of"
                                (plist-get (drover-task-test-call #'drover-task-sweep-remove checkout checkout '(:discard t))
                                           :failure)))
        (should (string-match-p "no repository this host sweeps"
                                (plist-get (drover-task-test-call #'drover-task-sweep-remove root agents '(:discard t))
                                           :failure)))
        (should (file-directory-p agents))))))

(ert-deftest drover-task-test-sweep-list-removes-at-point ()
  "The list of a sweep removes the worktree at point once the user agreed, and lists again."
  (drover-test-with-backend nil
    (drover-task-test-with-repo
      (let ((agents (expand-file-name "agents/" root))
            (asked nil))
        (drover-task-test-git checkout "worktree" "add" "-q" "--detach" agents)
        (cl-letf (((symbol-function 'display-buffer) #'ignore)
                  ((symbol-function 'yes-or-no-p) (lambda (prompt) (push prompt asked) t)))
          (drover-task-sweep)
          (with-current-buffer drover-task--sweep-buffer
            (unwind-protect
                (progn
                  (should (derived-mode-p 'drover-task-sweep-mode))
                  (drover-task-test-wait (lambda () (save-excursion (goto-char (point-min))
                                                                    (search-forward "agents" nil t))))
                  (goto-char (point-min))
                  (search-forward "agents")
                  (should (equal (nth 2 (get-text-property (point) 'drover-task-sweep))
                                 (seq-find (lambda (worktree) (string-suffix-p "agents/" (plist-get worktree :path)))
                                           (cdr (car (plist-get (alist-get nil drover-task--sweep-hosts) :found))))))
                  (let ((inhibit-message t))
                    (drover-task-sweep-remove-at-point))
                  (should (string-match-p "Remove the worktree .*agents" (car asked)))
                  (drover-task-test-wait (lambda () (not (file-exists-p agents))))
                  (should-not (file-exists-p agents))
                  (drover-task-test-wait (lambda () (and (plist-get (alist-get nil drover-task--sweep-hosts) :found)
                                                         (save-excursion (goto-char (point-min))
                                                                         (search-forward "No worktree may go" nil t)))))
                  (goto-char (point-min))
                  (should (search-forward "No worktree may go" nil t))
                  (goto-char (point-min))
                  (should-error (drover-task-sweep-remove-at-point) :type 'user-error))
              (kill-buffer))))))))

(ert-deftest drover-task-test-removal-waits-for-commands ()
  "A worktree is removed only once drover's commands in it ended.
Windows deletes no directory a process works in, as a fan-out's
comparison reading an attempt being discarded."
  (let* ((dir (file-name-as-directory (make-temp-file "drover-unused" t)))
         (inside (expand-file-name "inside/" dir))
         (ended nil)
         (called nil))
    (unwind-protect
        (progn
          (make-directory inside)
          (drover-command-run "test sleep" (list "sh" "-c" "sleep 0.5") (lambda (_) (setq ended (float-time))) inside)
          (should (drover-command-running-in-p dir))
          (should-not (drover-command-running-in-p (expand-file-name "other/" dir)))
          (drover-task--when-unused (directory-file-name dir) (lambda () (setq called (float-time))))
          (should-not called)
          (let ((end (+ (float-time) 20)))
            (while (and (not called) (< (float-time) end))
              (accept-process-output nil 0.05)))
          (should called)
          (should ended)
          (should (>= called ended))
          ;; None running: at once.
          (let ((now nil))
            (drover-task--when-unused dir (lambda () (setq now t)))
            (should now)))
      (delete-directory dir t))))

(provide 'drover-task-test)
;;; drover-task-test.el ends here
