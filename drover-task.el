;;; drover-task.el --- Tasks: Org headings worked on by agents, in worktrees  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: tools, convenience, outlines, vc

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

;; A task is an Org heading, worked on by agent sessions in a place of
;; its own: a Git worktree on a branch of its own (`worktree'), the main
;; checkout of a repository (`in-place'), or a directory (`folder').
;; `drover-task-start', n in `drover-dispatch', starts the task of the
;; heading at point, or continues it: it resolves the repository
;; (DROVER_REPO, inherited, else the repository of the Org file, else
;; asked), makes the worktree from a fresh default branch, copies the
;; ignored files `.worktreeinclude' names, runs the repository's setup
;; visibly, writes DROVER_ properties and a LOGBOOK note on the heading,
;; and starts a session there, whose first prompt links the heading.
;; `drover-task-finish', F, merges the branch or opens a pull request,
;; as the repository's settings say (`drover-task-repositories'), then
;; cleans up: a snapshot of the worktree kept as a ref, the worktree
;; removed, the branch deleted once merged, the sessions archived, the
;; heading marked done on the user's word.  `drover-task-review-how', T,
;; shows how the repository works, as drover read it, and changes it for
;; the task.  `drover-task-sweep', W, lists the worktrees that may go,
;; deleting nothing.
;;
;; Drover keeps no index of tasks: the heading is read when needed,
;; what was read kept in memory until its buffer changes.  A session
;; serves a task when its first prompt links the heading, as tasks
;; start them and `drover-prompt-org-task' did, when it runs in a
;; worktree a task made, whose Git directory says so, or when the user
;; linked it (`drover-task-link-session', I), the one thing drover keeps
;; of tasks in `drover-state-directory'.  `drover-task-mode' has lists
;; show the project of each session's task, its Org category, in a
;; colour of the theme (see `drover-task-palette'), group by task and
;; filter by project.  A task belongs to the host running its sessions:
;; another host starts and finishes it for this one (`drover-remote').

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'org)
(require 'ansi-color)
(require 'ucs-normalize)
(require 'drover-core)
(require 'drover-ui)
(require 'drover-model)
(require 'drover-command)
(require 'drover-task-git)
(require 'drover-task-org)
(require 'drover-task-palette)
(require 'drover-repo)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 54))
  (load "drover-core" nil t))

(declare-function drover-prompt-to-markdown "drover-prompt" (text))
(declare-function drover-prompt-org-task "drover-prompt" ())
(declare-function drover-remote-ask-task "drover-remote" (name request callback &optional seconds))
(declare-function drover-fanout-remote-answer "drover-fanout" (peer message reply))
(declare-function drover-remote-open-started "drover-remote" (name result &optional hidden))
(declare-function drover-remote-goal-task "drover-remote-goal" (name request goal callback))
(declare-function drover-remote-goal-task-start "drover-remote-goal" (peer-name data info plan then))
(declare-function sqlite-select "sqlite.c" (db query &optional values return-type))
(declare-function sqlite-open "sqlite.c" (&optional file readonly disable-trusted-schema))
(declare-function sqlite-close "sqlite.c" (db))
(declare-function sqlite-available-p "sqlite.c" ())
(defvar drover-prompt-remote-functions)
(declare-function drover-opencode-read-first-prompts "drover-opencode" (days))

;;;; Options

(defcustom drover-task-repositories nil
  "Where the repositories tasks work in are, and how the user works in them.
An alist (NAME . PROPERTIES).  NAME is how DROVER_REPO names the
repository, such as \"10gen/secateur\", the same on every host.
PROPERTIES is a plist of the user's own preferences:

 :checkout   Its main checkout: a directory, or an alist (HOST
             . DIRECTORY) of its checkouts by host, `drover-host'.
 :kind       How tasks work in it: `worktree', on a branch of their
             own, the default, or `in-place', in the main checkout.
 :worktrees  A directory its worktrees go under, as CHECKOUT-TOPIC,
             rather than `drover-task-worktree-root'.
 :branch-prefix
             What its branches begin with, such as \"val.leon/\".
 :include    Nil not to copy the ignored files `.worktreeinclude'
             names into new worktrees, which they are by default.

How the repository works is the repository's to say, never this
option's: how finished work lands, where its worktrees go when it
says, the setup of a new worktree and the checks before a push are
read from its AGENTS.md or CLAUDE.md and its conventional files (see
`drover-repo-facts'), and a heading's DROVER_FINISH, DROVER_WORKTREES,
DROVER_SETUP, DROVER_CHECKS, DROVER_TEARDOWN and DROVER_TARGET,
inherited, override them for its tasks (see `drover-task-review-how').
The repository of an Org file not named here is known by its
remote's name, and works in worktrees under the root."
  :type '(alist :key-type (string :tag "Name")
                :value-type (plist :options ((:checkout (choice directory (alist :key-type string :value-type directory)))
                                             (:kind (choice (const worktree) (const in-place)))
                                             (:worktrees directory)
                                             (:branch-prefix string)
                                             (:include boolean))))
  :group 'drover)

(defcustom drover-task-worktree-root "~/local/worktrees/"
  "Where tasks' worktrees go, as REPOSITORY/TOPIC, unless their repository says."
  :type 'directory
  :group 'drover)

(defcustom drover-task-folder-root "~/local/projects/"
  "Where the folders of tasks working in a folder go, unless DROVER_FOLDER says."
  :type 'directory
  :group 'drover)

(defcustom drover-task-fetch-timeout 15
  "Seconds the fetch of a task's base may take, past which it starts from HEAD."
  :type 'number
  :group 'drover)

(defcustom drover-task-setup-timeout 1800
  "Seconds each setup, check or teardown command of a task may take."
  :type 'number
  :group 'drover)

(defcustom drover-task-slug-length 40
  "Characters at most of the name of a task's branch, its key apart."
  :type 'natnum
  :group 'drover)

(defcustom drover-task-harness nil
  "The new session a task starts, an entry of `drover-prompt-new-targets'.
Nil for the first of them installed, as the prompt offers them."
  :type '(choice (const :tag "The prompt's first" nil)
                 (plist :options ((:backend symbol) (:engine symbol) (:feature symbol) (:label string))))
  :group 'drover)

(defcustom drover-task-agent nil
  "The agent a task's sessions run, or nil for the harness's default."
  :type '(choice (const :tag "Default" nil) string)
  :group 'drover)

(defcustom drover-task-prompt-function #'drover-task-prompt
  "Function of a task's plan returning the first prompt of its sessions, in Org.
Its first line links the task's heading, as `[[id:ID][TITLE]]': that
link tells which task a session serves."
  :type 'function
  :group 'drover)

(defcustom drover-task-prompt-days 60
  "Days back the first prompts of OpenCode's sessions are read for their tasks."
  :type 'natnum
  :group 'drover)

(defconst drover-task-links-limit 1000
  "Sessions linked to tasks by hand that drover keeps, those linked last.")

(defconst drover-task--links-version 1
  "Version of the format of the file of the links of sessions to tasks.")

(defconst drover-task-id-regexp
  "\\[\\[id:\\([A-Za-z0-9][A-Za-z0-9_.:-]\\{0,99\\}\\)\\]\\|\\](id:\\([A-Za-z0-9][A-Za-z0-9_.:-]\\{0,99\\}\\))"
  "What a link to a heading looks like in a prompt, in Org or in Markdown.
The first group is the ID in Org, the second in Markdown.")

(defconst drover-task--quote-header-regexp
  "^From .*\\(?:\\]\\]\\|\"\\| line [0-9]+\\):[ \t]*$"
  "A line naming where the quote under it comes from, as drover's prompt writes it.
Such as From agent session [[LINK][TITLE]]:, From buffer NAME line N:
or From [[file:FILE::N][NAME:N]]:, a link, a quoted title or a line
ending it before its colon.  Not the line an agent's prompt begins
with, which ends \", not the user:\": its prompt follows, no quote.")

;;;; Repositories

(defun drover-task-repository (name)
  "Return the entry of `drover-task-repositories' named NAME, or nil."
  (assoc name drover-task-repositories))

(defun drover-task-checkout (entry &optional host)
  "Return the main checkout of the repository of ENTRY on HOST, or nil.
HOST is `drover-host' by default."
  (let* ((checkout (plist-get (cdr entry) :checkout))
         (directory (if (consp checkout)
                        (cdr (assoc (or host drover-host) checkout))
                      checkout)))
    (and (stringp directory) (file-name-as-directory (drover-task-canonical directory)))))

(defun drover-task-repository-of (directory)
  "Return the entry of the repository whose worktree DIRECTORY is in, or nil.
That of `drover-task-repositories' whose checkout here is its main
checkout, else one made for it: named after its remote, of no
settings but its checkout."
  (when-let* ((main (drover-task-git-main-checkout directory)))
    (or (seq-find (lambda (entry) (drover-task-same-file-p (drover-task-checkout entry) main))
                  drover-task-repositories)
        (list (or (drover-task-git-repository-name (drover-task-git-remote-url main))
                  (file-name-nondirectory (directory-file-name main)))
              :checkout (drover-task-canonical main)))))

(defun drover-task--root (setting)
  "Return the directory SETTING names, canonical, or nil when it names none."
  (and (stringp setting) (file-name-as-directory (drover-task-canonical setting))))

;;;; Names

(defun drover-task-slug (title &optional key)
  "Return the name of a task's branch and worktree, of TITLE and its Jira KEY.
Lower case words of ASCII letters and digits, accents dropped, joined by
dashes, `drover-task-slug-length' characters at most cut between words,
after KEY when given."
  (let* ((title (if key
                    (let ((case-fold-search t))
                      (replace-regexp-in-string (regexp-quote key) " " (or title "")))
                  (or title "")))
         ;; Decomposed, a letter's accent is a character of its own, dropped.
         (title (replace-regexp-in-string "[^[:ascii:]]+" "" (downcase (ucs-normalize-NFKD-string title))))
         (words (split-string (replace-regexp-in-string "[^a-z0-9]+" " " title) " " t))
         (slug ""))
    (while (and words (<= (+ (length slug) 1 (length (car words))) drover-task-slug-length))
      (setq slug (if (string-empty-p slug) (car words) (concat slug "-" (car words)))
            words (cdr words)))
    (when (and (string-empty-p slug) words)
      (setq slug (substring (car words) 0 (min (length (car words)) drover-task-slug-length))))
    (progn
      (cond ((and key (string-empty-p slug)) key)
            (key (concat key "-" slug))
            ((string-empty-p slug) "task")
            (t slug)))))

(defun drover-task--worktree-path (entry checkout slug &optional placement)
  "Return where the worktree of SLUG goes, of ENTRY's repository at CHECKOUT.
PLACEMENT `sibling', as the repository says, puts it beside CHECKOUT,
as CHECKOUT-TOPIC; else where the user's settings say."
  (let ((setting (plist-get (cdr entry) :worktrees))
        (name (file-name-nondirectory (directory-file-name checkout))))
    (file-name-as-directory
     (cond
      ((eq placement 'sibling)
       (expand-file-name (concat name "-" slug) (file-name-directory (directory-file-name checkout))))
      ((stringp setting) (expand-file-name slug (expand-file-name name (drover-task-canonical setting))))
      (t (expand-file-name slug (expand-file-name (replace-regexp-in-string "/" "-" (car entry))
                                                  (or (drover-task--root drover-task-worktree-root)
                                                      (drover-task-canonical "~/local/worktrees/")))))))))

;;;; Sessions and tasks

(defvar drover-task--links nil
  "Sessions linked to tasks by hand, a table KEY to (ID . TIME), nil unread.
KEY is the printed engine key of the session, else its key.")

(defvar drover-task--links-warned nil
  "Non-nil once a problem with the file of links was told.")

(defvar drover-task--noted (make-hash-table :test #'equal)
  "Sessions known to serve a task this Emacs session: key to ID.
Those tasks started, whose first prompt links them, and those a search
found; never kept.")

(defvar drover-task--directories (make-hash-table :test #'equal)
  "The task each worktree's Git directory names: GITDIR to (ID . TIME).")

(defvar drover-task--prompts (make-hash-table :test #'eq :weakness 'key)
  "The task the first prompt of each record links, ID or `none', by record.")

(defun drover-task-links-file ()
  "Return the file of the sessions linked to tasks, in `drover-state-directory'."
  (expand-file-name "task-links.eld" drover-state-directory))

(defun drover-task--link-key (session)
  "Return the key SESSION is linked to a task by: its conversation's or its own."
  (format "%S" (or (drover-session-engine-key session) (drover-session-key session))))

(defun drover-task--links ()
  "Return the table of links, read from its file the first time."
  (or drover-task--links
      (let ((table (make-hash-table :test #'equal)))
        (condition-case err
            (dolist (entry (drover-read-data (drover-task-links-file) drover-task--links-version :links))
              (pcase entry
                (`(,(and key (pred stringp)) ,(and id (pred stringp)) ,(and time (pred numberp)))
                 (puthash key (cons id time) table))))
          (error
           (unless drover-task--links-warned
             (setq drover-task--links-warned t)
             (drover-warn "Could not read the sessions linked to tasks: %s" (drover-error-message err)))))
        (setq drover-task--links table))))

(defun drover-task--save-links ()
  "Write the links, the newest `drover-task-links-limit'."
  (let ((entries nil))
    (maphash (lambda (key entry) (push (list key (car entry) (cdr entry)) entries)) (drover-task--links))
    (setq entries (seq-take (sort entries :key #'caddr :reverse t) drover-task-links-limit))
    (condition-case err
        (drover-write-data (drover-task-links-file) "Sessions linked to tasks"
                           drover-task--links-version :links entries)
      (error (drover-warn "Could not keep the sessions linked to tasks: %s" (drover-error-message err))))))

(defun drover-task-link (session id)
  "Link SESSION to the task of ID, or unlink it with a nil ID, and keep it."
  (let ((key (drover-task--link-key session)))
    (if id
        (puthash key (cons id (float-time)) (drover-task--links))
      (remhash key (drover-task--links)))
    (remhash (drover-session-key session) drover-task--noted)
    (drover-task--changed)
    (drover-task--save-links)
    (drover-task--views-changed)))

(defvar drover-task--places nil
  "Where tasks' worktrees go on this host, as (SETTINGS . DIRECTORIES), or nil.
SETTINGS are the options DIRECTORIES were made of.")

(defun drover-task--places ()
  "Return the directories tasks' worktrees go under on this host, canonical.
The root (`drover-task-worktree-root'), each repository's own, and the
directory holding the checkout of each, where a repository may place
its worktrees beside it."
  (let ((settings (list drover-task-repositories drover-task-worktree-root drover-host
                        drover-task-path-aliases)))
    (unless (equal (car drover-task--places) settings)
      (setq drover-task--places
            (cons settings
                  (delete-dups
                   (delq nil
                         (cons (or (drover-task--root drover-task-worktree-root)
                                   (drover-task-canonical "~/local/worktrees/"))
                               (mapcan (lambda (entry)
                                         (let ((setting (plist-get (cdr entry) :worktrees))
                                               (checkout (drover-task-checkout entry)))
                                           ;; Beside the checkout, when its repository says so.
                                           (list (and checkout (file-name-directory (directory-file-name checkout)))
                                                 (and (stringp setting)
                                                      (file-name-as-directory (drover-task-canonical setting))))))
                                       drover-task-repositories)))))))
    (cdr drover-task--places)))

(defun drover-task--directory-id (directory)
  "Return the task the worktree of DIRECTORY serves, as its Git directory says.
Only a directory where tasks' worktrees go is looked at (see
`drover-task--places'): others, such as a network share's, cost no
look at their files."
  (when-let* ((canonical (drover-task-canonical (file-name-as-directory directory)))
              ((seq-some (lambda (place) (string-prefix-p place canonical)) (drover-task--places)))
              (gitdir (drover-git-directory-cached directory))
              ;; A linked worktree's Git directory is in the common one's worktrees/.
              ((string-match-p "/worktrees/[^/]+/\\'" gitdir)))
    (let ((entry (gethash gitdir drover-task--directories))
          (now (float-time)))
      (if (and entry (< (- now (cdr entry)) drover-branch-ttl))
          (car entry)
        (let ((id (let ((file (expand-file-name "drover-task" gitdir)))
                    (and (file-readable-p file)
                         (with-temp-buffer
                           (insert-file-contents file nil 0 512)
                           (and (looking-at "\\([^ \t\n]\\{1,200\\}\\)$") (match-string 1)))))))
          (puthash gitdir (cons id now) drover-task--directories)
          id)))))

(defun drover-task--unquoted (text)
  "Return TEXT without what drover's prompt quotes in it.
A quote is a line naming where it comes from (see
`drover-task--quote-header-regexp'), then a block, fenced in Markdown or
an Org block, else the lines up to a blank one, as items are quoted.  A
block TEXT cuts before its end runs to TEXT's end."
  (if (not (string-match-p drover-task--quote-header-regexp text))
      text
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (re-search-forward drover-task--quote-header-regexp nil t)
        (let ((start (match-beginning 0)))
          (forward-line 1)
          (cond
           ((looking-at "[ \t]*\\(\\(`\\)``+\\|\\(~\\)~~+\\)")
            (let ((close (concat "^[ \t]*" (regexp-quote (match-string 1))
                                 (regexp-quote (or (match-string 2) (match-string 3))) "*[ \t]*$")))
              (forward-line 1)
              (if (re-search-forward close nil t) (forward-line 1) (goto-char (point-max)))))
           ((looking-at "[ \t]*#\\+begin_\\([A-Za-z]+\\)")
            (if (re-search-forward (format "^[ \t]*#\\+end_%s" (regexp-quote (match-string 1))) nil t)
                (forward-line 1)
              (goto-char (point-max))))
           (t (while (and (not (eobp)) (not (looking-at-p "[ \t]*$")))
                (forward-line 1))))
          (delete-region start (point))))
      (buffer-string))))

(defun drover-task-prompt-id (text)
  "Return the ID of the first heading TEXT links, or nil.
Its own words', not those of what it quotes (see
`drover-task--unquoted'): quoting another session's item names that
item's heading, and works on nothing."
  (when (stringp text)
    (let ((text (drover-task--unquoted text)))
      (and (string-match drover-task-id-regexp text)
           (or (match-string 1 text) (match-string 2 text))))))

(defun drover-task--prompt-id (session)
  "Return the task the first prompt of SESSION links, or nil.
Its first prompt is its backend's, or the engine's that records its
conversation, to tell (see `drover-session-first-prompt')."
  (let ((cached (gethash session drover-task--prompts)))
    (if cached
        (and (not (eq cached 'none)) cached)
      (let ((id (drover-task-prompt-id (drover-session-first-prompt session))))
        (puthash session (or id 'none) drover-task--prompts)
        id))))

(defvar drover-task--generation 0
  "A count raised whenever what tells sessions' tasks may have changed.")

(defvar drover-task--ids (make-hash-table :test #'eq :weakness 'key)
  "The task of each record, as (GENERATION . ID), by record.
Views ask for it several times per row as they draw.")

(defvar drover-task-changed-hook nil
  "Hook run once the tasks sessions serve may have changed.
As a session is linked to a task, a task starts one, a worktree's
marker is written or first prompts are read: the records did not
change, which `drover-changed-hook' would tell.  `drover-remote-mode'
tells its peers the tasks of the sessions it serves then.")

(defun drover-task--changed ()
  "Note that the tasks of sessions may have changed, running the hook."
  (cl-incf drover-task--generation)
  (drover-run-hook-reporting 'drover-task-changed-hook))

(defun drover-task-id-of (session)
  "Return the ID of the heading of the task SESSION serves, or nil.
The task the user linked it to, else the one it was found serving this
Emacs session, else, for a session of another host, the one its owner
tells (see `drover-session-task-id'), else the one its worktree serves,
else the one its first prompt links.  Known of each record until
something telling tasks changes (see `drover-task--changed'): a link
made, a session started, a worktree's marker written, first prompts
found."
  (let ((known (gethash session drover-task--ids)))
    (if (eql (car known) drover-task--generation)
        (cdr known)
      (let ((id (or (car (gethash (drover-task--link-key session) (drover-task--links)))
                    (gethash (drover-session-key session) drover-task--noted)
                    (drover-session-task-id session)
                    (when-let* ((directory (drover-session-local-directory session)))
                      (drover-task--directory-id directory))
                    (drover-task--prompt-id session))))
        (puthash session (cons drover-task--generation id) drover-task--ids)
        id))))

(defun drover-task-note-session (key id)
  "Note that the session of KEY serves the task ID, this Emacs session."
  (puthash key id drover-task--noted)
  (drover-task--changed))

;;;; What views show of tasks

(defvar drover-task-mode)

(defvar drover-task--infos (make-hash-table :test #'equal)
  "What was read of each task's heading, by ID and ORIG_ID.
Each value is the plist of `drover-task-org-read' with :view, the task
as views show it, or (:missing TIME) for a heading not found then.")

(defvar drover-task--pending nil
  "IDs of the headings to read again, as views asked, in order.")

(defvar drover-task--timer nil
  "The timer reading pending headings, or nil.")

(defconst drover-task-missing-retry 600
  "Seconds before a heading not found is looked for again.")

(defun drover-task-project-face (project)
  "Return the face of PROJECT, its colour in the theme in force."
  (list :foreground (drover-task-project-color project)))

(defun drover-task--make-view (info)
  "Return the task of INFO as views show it (see `drover-session-task').
A task working in several places tells them, :attempts, an alist
\(NUMBER . DIRECTORY), so that each session shows its attempt."
  (let ((project (plist-get info :category))
        (attempts (plist-get info :attempts)))
    (append (list :id (plist-get info :id)
                  :title (plist-get info :title)
                  :project project
                  :face (and project (drover-task-project-face project)))
            (and (cdr attempts)
                 (list :attempts
                       (delq nil (mapcar (lambda (attempt)
                                           (when-let* ((directory (plist-get attempt :directory)))
                                             (cons (plist-get attempt :number)
                                                   (file-name-as-directory (drover-task-canonical directory)))))
                                         attempts)))))))

(defvar drover-task-attempt-label-function nil
  "Function of a task's ID and an attempt's number returning its label, or nil.
Such as the harness and model the attempt runs; `drover-fanout' sets it.")

(defun drover-task--attempt-view (view session)
  "Return VIEW, a task as views show it, with the attempt SESSION works in.
With :attempt, its number, and :attempt-label, when VIEW tells
several attempts and SESSION works in one of them; else VIEW."
  (let ((directory (drover-session-local-directory session)))
    (if-let* ((attempts (plist-get view :attempts))
              (directory (and directory (file-name-as-directory (drover-task-canonical directory))))
              (attempt (seq-find (lambda (attempt) (string-prefix-p (cdr attempt) directory)) attempts)))
        (append (list :attempt (car attempt)
                      :attempt-label (and drover-task-attempt-label-function
                                          (drover-with-reporting "attempt label"
                                            (funcall drover-task-attempt-label-function
                                                     (plist-get view :id) (car attempt)))))
                view)
      view)))

(defun drover-task--schedule ()
  "Read the pending headings soon, while Emacs is idle."
  (unless (timerp drover-task--timer)
    (setq drover-task--timer (run-with-idle-timer 0.3 nil #'drover-task--read-pending))))

(defun drover-task--want (id)
  "Have the heading of ID read soon."
  (unless (member id drover-task--pending)
    (setq drover-task--pending (append drover-task--pending (list id)))
    (drover-task--schedule)))

(defun drover-task-view (id)
  "Return the task of ID as views show it, from what was read, or nil.
A heading not read, or changed since, is read soon, views then told."
  (let ((info (gethash id drover-task--infos)))
    (cond
     ((null info) (drover-task--want id) nil)
     ((plist-member info :missing)
      (when (> (- (float-time) (plist-get info :missing)) drover-task-missing-retry)
        (drover-task--want id))
      nil)
     (t (unless (drover-task-org-fresh-p info)
          (drover-task--want id))
        (plist-get info :view)))))

(defun drover-task--session-task (session)
  "Return the task SESSION serves as views show it, or nil.
The value of `drover-session-task-function' in `drover-task-mode'.  A
session of a task working in several places tells its attempt (see
`drover-task--attempt-view')."
  (when-let* ((id (drover-task-id-of session))
              (view (drover-task-view id)))
    (drover-task--attempt-view view session)))

(defun drover-task--take (id info)
  "Keep INFO, read of the heading of ID; return non-nil when its view changed."
  (let* ((old (gethash id drover-task--infos))
         (view (drover-task--make-view info))
         (info (plist-put (copy-sequence info) :view view)))
    (dolist (name (delete-dups (delq nil (list id (plist-get info :id) (plist-get info :orig-id)))))
      (puthash name info drover-task--infos))
    (not (equal (plist-get old :view) view))))

(defun drover-task-read (marker &optional id)
  "Read the heading at MARKER, keep what it tells, and return it.
ID is the one it was asked by, perhaps its ORIG_ID."
  (let ((info (drover-task-org-read marker)))
    (when (drover-task--take (or id (plist-get info :id)) info)
      (drover-task--views-changed))
    (gethash (or id (plist-get info :id)) drover-task--infos)))

(defun drover-task-info (id)
  "Return what the heading of ID tells, as `drover-task-org-read' reads it, or nil.
What was read of it, while its buffer did not change since, else read
now: from a buffer visiting its file, or the file the ID locations name
for it (see `drover-task-org-marker').  Nil for a heading found in
neither, which `drover-task-org-find' may look for; one read before and
found no more is looked for with ripgrep, once."
  (let ((info (gethash id drover-task--infos)))
    (if (and info (not (plist-member info :missing)) (drover-task-org-fresh-p info))
        info
      (if-let* ((marker (drover-task-org-marker id)))
          (unwind-protect
              (drover-task-read marker id)
            (set-marker marker nil))
        ;; Read before and found no more, its file closed or its heading
        ;; gone: looked for as a pending one is, not at each call.
        (when (and info (not (plist-member info :missing)))
          (puthash id (list :missing (float-time)) drover-task--infos)
          (drover-task--search id))
        nil))))

(defun drover-task-info-stale-p (id)
  "Return non-nil when the heading of ID was read, and may tell something else now.
Its buffer changed since, or is gone.  A lookup: nothing is read, and a
heading never found, or found no more, is not looked for."
  (let ((info (gethash id drover-task--infos)))
    (and info
         (not (plist-member info :missing))
         (not (drover-task-org-fresh-p info)))))

(defun drover-task-known-info (id)
  "Return what was read of the heading of ID while it still tells it, or nil.
A lookup: nothing is read (see `drover-task-info')."
  (let ((info (gethash id drover-task--infos)))
    (and info
         (not (plist-member info :missing))
         (drover-task-org-fresh-p info)
         info)))

(defconst drover-task-file-retry 10
  "Seconds before pending headings are read again once a file did not answer.")

(defun drover-task--retry ()
  "Read the pending headings soon, from the timer waiting for a file to answer."
  (drover-with-reporting "task headings"
    (setq drover-task--timer nil)
    (drover-task--schedule)))

(defun drover-task--read-pending ()
  "Read the pending headings, for 30 ms at most, then tell views what changed.
From an idle timer: the headings of visited files and of files the ID
locations name are read now, opening their files; another is looked
for with ripgrep, one at a time.  The Org buffers visiting files are
found once for all (see `drover-task-org-with-visited').  A file
signalling `file-error', as one of a network share that stalls does,
keeps its heading pending, read again `drover-task-file-retry' seconds
later, rather than taken for missing."
  (drover-with-reporting "task headings"
    (setq drover-task--timer nil)
    (let ((deadline (+ (float-time) 0.03))
          (changed nil)
          (failed nil)
          (broken nil))
      (drover-task-org-with-visited
        (while (and drover-task--pending (not failed) (< (float-time) deadline))
          (let ((id (car drover-task--pending)))
            (condition-case err
                (let ((marker (drover-task-org-marker id)))
                  (if marker
                      (unwind-protect
                          (when (drover-task--take id (drover-task-org-read marker))
                            (setq changed t))
                        (set-marker marker nil))
                    (puthash id (list :missing (float-time)) drover-task--infos)
                    (drover-task--search id))
                  (setq drover-task--pending (delete id drover-task--pending)))
              (file-error (setq failed t))
              ;; Any other error is the heading's: it is left out, the others read.
              (error (setq drover-task--pending (delete id drover-task--pending))
                     (unless broken (setq broken err)))))))
      (when changed
        (drover-task--views-changed))
      (cond (failed (setq drover-task--timer (run-with-timer drover-task-file-retry nil #'drover-task--retry)))
            (drover-task--pending (drover-task--schedule)))
      (when broken
        (signal (car broken) (cdr broken))))))

(defvar drover-task--searching nil
  "The ID ripgrep looks for now, or nil.")

(defvar drover-task--searches nil
  "IDs waiting for ripgrep, in order.")

(defun drover-task--search (id)
  "Look for the heading of ID in the Org files with ripgrep, one at a time."
  (unless (or (equal id drover-task--searching) (member id drover-task--searches))
    (setq drover-task--searches (append drover-task--searches (list id))))
  (unless drover-task--searching
    (when-let* ((next (pop drover-task--searches)))
      (setq drover-task--searching next)
      (drover-task-org-find
       next
       (lambda (marker)
         (drover-with-reporting "task heading search"
           (setq drover-task--searching nil)
           (when (and marker (drover-task--take next (drover-task-org-read marker)))
             (drover-task--views-changed))
           (when drover-task--searches
             (drover-task--search (pop drover-task--searches)))))))))

(defun drover-task--views-changed ()
  "Have views draw again what they show of tasks."
  (when (and drover-task-mode (fboundp 'drover-view-settings-changed))
    (drover-view-settings-changed)))

(defun drover-task--theme-changed (&rest _)
  "Colour projects anew from the theme now in force, and redraw views."
  (drover-with-reporting "task colours"
    (drover-task-palette-forget)
    (maphash (lambda (id info)
               (unless (plist-member info :missing)
                 (puthash id (plist-put info :view (drover-task--make-view info)) drover-task--infos)))
             drover-task--infos)
    (drover-task--views-changed)))

;;;; Waiting in a command

(defun drover-task--wait (function &optional seconds what)
  "Call FUNCTION with a callback, wait for it in the command, return its value.
SECONDS, 60 by default, past which a `user-error' tells WHAT did not
answer; \\[keyboard-quit] stops waiting.  Timers and processes run
meanwhile."
  (let ((box (list 'waiting))
        (deadline (+ (float-time) (or seconds 60))))
    (funcall function (lambda (value) (setcar box value)))
    (while (and (eq (car box) 'waiting) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (when (eq (car box) 'waiting)
      (user-error "%s did not answer in time" (or what "Git")))
    (car box)))

(defun drover-task--git-now (directory arguments &optional seconds)
  "Run Git with ARGUMENTS in DIRECTORY, waited for; return its result."
  (drover-task--wait (lambda (callback) (drover-task-git directory arguments callback :timeout (or seconds 60)))
                     (+ 5 (or seconds 60))
                     (concat "git " (car arguments))))

;;;; Running commands visibly

(defun drover-task--commands-buffer (title)
  "Return the buffer telling the commands of the task TITLE, emptied."
  (let ((buffer (get-buffer-create (format "*drover task: %s*" (drover-bound-line title 60)))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'special-mode) (special-mode))
      (let ((inhibit-read-only t)) (erase-buffer)))
    buffer))

(defun drover-task--insert (buffer &rest strings)
  "Insert STRINGS at the end of BUFFER, read only."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char (point-max))
          (apply #'insert strings))))))

(defun drover-task-run-commands (commands directory environment buffer callback)
  "Run the shell COMMANDS one after the other in DIRECTORY, telling BUFFER.
ENVIRONMENT is a list of VARIABLE=VALUE more.  Each runs in
`shell-file-name' within `drover-task-setup-timeout' seconds, its output
going to BUFFER as it comes.  CALLBACK gets nil once all succeeded,
else why the first failing did, after which none runs."
  (if (null commands)
      (funcall callback nil)
    (let* ((command (car commands))
           (default-directory (file-name-as-directory directory))
           (process-environment (append environment process-environment))
           (timer nil)
           (process nil))
      (drover-task--insert buffer (propertize (concat "$ " command "\n") 'face 'bold))
      (condition-case err
          (progn
            (setq process
                  (make-process
                   :name "drover-task" :noquery t :connection-type 'pipe
                   :command (list shell-file-name shell-command-switch command)
                   :filter (lambda (_process text)
                             (drover-with-reporting "task commands"
                               (drover-task--insert buffer (ansi-color-apply text))))
                   :sentinel (lambda (process _event)
                               (drover-with-reporting "task commands"
                                 (unless (process-live-p process)
                                   (when timer (cancel-timer timer))
                                   (let ((status (process-exit-status process)))
                                     (if (and (eq (process-status process) 'exit) (zerop status))
                                         (drover-task-run-commands (cdr commands) directory environment
                                                                   buffer callback)
                                       (drover-task--insert buffer (format "[exit %s]\n" status))
                                       (funcall callback (format "%s failed (exit %s)"
                                                                 (drover-bound-line command 80) status)))))))))
            (setq timer (run-at-time drover-task-setup-timeout nil
                                     (lambda ()
                                       (drover-with-reporting "task commands"
                                         (when (process-live-p process)
                                           (drover-task--insert buffer "[timed out]\n")
                                           (delete-process process)))))))
        (error (funcall callback (format "%s did not start: %s" (drover-bound-line command 80)
                                         (drover-error-message err))))))))

(defun drover-task--environment (plan)
  "Return the environment of the commands of PLAN: where, for which task."
  (list (concat "DROVER_ROOT_PATH=" (or (plist-get plan :checkout) ""))
        (concat "DROVER_WORKTREE_PATH=" (or (plist-get plan :directory) ""))
        (concat "DROVER_TASK=" (or (plist-get plan :id) ""))
        (concat "DROVER_TASK_NAME=" (or (plist-get plan :slug) ""))))

;;;; Making a task's place

(defun drover-task--put (context key value)
  "Set KEY of the steps' CONTEXT to VALUE."
  (puthash key value context))

(defun drover-task--get (context key)
  "Return KEY of the steps' CONTEXT."
  (gethash key context))

(defun drover-task--step-fetch (context next)
  "Fetch the target of the plan in CONTEXT, then resolve its base, for NEXT."
  (let* ((checkout (drover-task--get context :checkout))
         (base (drover-task--get context :base-choice))
         (target (drover-task--get context :target)))
    (cl-flet ((resolve (ref note)
                (drover-task-git checkout (list "rev-parse" "--verify" "--quiet" (concat ref "^{commit}"))
                                 (lambda (result)
                                   (if-let* ((sha (and (plist-get result :ok) (drover-task-git-line result))))
                                       (progn (drover-task--put context :base sha)
                                              (drover-task--put context :base-ref ref)
                                              (when note (drover-task--put context :base-note note))
                                              (funcall next nil))
                                     (funcall next (format "no commit %s in %s" ref checkout)))))))
      (cond
       ((and (stringp base) (not (eq base 'fresh)))
        (resolve base nil))
       ((eq base 'head) (resolve "HEAD" nil))
       (t
        (drover-task-git checkout (list "fetch" "--quiet" "--no-tags" "origin" target)
                         (lambda (result)
                           (if (plist-get result :ok)
                               (resolve (concat "origin/" target) nil)
                             (resolve "HEAD" (format "fetching origin failed (%s): based on HEAD"
                                                     (drover-task-git-why result)))))
                         :timeout drover-task-fetch-timeout))))))

(defun drover-task--step-carry (context next)
  "Note the uncommitted changes of CONTEXT's main checkout to carry, for NEXT."
  (if (not (drover-task--get context :carry))
      (funcall next nil)
    (drover-task-git (drover-task--get context :checkout) '("stash" "create" "drover: carried into a task")
                     (lambda (result)
                       (if (plist-get result :ok)
                           (progn (drover-task--put context :carried (drover-task-git-line result))
                                  (funcall next nil))
                         (funcall next (concat "noting the uncommitted changes failed: "
                                               (drover-task-git-why result))))))))

(defun drover-task--step-names (context next)
  "Find a branch and a worktree not taken yet for the plan in CONTEXT, for NEXT."
  (let ((checkout (drover-task--get context :checkout))
        (slug (drover-task--get context :slug))
        (prefix (or (drover-task--get context :branch-prefix) ""))
        (entry (drover-task--get context :entry)))
    (named-let try ((n 1))
      (let* ((name (if (= n 1) slug (format "%s-%d" slug n)))
             (branch (concat prefix name))
             (path (drover-task--worktree-path entry checkout name (drover-task--get context :placement))))
        (if (> n 20)
            (funcall next (format "no free name for %s" slug))
          (drover-task-git checkout (list "rev-parse" "--verify" "--quiet" (concat "refs/heads/" branch))
                           (lambda (result)
                             (if (or (plist-get result :ok) (file-exists-p path))
                                 (try (1+ n))
                               (drover-task--put context :branch branch)
                               (drover-task--put context :worktree path)
                               (drover-task--put context :directory path)
                               (funcall next nil)))))))))

(defun drover-task--step-add (context next)
  "Add the worktree of the plan in CONTEXT, on its new branch, for NEXT."
  (let ((worktree (drover-task--get context :worktree)))
    (make-directory (file-name-directory (directory-file-name worktree)) t)
    (drover-task-git (drover-task--get context :checkout)
                     (list "worktree" "add" "-b" (drover-task--get context :branch)
                           (directory-file-name worktree) (drover-task--get context :base))
                     (lambda (result)
                       (if (not (plist-get result :ok))
                           (funcall next (concat "git worktree add failed: " (drover-task-git-why result)))
                         (drover-task-git-write-marker worktree (drover-task--get context :id) 'running)
                         (drover-task--put context :made t)
                         (funcall next nil)))
                     :timeout 900)))

(defun drover-task--step-lock (context next)
  "Lock the worktree of CONTEXT while its sessions run, for NEXT."
  (drover-task-git (drover-task--get context :checkout)
                   (list "worktree" "lock" "--reason"
                         (drover-bound-line (format "drover: task %s %s" (drover-task--get context :id)
                                                    (drover-task--get context :title))
                                            200)
                         (directory-file-name (drover-task--get context :worktree)))
                   (lambda (result)
                     (unless (plist-get result :ok)
                       (drover-warn "Could not lock %s: %s" (drover-task--get context :worktree)
                                    (drover-task-git-why result)))
                     (funcall next nil))))

(defun drover-task--step-apply-carried (context next)
  "Apply the uncommitted changes carried into the worktree of CONTEXT, for NEXT."
  (if-let* ((stash (drover-task--get context :carried))
            ((not (string-empty-p stash))))
      (drover-task-git (drover-task--get context :worktree) (list "stash" "apply" stash)
                       (lambda (result)
                         (funcall next (unless (plist-get result :ok)
                                         (concat "carrying the uncommitted changes failed: "
                                                 (drover-task-git-why result))))))
    (funcall next nil)))

(defun drover-task--include-patterns (checkout)
  "Return whether CHECKOUT has a .worktreeinclude, the file, or nil."
  (let ((file (expand-file-name ".worktreeinclude" checkout)))
    (and (file-readable-p file) file)))

(defun drover-task--step-include (context next)
  "Copy what `.worktreeinclude' names into the worktree of CONTEXT, for NEXT.
As Claude Code and Codex do: those its patterns, of .gitignore's syntax,
match and Git ignores, in the main checkout, a directory wholly
matched copied whole, nothing overwritten; and of those, only what the
worktree's branch ignores too, so that none may be committed."
  (let* ((checkout (drover-task--get context :checkout))
         (worktree (drover-task--get context :worktree))
         (file (drover-task--include-patterns checkout))
         (properties (cdr (drover-task--get context :entry))))
    (if (or (not file) (and (plist-member properties :include) (not (plist-get properties :include))))
        (funcall next nil)
      (drover-task-git
       checkout (list "ls-files" "--others" "--ignored" "--directory" "--no-empty-directory"
                      (concat "--exclude-from=" file))
       (lambda (result)
         (let ((paths (seq-take (split-string (or (plist-get result :output) "") "\n" t) 500)))
           (if (or (not (plist-get result :ok)) (null paths))
               (funcall next nil)
             (drover-task-git
              worktree (append (list "check-ignore" "--no-index" "--") paths)
              (lambda (ignored)
                (let ((copy (split-string (or (plist-get ignored :output) "") "\n" t))
                      (refused (seq-difference paths (split-string (or (plist-get ignored :output) "") "\n" t))))
                  (when refused
                    (drover-warn "%s: not copied, the task's branch does not ignore them: %s"
                                 (drover-task--get context :title)
                                 (string-join (seq-take refused 5) ", ")))
                  (named-let copy-next ((paths copy))
                    (if (null paths)
                        (funcall next nil)
                      (let* ((path (directory-file-name (car paths)))
                             (target (expand-file-name path worktree)))
                        (if (file-exists-p target)
                            (copy-next (cdr paths))
                          (make-directory (file-name-directory target) t)
                          (drover-task-run
                           checkout (if (file-executable-p "/bin/cp") "/bin/cp" "cp")
                           ;; macOS's own cp clones files on APFS, costing no room.
                           (append (and (eq system-type 'darwin) (file-executable-p "/bin/cp") (list "-c"))
                                   (list "-R" path target))
                           (lambda (copied)
                             (unless (plist-get copied :ok)
                               (drover-warn "Could not copy %s into the worktree: %s" path
                                            (drover-task-git-why copied)))
                             (copy-next (cdr paths)))
                           :timeout drover-task-setup-timeout)))))))))))))))

(defun drover-task--step-submodules (context next)
  "Initialize the submodules of the worktree of CONTEXT, if any, for NEXT."
  (let ((worktree (drover-task--get context :worktree)))
    (if (not (file-exists-p (expand-file-name ".gitmodules" worktree)))
        (funcall next nil)
      (drover-task-git worktree '("submodule" "update" "--init" "--recursive")
                       (lambda (result)
                         (funcall next (unless (plist-get result :ok)
                                         (concat "submodules: " (drover-task-git-why result)))))
                       :timeout drover-task-setup-timeout))))

(defun drover-task--step-setup (context next)
  "Run the setup of the repository in the worktree of CONTEXT, for NEXT.
Visibly unless CONTEXT is hidden, the worktree's marker telling the
outcome; in the buffer of CONTEXT's :commands-title, else its title's."
  (let ((commands (drover-task--get context :setup))
        (worktree (drover-task--get context :worktree)))
    (if (null commands)
        (progn (drover-task-git-write-marker worktree (drover-task--get context :id) 'ok)
               (funcall next nil))
      (let ((buffer (drover-task--commands-buffer (or (drover-task--get context :commands-title)
                                                      (drover-task--get context :title)))))
        (drover-task--put context :buffer buffer)
        (drover-task--insert buffer (format "Setting up %s for %s\n\n" worktree (drover-task--get context :title)))
        (unless (drover-task--get context :hidden)
          (display-buffer buffer '(nil (inhibit-same-window . t))))
        (drover-task-run-commands
         commands worktree (drover-task--environment (drover-task--plan context)) buffer
         (lambda (why)
           (drover-task-git-write-marker worktree (drover-task--get context :id) (if why 'failed 'ok))
           (drover-task--insert buffer (if why (format "\nSetup failed: %s\n" why) "\nSetup done.\n"))
           (funcall next (and why (concat "setup: " why)))))))))

(defun drover-task--plan (context)
  "Return the plan CONTEXT holds, as a plist."
  (let ((plan nil))
    (maphash (lambda (key value) (setq plan (plist-put plan key value))) context)
    plan))

(defun drover-task--context (plan)
  "Return a context of steps holding PLAN, a plist."
  (let ((context (make-hash-table :test #'eq)))
    ;; The first of a key wins, as for `plist-get'.
    (cl-loop for (key value) on plan by #'cddr
             when (eq (gethash key context 'none) 'none) do (puthash key value context))
    context))

(defun drover-task-prepare (plan callback &optional on-made)
  "Make the place PLAN works in, then call CALLBACK with how it went.
PLAN is a plist (see `drover-task--plan-for').  For a worktree: the
target fetched, the base resolved, uncommitted changes noted if
carried, free names found, the worktree added and locked, its marker
written, ON-MADE called with the plan then, the changes carried
applied, the ignored files copied, submodules initialized, the setup
run.  A folder is made if missing.  CALLBACK gets (PLAN . WHY), WHY nil
on success; the plan tells what was made, :made non-nil once the
worktree exists."
  (let ((context (drover-task--context plan)))
    (pcase (plist-get plan :kind)
      ('worktree
       (drover-task-git-steps
        (list #'drover-task--step-fetch #'drover-task--step-carry #'drover-task--step-names
              #'drover-task--step-add #'drover-task--step-lock
              (lambda (context next)
                (when on-made
                  (drover-with-reporting "task made"
                    (funcall on-made (drover-task--plan context))))
                (funcall next nil))
              #'drover-task--step-apply-carried #'drover-task--step-include
              #'drover-task--step-submodules #'drover-task--step-setup)
        context
        (lambda (why) (funcall callback (cons (drover-task--plan context) why)))))
      ('folder
       (let ((directory (plist-get plan :directory)))
         (condition-case err
             (progn (make-directory directory t)
                    (when on-made (funcall on-made plan))
                    (funcall callback (cons plan nil)))
           (error (funcall callback (cons plan (drover-error-message err)))))))
      (_
       (when on-made (funcall on-made plan))
       (funcall callback (cons plan nil))))))

;;;; Starting sessions

(defun drover-task--harness ()
  "Return the new session tasks start, an entry of `drover-prompt-new-targets'."
  (or drover-task-harness
      (car (drover-installed-new-targets))
      (user-error "No new session to start: see `drover-prompt-new-targets'")))

(defun drover-task-prompt (plan)
  "Return the first prompt of the sessions of PLAN, in Org.
Its first line links the task's heading; then where the session works,
and the heading's body."
  (let ((link (format "[[id:%s][%s]]" (plist-get plan :id)
                      (replace-regexp-in-string "[][]" "" (plist-get plan :title))))
        (body (plist-get plan :body)))
    (concat "Work on " link (if-let* ((key (plist-get plan :jira)))
                                (format " (%s)" key)
                              "")
            ".\n\n"
            (pcase (plist-get plan :kind)
              ('worktree
               (format "You work in the worktree %s, on the branch %s, made from %s at %s: commit your work on that branch there, and touch neither the main checkout %s nor its branches.%s"
                       (abbreviate-file-name (plist-get plan :directory)) (plist-get plan :branch)
                       (plist-get plan :base-ref) (substring (or (plist-get plan :base) "") 0
                                                             (min 12 (length (or (plist-get plan :base) ""))))
                       (abbreviate-file-name (or (plist-get plan :checkout) ""))
                       (if (plist-get plan :carried) " The main checkout's uncommitted changes were carried into it." "")))
              ('in-place
               (format "You work in %s, the repository's main checkout." (abbreviate-file-name (plist-get plan :directory))))
              (_ (format "You work in %s." (abbreviate-file-name (plist-get plan :directory)))))
            (if body (concat "\n\nThe task:\n\n" body) ""))))

(defun drover-task-start-session (plan &optional hidden callback)
  "Start a session for PLAN in its directory, sent its first prompt.
Of PLAN's :harness, an entry of `drover-prompt-new-targets', else of
`drover-task--harness', running PLAN's :model, a `drover-model', its
:variant, a symbol, and its :agent, else `drover-task-agent', each the
harness's default when nil; in no window when HIDDEN.  CALLBACK, if
any, gets the session, or a string telling why it did not start.  The
session is noted as serving the task.  PLAN's :prompt-more, Org text,
follows the first prompt, such as what a goal asks (`drover-goal')."
  (let* ((target (or (plist-get plan :harness) (drover-task--harness)))
         (backend (plist-get target :backend))
         (engine (plist-get target :engine))
         (options (list :title (plist-get plan :title)
                        :agent (or (plist-get plan :agent) drover-task-agent)
                        :model (plist-get plan :model)
                        :variant (plist-get plan :variant)))
         (text (concat (funcall drover-task-prompt-function plan)
                       (if-let* ((more (plist-get plan :prompt-more)))
                           (concat "\n\n" more)
                         "")))
         (callback (or callback #'ignore)))
    (when-let* ((feature (plist-get target :feature)))
      (require feature))
    (let ((create (drover-backend-property backend :create)))
      (if (not (and (memq backend (drover-backends)) (functionp create)
                    (memq engine (drover-backend-engines backend))))
          (funcall callback (format "%s starts no %s session" backend engine))
        (let ((started
               (lambda (session)
                 (drover-with-reporting "task session"
                   (drover-task-note-session (drover-session-key session) (plist-get plan :id))
                   (let ((send (drover-backend-property session :send))
                         (markdown (condition-case nil
                                       (progn (require 'drover-prompt) (drover-prompt-to-markdown text))
                                     (error text))))
                     (if (not (functionp send))
                         (funcall callback "its backend takes no prompt")
                       (save-current-buffer
                         (if hidden
                             (save-window-excursion
                               (let ((display-buffer-overriding-action
                                      '(display-buffer-no-window (allow-no-window . t))))
                                 (funcall send session markdown nil)))
                           (funcall send session markdown nil)))
                       (drover-task--views-changed)
                       (funcall callback session))))))
              (failed (lambda (why)
                        (drover-with-reporting "task session"
                          (funcall callback (format "%s" why))))))
          (if hidden
              (save-window-excursion
                (let ((display-buffer-overriding-action '(display-buffer-no-window (allow-no-window . t))))
                  (funcall create (plist-get plan :directory) engine (append options (list :hidden t))
                           started failed)))
            (funcall create (plist-get plan :directory) engine options started failed)))))))

;;;; How a repository works

(defun drover-task--parse-override (key text)
  "Return what TEXT, a heading's override of KEY, means, or `invalid'.
See `drover-task-org-overrides'."
  (let ((word (downcase (string-trim text))))
    (pcase key
      (:finish (pcase word
                 ("merge" 'merge) ("merge-push" 'merge-push) ("pr" 'pr) ((or "none" "nothing") 'none)
                 (_ 'invalid)))
      (:placement (pcase word ("sibling" 'sibling) ((or "default" "root") 'default) (_ 'invalid)))
      (:target (if (string-match-p "\\`[A-Za-z0-9._/-]\\{1,200\\}\\'" (string-trim text)) (string-trim text) 'invalid))
      (_ (drover-repo-split-commands text)))))

(defun drover-task--overrides (raw)
  "Return the overrides RAW, a plist of strings by key, parsed.
One that does not parse is left out."
  (let ((overrides nil))
    (pcase-dolist (`(,key . ,_) (reverse drover-task-org-overrides))
      (when-let* ((text (plist-get raw key)))
        (let ((value (drover-task--parse-override key text)))
          (unless (eq value 'invalid)
            (setq overrides (cons key (cons value overrides)))))))
    overrides))

(defun drover-task--how (facts overrides)
  "Return how a task works, from the FACTS of its repository and OVERRIDES.
FACTS are what `drover-repo-facts' read; OVERRIDES what the task's
heading says, parsed (see `drover-task--overrides').  A plist: :finish,
a method of `drover-repo-finish-methods' or nil, nothing merged;
:placement, `sibling' or nil; :setup, :checks and :teardown, shell
commands; :target, the branch work lands on, or nil for the default;
:how-note, all that in a line (see `drover-task--how-note');
:finish-unknown, why finishing cannot tell how the work lands, or nil
\(see `drover-task--finish-unknown')."
  (cl-flet ((commands (key)
              (if (plist-member overrides key)
                  (plist-get overrides key)
                (mapcar (lambda (item) (plist-get item :command)) (plist-get facts key)))))
    (list :finish (pcase (plist-get overrides :finish)
                    ('none nil)
                    ('nil (plist-get (plist-get facts :finish) :method))
                    (method method))
          :placement (pcase (plist-get overrides :placement)
                       ('default nil)
                       ('nil (plist-get (plist-get facts :placement) :place))
                       (place place))
          :setup (commands :setup)
          :checks (commands :checks)
          :teardown (plist-get overrides :teardown)
          :target (plist-get overrides :target)
          :how-note (drover-task--how-note facts overrides)
          :finish-unknown (drover-task--finish-unknown facts overrides))))

(defconst drover-task--how-note-limit 1500
  "Characters at most of the line telling how a task works.")

(defun drover-task--unread (facts)
  "Return that the instructions FACTS tell of were not read, and why, or nil."
  (when-let* ((why (plist-get facts :note)))
    (format "%s not read: %s" (string-join (plist-get facts :documents) " and ") why)))

(defun drover-task--how-note (facts overrides)
  "Return how a task works, from FACTS and OVERRIDES, as a line for its LOGBOOK.
How its work lands, its setup and its checks, each with the files it
was read from, or the heading; then why the instructions were not
read, if they were not.  See `drover-task--how'."
  (cl-flet ((commands (label key)
              (let* ((given (plist-member overrides key))
                     (items (plist-get (if given overrides facts) key)))
                (concat label " " (if items (drover-repo-join-commands items) "none")
                        (cond (given " (heading)")
                              (items (format " (%s)" (string-join (drover-repo-source-files items) ", ")))
                              (t ""))))))
    (let ((finish (plist-get facts :finish)))
      (drover-bound-line
       (string-join
        (delq nil
              (list (cond ((plist-get overrides :finish)
                           (format "How: finish %s (heading)" (plist-get overrides :finish)))
                          (finish (format "How: finish %s (%s)" (plist-get finish :method)
                                          (string-join (drover-repo-source-files (list finish)) ", ")))
                          ((plist-get facts :note) "How: finish not known")
                          (t "How: finish none, the repository does not say"))
                    (commands "setup" :setup)
                    (commands "checks" :checks)
                    (drover-task--unread facts)))
        "; ")
       drover-task--how-note-limit))))

(defun drover-task--finish-unknown (facts overrides)
  "Return why finishing a task cannot tell how its work lands, a line, or nil.
That is when the instructions FACTS tell of were not read and the
heading's OVERRIDES do not say it: finishing would clean the task up
unmerged, or push work that passed other checks than prescribed."
  (when-let* ((unread (drover-task--unread facts))
              (missing (cond ((not (plist-get overrides :finish)) "DROVER_FINISH")
                             ((and (eq (plist-get overrides :finish) 'merge-push)
                                   (not (plist-member overrides :checks)))
                              "DROVER_CHECKS"))))
    (format "%s; finish it again, or give %s on its heading" unread missing)))

(defconst drover-task--finish-labels
  '((merge-push . "merged into the main branch here, checked, then pushed")
    (merge . "merged into the main branch here, not pushed")
    (pr . "a pull request, which people merge"))
  "How finished work lands, in words, by method.")

(defun drover-task--describe-how (facts overrides)
  "Return how the repository of FACTS works, with OVERRIDES, as lines to review."
  (let ((heading "the task's heading"))
    (string-join
     (delq nil
           (list
            (format "Finish: %s — %s"
                    (let ((method (plist-get (drover-task--how facts overrides) :finish)))
                      (or (alist-get method drover-task--finish-labels) "nothing merged"))
                    (cond ((plist-get overrides :finish) heading)
                          ((plist-get facts :finish) (plist-get (plist-get facts :finish) :source))
                          (t "the repository does not say")))
            (format "Worktrees: %s — %s"
                    (if (plist-get (drover-task--how facts overrides) :placement)
                        "beside the checkout, as CHECKOUT-TOPIC"
                      "where your settings put them")
                    (cond ((plist-get overrides :placement) heading)
                          ((plist-get facts :placement) (plist-get (plist-get facts :placement) :source))
                          (t "the repository does not say")))
            (concat "Setup of a new worktree:\n"
                    (if (plist-member overrides :setup)
                        (drover-repo-describe (mapcar (lambda (command) (list :command command :source heading))
                                                      (plist-get overrides :setup)))
                      (drover-repo-describe (plist-get facts :setup))))
            (concat "Checks:\n"
                    (if (plist-member overrides :checks)
                        (drover-repo-describe (mapcar (lambda (command) (list :command command :source heading))
                                                      (plist-get overrides :checks)))
                      (drover-repo-describe (plist-get facts :checks))))
            (and (plist-get facts :note) (concat "Note: " (plist-get facts :note)))))
     "\n")))

(defun drover-task--review-how (marker info facts)
  "Show the user how the repository of FACTS works, for the task at MARKER.
INFO is what was read of the heading.  What the user changes is
written on the heading, as its DROVER_ properties, for this task and
those below it, until the user is done."
  (let ((choice nil))
    (while (not (equal choice "Done"))
      (let* ((overrides (drover-task--overrides (plist-get info :overrides)))
             (how (drover-task--how facts overrides))
             (write (lambda (property value)
                      (drover-task-org-write marker (list (cons property value)))
                      (setq info (if-let* ((id (plist-get info :id)))
                                     (drover-task-read marker id)
                                   (drover-task-org-read marker))))))
        (setq choice (completing-read
                      (format "How %s works, as %s says:\n%s\n> " (plist-get facts :key)
                              (if (plist-get facts :documents)
                                  (string-join (plist-get facts :documents) " and ")
                                "its conventional files")
                              (drover-task--describe-how facts overrides))
                      '("Done" "Finish otherwise for this task" "Worktrees otherwise for this task"
                        "Setup otherwise for this task" "Checks otherwise for this task"
                        "Read the instructions again")
                      nil t nil nil "Done"))
        (pcase choice
          ("Finish otherwise for this task"
           (funcall write "DROVER_FINISH"
                    (completing-read "Finish: " '("merge-push" "merge" "pr" "none") nil t)))
          ("Worktrees otherwise for this task"
           (funcall write "DROVER_WORKTREES" (completing-read "Worktrees: " '("sibling" "default") nil t)))
          ("Setup otherwise for this task"
           (funcall write "DROVER_SETUP"
                    (let ((text (read-string "Setup, joined by &&, or none: "
                                             (drover-repo-join-commands (plist-get how :setup)))))
                      (if (string-blank-p text) "true" text))))
          ("Checks otherwise for this task"
           (funcall write "DROVER_CHECKS"
                    (let ((text (read-string "Checks, joined by &&, or none: "
                                             (drover-repo-join-commands (plist-get how :checks)))))
                      (if (string-blank-p text) "true" text))))
          ("Read the instructions again"
           (setq facts (drover-repo-facts-now (plist-get facts :root) t))))))))

(defun drover-task-how (info directory)
  "Return how the task INFO tells of works, in DIRECTORY's repository.
Read from the repository, waited for (see `drover-repo-facts'), the
heading's overrides over it.  See `drover-task--how' for the value."
  (drover-task--how (drover-repo-facts-now directory)
                    (drover-task--overrides (plist-get info :overrides))))

(defconst drover-task--wire-overrides
  '((:finish . :finish-method) (:placement . :placement) (:setup . :setup-commands)
    (:checks . :check-commands) (:teardown . :teardown-commands) (:target . :target))
  "The keys of the overrides of a heading in requests to other hosts.")

(defun drover-task--request-overrides (info keys)
  "Return the overrides of KEYS INFO's heading gives, as a request carries them."
  (mapcan (lambda (key)
            (list (alist-get key drover-task--wire-overrides)
                  (or (plist-get (plist-get info :overrides) key) :false)))
          keys))

(defun drover-task--message-overrides (message)
  "Return the overrides MESSAGE, a peer's request, carries, parsed and bounded."
  (let ((raw nil))
    (pcase-dolist (`(,key . ,wire) drover-task--wire-overrides)
      (when-let* ((text (drover-task--remote-string (plist-get message wire) 2000)))
        (setq raw (cons key (cons text raw)))))
    (drover-task--overrides raw)))

;;;; Planning a start

(defun drover-task--heading-marker ()
  "Return a marker at the heading of the Org task point refers to, or signal.
An agenda entry, a link to a heading, or the heading point is on or
under (see `drover-task-org-at-point'), never one of a refused file."
  (let* ((marker (drover-task-org-heading-marker))
         (buffer (marker-buffer marker)))
    (when (drover-task-org-refused-p (buffer-file-name (or (buffer-base-buffer buffer) buffer)))
      (user-error "Tasks are not read from this file: see `drover-task-refused-files'"))
    marker))

(defun drover-task--ensure-id (marker)
  "Return the ID of the heading at MARKER, made and saved if it has none."
  (require 'org-id)
  (with-current-buffer (marker-buffer marker)
    (or (org-entry-get marker "ID")
        (let ((clean (not (buffer-modified-p))))
          (prog1 (org-with-point-at marker (org-id-get-create))
            (when (and clean buffer-file-name)
              (drover-task-org--save (current-buffer))))))))

(defun drover-task--read-kind (choices default)
  "Read how a task works, among CHOICES, symbols, DEFAULT first."
  (intern (completing-read (format "Work in (default %s): " default)
                           (mapcar #'symbol-name choices) nil t nil nil (symbol-name default))))

(defun drover-task--hosts ()
  "Return the hosts a task may start on, as (LABEL . NAME), this one's nil."
  (cons (cons (format "%s (this host)" drover-host) nil)
        (and drover-prompt-remote-functions
             (mapcar (lambda (host) (cons (cdr host) (car host)))
                     (funcall (plist-get drover-prompt-remote-functions :hosts))))))

(defun drover-task--resolve-repository (info marker ask)
  "Return the repository of the task of INFO at MARKER, an entry, or `folder'.
DROVER_REPO, inherited, names it, one asked for among several; else the
repository of the heading's file; else a folder the heading names;
else it is asked, among `drover-task-repositories' and a folder, and
saved as DROVER_REPO on the heading if the user wishes.  With ASK, the
choice among several is always asked."
  (let* ((repos (plist-get info :repos))
         (file (plist-get info :file))
         (name (cond ((cdr repos)
                      (completing-read "Repository: " repos nil t nil nil (car repos)))
                     (repos (car repos)))))
    (cond
     (name (or (drover-task-repository name)
               (user-error "No repository %s in `drover-task-repositories'" name)))
     ((and file (not ask) (drover-task-repository-of (file-name-directory file))))
     ((and (plist-get info :folder) (not ask)) 'folder)
     (t
      (let* ((names (mapcar #'car drover-task-repositories))
             (own (and file (drover-task-repository-of (file-name-directory file))))
             (folder "A folder")
             (choices (append (and own (list (car own))) names (list folder)))
             (choice (completing-read "Work on this task in: " (delete-dups choices) nil t nil nil
                                      (car choices))))
        (cond
         ((equal choice folder) 'folder)
         ((and own (equal choice (car own))) own)
         (t (prog1 (drover-task-repository choice)
              (when (y-or-n-p (format "Save DROVER_REPO %s on this heading? " choice))
                (drover-task-org-write marker (list (cons "DROVER_REPO" choice))))))))))))

(defun drover-task--plan-for (marker ask)
  "Return the plan starting the task at MARKER, asking what is left to decide.
With ASK, as with a prefix argument, how it works, on which host and
from which base are asked too."
  (let* ((id (drover-task--ensure-id marker))
         (info (drover-task-read marker id))
         (repository (drover-task--resolve-repository info marker ask))
         (host (when ask
                 (let ((hosts (drover-task--hosts)))
                   (when (cdr hosts)
                     (cdr (assoc (completing-read "Host: " (mapcar #'car hosts) nil t nil nil (caar hosts))
                                 hosts))))))
         (plan (list :id (plist-get info :id) :title (plist-get info :title) :jira (plist-get info :jira)
                     :category (plist-get info :category)
                     :body (with-current-buffer (marker-buffer marker)
                             (org-with-point-at marker (drover-task-org-body)))
                     :slug (drover-task-slug (plist-get info :title) (plist-get info :jira))
                     :host host)))
    (if (eq repository 'folder)
        (let ((folder (or (and (not ask) (plist-get info :folder))
                          (file-name-as-directory
                           (read-directory-name "Folder: " nil
                                                (or (plist-get info :folder)
                                                    (expand-file-name (plist-get plan :slug)
                                                                      (drover-task--root drover-task-folder-root))))))))
          (when (and host (not (plist-get info :folder)))
            (user-error "A task in a folder starts on this host"))
          (append (list :kind 'folder :directory (drover-task-canonical folder)) plan))
      (let* ((entry repository)
             (properties (cdr entry))
             (kind (or (plist-get info :kind) (plist-get properties :kind) 'worktree))
             (kind (if ask (drover-task--read-kind '(worktree in-place) kind) kind))
             (checkout (and (null host) (drover-task-checkout entry))))
        (when (and (null host) (not (and checkout (file-directory-p checkout))))
          (user-error "No checkout of %s on this host: see `drover-task-repositories'" (car entry)))
        (let* ((how (and checkout (drover-task-how info checkout)))
               (target (or (plist-get how :target)
                           (and checkout (drover-git-default-branch checkout t))
                           "main"))
               (base (if (and ask (eq kind 'worktree))
                         (let ((choice (completing-read
                                        "Base: " (list (format "origin/%s, fetched" target) "HEAD" "A branch…")
                                        nil t nil nil (format "origin/%s, fetched" target))))
                           (cond ((equal choice "HEAD") 'head)
                                 ((equal choice "A branch…") (read-string "Branch or commit: "))
                                 (t 'fresh)))
                       'fresh))
               (carry (and ask (eq kind 'worktree) (y-or-n-p "Carry the main checkout's uncommitted changes? "))))
          (append (list :kind kind :repo (car entry) :entry entry :checkout checkout :target target
                        :branch-prefix (or (plist-get properties :branch-prefix) "")
                        :base-choice base :carry carry
                        :directory (and (eq kind 'in-place) checkout)
                        :finish (plist-get how :finish) :placement (plist-get how :placement)
                        :setup (plist-get how :setup) :checks (plist-get how :checks)
                        :teardown (plist-get how :teardown) :how-note (plist-get how :how-note))
                  (list :overrides (plist-get info :overrides))
                  plan))))))

;;;; Starting

(defun drover-task-attempt-properties (plan &optional host number)
  "Return the properties of the heading telling the place of PLAN, run on HOST.
Those of the attempt NUMBER, the first by default, end in its suffix
\(see `drover-task-org-attempt-suffix')."
  (let ((suffix (drover-task-org-attempt-suffix (or number 1))))
    (mapcar (lambda (property) (cons (concat (car property) suffix) (cdr property)))
            (if (eq (plist-get plan :kind) 'worktree)
                (list (cons "DROVER_WORKTREE" (abbreviate-file-name (plist-get plan :worktree)))
                      (cons "DROVER_BRANCH" (plist-get plan :branch))
                      (cons "DROVER_BASE" (plist-get plan :base))
                      (cons "DROVER_ATTEMPT_REPO" (plist-get plan :repo))
                      (cons "DROVER_HOST" (or host drover-host)))
              (list (cons "DROVER_DIRECTORY" (abbreviate-file-name (plist-get plan :directory)))
                    (cons "DROVER_ATTEMPT_REPO" (plist-get plan :repo))
                    (cons "DROVER_HOST" (or host drover-host)))))))

(defun drover-task--attempt-properties (plan &optional host)
  "Return the properties of the heading telling the place of PLAN, run on HOST."
  (drover-task-attempt-properties plan host))

(defconst drover-task-attempt-property-names
  '("DROVER_WORKTREE" "DROVER_DIRECTORY" "DROVER_BRANCH" "DROVER_BASE" "DROVER_HOST" "DROVER_ATTEMPT_REPO"
    "DROVER_PR")
  "The properties telling an attempt's place, without the suffix of its number.")

(defun drover-task--made-note (plan &optional host)
  "Return the LOGBOOK note telling where PLAN works, on HOST."
  (if (eq (plist-get plan :kind) 'worktree)
      (format "Worktree %s on branch %s, from %s at %s, on %s%s."
              (abbreviate-file-name (plist-get plan :worktree)) (plist-get plan :branch)
              (plist-get plan :base-ref) (substring (plist-get plan :base) 0 (min 12 (length (plist-get plan :base))))
              (or host drover-host)
              (if-let* ((note (plist-get plan :base-note))) (concat "; " note) ""))
    (format "Working in %s, on %s." (abbreviate-file-name (plist-get plan :directory)) (or host drover-host))))

(defun drover-task--with-how-note (note plan)
  "Return NOTE, on the worktree of PLAN, and how PLAN's repository works.
A task in place or in a folder has no setup, nor anything to merge:
NOTE is all there is to tell."
  (if-let* ((how (and (eq (plist-get plan :kind) 'worktree) (plist-get plan :how-note))))
      (format "%s\n%s." note how)
    note))

(defun drover-task--start-note (plan &optional host)
  "Return the LOGBOOK note telling where and how PLAN works, on HOST."
  (drover-task--with-how-note (drover-task--made-note plan host) plan))

(defun drover-task--start-here (marker plan &optional before-session)
  "Start PLAN, the task at MARKER, here: its place, then a session there.
BEFORE-SESSION, if any, is called with PLAN and a function of a plan
starting the session, once the place is made and set up: it may call
that function later, with the plan completed, or never."
  (let ((title (plist-get plan :title)))
    (message "Starting %s…" title)
    (drover-task-prepare
     plan
     (lambda (outcome)
       (drover-with-reporting "task start"
         (pcase-let ((`(,plan . ,why) outcome))
           (cond
            ((and why (not (plist-get plan :made)) (eq (plist-get plan :kind) 'worktree))
             (drover-warn "Task %s did not start: %s" title why))
            (why
             (drover-task-org-write marker nil (format "Setup failed: %s" why))
             (drover-warn "Task %s: %s; no session started: fix it, then %s continues"
                          title why (substitute-command-keys "\\[drover-task-start]"))
             (when-let* ((buffer (plist-get plan :buffer)))
               (display-buffer buffer)))
            (t
             (let ((start
                    (lambda (plan)
                      (drover-task-start-session
                       plan nil
                       (lambda (session)
                         (drover-with-reporting "task start"
                           (if (stringp session)
                               (drover-warn "Task %s: no session started: %s" title session)
                             (drover-message "Task %s started in %s" title
                                             (abbreviate-file-name (plist-get plan :directory))))))))))
               (if before-session
                   (funcall before-session plan start)
                 (funcall start plan))))))))
     (lambda (plan)
       (drover-task-org-write marker (drover-task--attempt-properties plan)
                              (drover-task--start-note plan))
       (drover-task-read marker)))))

(defun drover-task-start-heading (marker before-session &optional plan goal)
  "Start the task of the heading at MARKER, calling BEFORE-SESSION first.
Its place is PLAN, else planned as `drover-task-start' plans it, asking
what is left to decide, then made; BEFORE-SESSION is called as
`drover-task--start-here' says, before its session starts.  A task its
plan places on another host is started there, its session under GOAL,
the properties of `drover-goal-start', when given, BEFORE-SESSION not
called: that host makes its place, and runs its goal."
  (let ((plan (or plan (drover-task--plan-for marker nil))))
    (if (plist-get plan :host)
        (drover-task--start-there marker plan goal)
      (drover-task--start-here marker plan before-session))))

(defun drover-task-attempt-plan (marker info)
  "Return the plan of the place the task INFO tells of, at MARKER, works in.
Asked among several; nil when it works nowhere yet.  The plan is that
of `drover-task-start-session', with the heading's body."
  (when-let* ((attempt (drover-task--attempt-here info)))
    (append (drover-task--plan-of-attempt info attempt)
            (list :body (with-current-buffer (marker-buffer marker)
                          (org-with-point-at marker (drover-task-org-body)))))))

(defun drover-task--start-there (marker plan &optional goal)
  "Have the host of PLAN start the task at MARKER: its place, a session.
With GOAL, the properties of `drover-goal-start', the session starts
under that goal, which the host runs (see `drover-remote-goal')."
  (require 'drover-remote)
  (let ((host (plist-get plan :host))
        (title (plist-get plan :title)))
    (message "Starting %s on %s…" title host)
    (drover-task--ask-there host (drover-task--start-request plan) goal
                            (lambda (reply error)
                              (drover-task--started-there marker plan host reply error goal)))))

(defun drover-task--start-request (plan)
  "Return the request having the host of PLAN start its task."
  (append
   (list :kind "start" :task (plist-get plan :id) :title (plist-get plan :title)
         :repo (plist-get plan :repo) :mode (symbol-name (plist-get plan :kind))
         :slug (plist-get plan :slug) :jira (or (plist-get plan :jira) :false)
         :base (let ((base (plist-get plan :base-choice)))
                 (if (stringp base) base (symbol-name (or base 'fresh))))
         :carry (if (plist-get plan :carry) t :false)
         :body (or (plist-get plan :body) :false))
   (drover-task--request-agent plan)
   (drover-task--request-overrides plan '(:finish :placement :setup :checks :target))))

(defun drover-task--request-agent (plan)
  "Return the agent PLAN's session runs, as a request carries it, or nil.
Only a plan naming one carries it."
  (when-let* ((agent (plist-get plan :agent)))
    (list :agent agent)))

(defun drover-task--session-request (plan)
  "Return the request having the host of PLAN start a session in its place."
  (append
   (list :kind "session" :task (plist-get plan :id) :title (plist-get plan :title)
         :repo (plist-get plan :repo) :worktree (or (plist-get plan :worktree) :false)
         :in-place (if (eq (plist-get plan :kind) 'in-place) t :false)
         :branch (or (plist-get plan :branch) :false) :jira (or (plist-get plan :jira) :false)
         :slug (plist-get plan :slug)
         :body (or (plist-get plan :body) :false))
   (drover-task--request-agent plan)))

(defun drover-task--ask-there (host request goal callback)
  "Ask HOST REQUEST about a task, its session under GOAL if any, for CALLBACK.
GOAL holds the properties of `drover-goal-start'.  CALLBACK gets (REPLY
ERROR) once."
  (if goal
      (progn
        (require 'drover-remote-goal)
        (drover-remote-goal-task host request goal callback))
    (drover-remote-ask-task host request callback (+ drover-task-setup-timeout 120))))

(defun drover-task--note-started-there (marker plan host reply error)
  "Note what HOST answered, REPLY or ERROR, of the task PLAN at MARKER it starts.
Where it works goes on the heading, and its session is noted as the
task's.  Return a plist: :failure, why it did not start, ERROR when the
host did not answer; else :key, its session's key here, or nil when
the answer names none; and with either, :directory and :branch, where
it works there, and :how-note, how its repository works there, when
the answer tells."
  (let* ((field (lambda (key) (drover-task--remote-string (and (listp reply) (plist-get reply key)) 1024)))
         (made (or (funcall field :worktree) (funcall field :directory)))
         (how (drover-bound-line (and (listp reply) (plist-get reply :how)) drover-task--how-note-limit))
         (place (list :directory made :branch (funcall field :branch) :how-note how)))
    (when made
      (let ((there (list :kind (plist-get plan :kind) :worktree (funcall field :worktree)
                         :directory (funcall field :directory) :branch (funcall field :branch)
                         :base (or (funcall field :base) "") :base-ref (or (funcall field :base-ref) "its base")
                         :repo (plist-get plan :repo) :how-note how)))
        (drover-task-org-write marker (drover-task--attempt-properties there host)
                               (drover-task--start-note there host))
        (drover-task-read marker)))
    (cond
     (error (append (list :failure error) place))
     ((funcall field :failure)
      (append (list :failure (drover-bound-line (funcall field :failure))) place))
     (t
      (let ((key (when-let* ((key (plist-get reply :key))
                             ((and (vectorp key) (length= key 2)
                                   (stringp (aref key 0))
                                   (string-match-p "\\`[a-z][a-z0-9-]\\{0,40\\}\\'" (aref key 0))
                                   (or (stringp (aref key 1)) (integerp (aref key 1))))))
                   (cons (intern (concat "remote:" host)) (cons (intern (aref key 0)) (aref key 1))))))
        (when key
          (drover-task-note-session key (plist-get plan :id)))
        (append (list :key key) place))))))

(defun drover-task--started-there (marker plan host reply error goal)
  "Tell what HOST answered, REPLY or ERROR, of the task PLAN at MARKER it starts.
Noted as `drover-task--note-started-there' notes it; GOAL, non-nil,
tells the session runs under a goal there."
  (drover-with-reporting "task start"
    (let ((title (plist-get plan :title))
          (outcome (drover-task--note-started-there marker plan host reply error)))
      (cond
       (error (drover-warn "Task %s did not start on %s: %s" title host error))
       ((plist-get outcome :failure)
        (drover-warn "Task %s on %s: %s" title host (plist-get outcome :failure)))
       (t (drover-message "Task %s started on %s%s" title host (if goal ", under a goal it runs" "")))))))

;;;###autoload
(defun drover-task-start (&optional ask)
  "Start the task of the Org heading point refers to, or continue it.
That is an agenda entry, a link to a heading, or the heading point is
on or under (see `drover-task-org-at-point').  A heading whose task
works somewhere already continues: one of its sessions opens, or a new
one starts there.  Otherwise its place is made (see
`drover-task-prepare') and a session started there, sent a prompt
linking the heading.  With a prefix argument ASK, how it works, on which
host and from which base are asked.  From a session serving a task, in
a list or its buffer, point on no link to a heading, that task
continues.  `drover-prompt-org-task' only writes a prompt for the task."
  (interactive "P")
  (drover-start)
  (if (drover-task-org-here-p)
      (let* ((marker (drover-task--heading-marker))
             (id (org-entry-get marker "ID"))
             (info (and id (drover-task-read marker id))))
        (if (and info (plist-get info :attempts) (not ask))
            (drover-task--continue marker info)
          (let ((plan (drover-task--plan-for marker ask)))
            (if (plist-get plan :host)
                (drover-task--start-there marker plan)
              (drover-task--start-here marker plan)))))
    (let* ((session (drover-session-at-point))
           (id (or (drover-task-id-of session) (user-error "This session serves no task")))
           (marker (or (drover-task-org-marker id) (user-error "The heading of task %s is not found" id))))
      (drover-task--continue marker (drover-task-read marker id)))))

;;;; Continuing

(defun drover-task-sessions (info &optional all)
  "Return the live sessions serving the task INFO tells of, most recent first.
With ALL, every session drover knows that serves it: after the live
ones, those archived and the older ones, most recent first too, as
`drover-known-sessions' tells them all.  A session its backend archived
is among them once the archived sessions were fetched (see
`drover-keep-fetched')."
  (let* ((ids (delq nil (list (plist-get info :id) (plist-get info :orig-id))))
         (live (drover-sessions))
         (recent (lambda (sessions)
                   (sort (seq-filter (lambda (session) (member (drover-task-id-of session) ids)) sessions)
                         :key (lambda (session) (- (or (drover-session-updated session) 0)))))))
    (append (funcall recent live)
            (and all (funcall recent (seq-difference (drover-known-sessions live t) live #'eq))))))

(defun drover-task--attempt-here (info)
  "Return the attempt of INFO to act on, asked among several."
  (let ((attempts (plist-get info :attempts)))
    (if (cdr attempts)
        (let ((choice (completing-read "Attempt: " (mapcar (lambda (attempt) (plist-get attempt :directory)) attempts)
                                       nil t)))
          (seq-find (lambda (attempt) (equal (plist-get attempt :directory) choice)) attempts))
      (car attempts))))

(defun drover-task--plan-of-attempt (info attempt)
  "Return the plan of the task INFO tells of, working as ATTEMPT does.
The places of an attempt of another host are named as that host names
them, never as this host's file names."
  (let* ((entry (drover-task-repository (plist-get attempt :repo)))
         (checkout (and entry (drover-task-checkout entry)))
         (here (let ((host (plist-get attempt :host))) (or (null host) (drover-host-local-p host))))
         (place (lambda (path)
                  (cond ((not path) nil)
                        (here (file-name-as-directory (drover-task-canonical path)))
                        ((string-suffix-p "/" path) path)
                        (t (concat path "/"))))))
    (list :id (plist-get info :id) :title (plist-get info :title) :jira (plist-get info :jira)
          :slug (drover-task-slug (plist-get info :title) (plist-get info :jira))
          :target (or (plist-get (drover-task--overrides (plist-get info :overrides)) :target)
                      (and checkout (file-directory-p checkout) (drover-git-default-branch checkout t))
                      "main")
          :overrides (plist-get info :overrides)
          :kind (if (plist-get attempt :worktree) 'worktree
                  (if entry 'in-place 'folder))
          :repo (plist-get attempt :repo) :entry entry
          :checkout checkout
          :directory (funcall place (plist-get attempt :directory))
          :worktree (funcall place (plist-get attempt :worktree))
          :branch (plist-get attempt :branch) :base (plist-get attempt :base)
          :base-ref (or (plist-get attempt :branch) "its base")
          :host (plist-get attempt :host) :pr (plist-get attempt :pr))))

(defun drover-task--continue (marker info)
  "Continue the task INFO tells of, at MARKER: open a session, or start one."
  (let* ((attempt (drover-task--attempt-here info))
         (plan (append (drover-task--plan-of-attempt info attempt)
                       (list :body (with-current-buffer (marker-buffer marker)
                                     (org-with-point-at marker (drover-task-org-body))))))
         (host (plist-get plan :host))
         (here (or (null host) (equal host drover-host)))
         (sessions (drover-task-sessions info))
         (new (format "New session in %s" (abbreviate-file-name (or (plist-get plan :directory) "?"))))
         (setup "Run the setup again, then start a session")
         (missing (and here (plist-get plan :directory) (not (file-directory-p (plist-get plan :directory)))))
         (marker-info (and here (not missing) (plist-get plan :worktree)
                           (drover-task-git-read-marker (plist-get plan :worktree))))
         (choices (append (mapcar (lambda (session)
                                    (cons (format "Open %s" (drover-session-display-title session)) session))
                                  sessions)
                          (list (cons new 'new))
                          (and (eq (plist-get marker-info :setup) 'failed) (list (cons setup 'setup)))))
         (choice (if missing
                     (if (y-or-n-p (format "%s is gone: make it again from its branch %s? "
                                           (plist-get plan :directory) (plist-get plan :branch)))
                         'recreate
                       (user-error "Task %s left as it is" (plist-get info :title)))
                   (cdr (assoc (completing-read (format "Task %s: " (plist-get info :title))
                                                (mapcar #'car choices) nil t nil nil (caar choices))
                               choices)))))
    (pcase choice
      ((pred drover-session-p) (drover-open choice))
      ('new
       (if here
           (drover-task-start-session plan nil
                                      (lambda (session)
                                        (when (stringp session)
                                          (drover-warn "No session started for %s: %s" (plist-get info :title) session))))
         (drover-task--remote-session plan)))
      ('setup
       (let ((context (drover-task--context (drover-task--with-how info plan))))
         (drover-task-git-steps (list #'drover-task--step-setup) context
                                (lambda (why)
                                  (drover-with-reporting "task setup"
                                    (if why
                                        (drover-warn "Task %s: %s" (plist-get info :title) why)
                                      (drover-task-start-session plan)))))))
      ('recreate (drover-task--recreate marker (drover-task--with-how info plan))))))

(defun drover-task--recreate (marker plan)
  "Make the worktree of PLAN, the task at MARKER, again from its branch."
  (let ((worktree (plist-get plan :worktree))
        (checkout (plist-get plan :checkout)))
    (unless (and checkout (file-directory-p checkout))
      (user-error "No checkout of %s on this host" (plist-get plan :repo)))
    (drover-task-git checkout (list "worktree" "add" "--force" (directory-file-name worktree) (plist-get plan :branch))
                     (lambda (result)
                       (drover-with-reporting "task recreate"
                         (if (not (plist-get result :ok))
                             (drover-warn "Could not make %s again: %s" worktree (drover-task-git-why result))
                           (drover-task-git-write-marker worktree (plist-get plan :id) 'running)
                           (drover-task-org-write marker nil (drover-task--with-how-note
                                                              (format "Worktree %s made again from %s."
                                                                      (abbreviate-file-name worktree)
                                                                      (plist-get plan :branch))
                                                              plan))
                           (let ((context (drover-task--context plan)))
                             (drover-task-git-steps (list #'drover-task--step-lock #'drover-task--step-include
                                                          #'drover-task--step-submodules #'drover-task--step-setup)
                                                    context
                                                    (lambda (why)
                                                      (drover-with-reporting "task recreate"
                                                        (if why
                                                            (drover-warn "Task %s: %s" (plist-get plan :title) why)
                                                          (drover-task-start-session plan)))))))))
                     :timeout 900)))

(defun drover-task--remote-session (plan)
  "Start a new session of PLAN on its host, in its directory there."
  (require 'drover-remote)
  (let* ((host (plist-get plan :host))
         (target (or (seq-find (lambda (target) (equal (plist-get target :host) host))
                               (funcall (plist-get drover-prompt-remote-functions :targets) 5))
                     (user-error "%s starts no session for this host" host)))
         (text (funcall drover-task-prompt-function plan))
         (result (funcall (plist-get drover-prompt-remote-functions :start)
                          host target (plist-get plan :directory)
                          (progn (require 'drover-prompt) (drover-prompt-to-markdown text))
                          (list :title (plist-get plan :title) :agent drover-task-agent)
                          #'ignore)))
    (when-let* ((key (plist-get result :key)))
      (drover-task-note-session (cons (intern (concat "remote:" host)) key) (plist-get plan :id))
      (drover-remote-open-started host result))))

;;;; The agent of a session

(defun drover-task--plan-engine (plan)
  "Return the engine the session of PLAN runs: its harness's, else the default's."
  (plist-get (or (plist-get plan :harness) (drover-task--harness)) :engine))

(defun drover-task--agent-refusal (plan callback)
  "Call CALLBACK with why the session of PLAN cannot run its :agent, or with nil.
A line naming the agents its harness offers where it works: its
directory, else its repository's checkout, before its worktree is made.
Nil without an :agent, or when its harness cannot tell its agents.
Nothing is waited for (see `drover-engine-agents-later')."
  (let ((agent (plist-get plan :agent))
        (directory (or (plist-get plan :directory) (plist-get plan :checkout))))
    (if (not (and agent directory))
        (funcall callback nil)
      (let ((engine (drover-task--plan-engine plan)))
        (drover-engine-agents-later
         engine directory
         (lambda (names)
           (funcall callback (drover-agent-refusal agent engine directory names))))))))

;;;; Starting for a caller nobody watches

;; An agent starts a task as the user does on its heading (see
;; `drover-anvil'), but nothing may show, ask nor wait: what the heading
;; and the caller leave open is refused, naming what is missing and the
;; values that work, and each step answers through a callback.

(defun drover-task--once (callback)
  "Return a function calling CALLBACK with its argument, the first time only."
  (let ((called nil))
    (lambda (result)
      (unless called
        (setq called t)
        (funcall callback result)))))

(define-error 'drover-task-refused "The task cannot start as asked")

(defconst drover-task--refusal-length 1000
  "Characters at most of a refusal, which names the values that work.")

(defun drover-task--refuse (format-string &rest arguments)
  "Refuse to start a task, as FORMAT-STRING and ARGUMENTS tell.
What is told names what is missing and the values that work, so it is
told whole, on a line of `drover-task--refusal-length' characters at
most, where an error's report is cut short."
  (signal 'drover-task-refused
          (list (drover-bound-line (replace-regexp-in-string "[\n\r]+" " " (apply #'format-message format-string arguments))
                                   drover-task--refusal-length))))

(defmacro drover-task--quietly (callback &rest body)
  "Run BODY showing nothing and asking nothing, an error told to CALLBACK.
CALLBACK then gets (:failure WHY), a refusal's WHY whole (see
`drover-task--refuse').  For the steps of `drover-task-start-quietly',
which run from processes and timers."
  (declare (indent 1) (debug t))
  (let ((err (make-symbol "err")))
    `(condition-case ,err
         (drover-quietly ,@body)
       (drover-task-refused (funcall ,callback (list :failure (cadr ,err))))
       (error (funcall ,callback (list :failure (drover-error-message ,err)))))))

(defun drover-task--repository-choices ()
  "Return how a refusal names the repositories a task may work in, or nil."
  (when drover-task-repositories
    (concat "repo, one of " (mapconcat #'car drover-task-repositories ", "))))

(defun drover-task--checkout-hosts (entry)
  "Return the hosts where the repository of ENTRY has a checkout, by its settings."
  (let ((checkout (plist-get (cdr entry) :checkout)))
    (and (consp checkout)
         (seq-filter #'stringp (mapcar #'car-safe checkout)))))

(defun drover-task--repository-unasked (info directory)
  "Return the repository of the task INFO tells of, an entry, or `folder'.
As `drover-task--resolve-repository' finds it, asking nothing:
DIRECTORY, the folder the caller gives, makes it a folder's; else
DROVER_REPO, inherited, names it; else it is the repository of the
heading's file; else a folder the heading names.  Refuse, naming what
is missing and the values that work, when that leaves a choice (see
`drover-task--refuse')."
  (let ((repos (plist-get info :repos))
        (file (plist-get info :file))
        (choices (drover-task--repository-choices)))
    (cond
     (directory 'folder)
     ((cdr repos)
      (drover-task--refuse "The heading names several repositories: give repo, one of %s" (string-join repos ", ")))
     (repos
      (or (drover-task-repository (car repos))
          (drover-task--refuse "The heading names the repository %s, which `drover-task-repositories' does not: give %s"
                      (car repos) (or choices "directory, the folder it works in"))))
     ((and file (drover-task-repository-of (file-name-directory file))))
     ((plist-get info :folder) 'folder)
     (t (drover-task--refuse "The heading names neither a repository nor a folder: give %sdirectory, the folder it works in"
                    (if choices (concat choices ", or ") ""))))))

(defun drover-task--plan-unasked (marker info directory host)
  "Return the plan starting the task INFO tells of, at MARKER, asking nothing.
DIRECTORY is the folder the caller gives, or nil, HOST the peer starting
it, or nil for this host.  As `drover-task--plan-for' plans it without a
prefix argument, but for how its repository works, which
`drover-task--plan-how' adds.  Refuse, naming what is missing and the
values that work, when a choice is left (see `drover-task--refuse')."
  (let* ((repository (drover-task--repository-unasked info directory))
         (plan (list :id (plist-get info :id) :title (plist-get info :title) :jira (plist-get info :jira)
                     :category (plist-get info :category)
                     :body (with-current-buffer (marker-buffer marker)
                             (org-with-point-at marker (drover-task-org-body)))
                     :slug (drover-task-slug (plist-get info :title) (plist-get info :jira))
                     :host host)))
    (if (eq repository 'folder)
        (progn
          (when host
            (drover-task--refuse "A task in a folder starts on this host: leave host out"))
          (append (list :kind 'folder
                        :directory (file-name-as-directory
                                    (drover-task-canonical (or directory (plist-get info :folder)))))
                  plan))
      (let* ((entry repository)
             (properties (cdr entry))
             (kind (or (plist-get info :kind) (plist-get properties :kind) 'worktree))
             (checkout (and (null host) (drover-task-checkout entry))))
        (unless (memq kind '(worktree in-place))
          (drover-task--refuse "DROVER_KIND is %s: a task of a repository works in a worktree or in-place" kind))
        (when (and (null host) (not (and checkout (file-directory-p checkout))))
          (drover-task--refuse "No checkout of %s on this host: %s" (car entry)
                      (if-let* ((hosts (drover-task--checkout-hosts entry)))
                          (concat "give host, one of " (string-join hosts ", "))
                        "see `drover-task-repositories'")))
        (append (list :kind kind :repo (car entry) :entry entry :checkout checkout
                      :branch-prefix (or (plist-get properties :branch-prefix) "")
                      :base-choice 'fresh :carry nil
                      :directory (and (eq kind 'in-place) checkout)
                      :overrides (plist-get info :overrides))
                plan)))))

(defun drover-task--plan-how (plan info callback)
  "Call CALLBACK with PLAN, of the task of INFO, and how its repository works.
Read in its checkout here, never waited for (see `drover-repo-facts').
CALLBACK gets the plan, or a string: why it cannot start.  A plan
without a checkout here, a folder's or another host's, is given as it
is, with its target."
  (let ((checkout (plist-get plan :checkout)))
    (cond
     ((eq (plist-get plan :kind) 'folder) (funcall callback plan))
     ((not checkout) (funcall callback (append (list :target "main") plan)))
     (t
      (drover-repo-facts
       checkout
       (lambda (facts)
         (drover-with-reporting "task start"
           (funcall
            callback
            (condition-case err
                (let ((how (drover-task--how facts (drover-task--overrides (plist-get info :overrides)))))
                  (append (list :target (or (plist-get how :target) (drover-git-default-branch checkout t) "main")
                                :finish (plist-get how :finish) :placement (plist-get how :placement)
                                :setup (plist-get how :setup) :checks (plist-get how :checks)
                                :teardown (plist-get how :teardown) :how-note (plist-get how :how-note))
                          plan))
              (error (drover-error-message err)))))))))))

(defun drover-task--started-plist (outcome plan session &optional note)
  "Return what `drover-task-start-quietly' answers for SESSION started for PLAN.
OUTCOME is `started' or `continued', NOTE a line more, or nil."
  (list :outcome outcome :session session
        :id (plist-get plan :id) :title (plist-get plan :title)
        :directory (plist-get plan :directory)
        :branch (or (plist-get plan :branch) (drover-session-branch session))
        :note note))

(defun drover-task--start-unshown (marker plan callback)
  "Start PLAN, the task at MARKER, here, in no window; then call CALLBACK.
As `drover-task--start-here' starts it, its setup's buffer and its
session undisplayed.  CALLBACK gets what `drover-task-start-quietly'
answers."
  (let ((unwritten nil))
    (drover-task-prepare
     (append (list :hidden t) plan)
     (lambda (outcome)
       (drover-task--quietly callback
         (pcase-let ((`(,plan . ,why) outcome))
           (cond
            ((and why (not (plist-get plan :made)) (eq (plist-get plan :kind) 'worktree))
             (funcall callback (list :failure why)))
            ;; A heading not telling its place would get another at the next start.
            (unwritten
             (funcall callback
                      (list :failure (format "its place, %s, is made, but its heading could not be written: %s"
                                             (abbreviate-file-name (plist-get plan :directory)) unwritten)
                            :directory (plist-get plan :directory) :branch (plist-get plan :branch))))
            (why
             (drover-task-org-write marker nil (format "Setup failed: %s" why))
             (funcall callback
                      (list :failure (format "%s; no session started: its place, %s, stays, and starting the task again starts a session there"
                                             why (abbreviate-file-name (plist-get plan :directory)))
                            :directory (plist-get plan :directory) :branch (plist-get plan :branch))))
            (t
             (drover-task-start-session
              plan t
              (lambda (session)
                (funcall callback
                         (if (stringp session)
                             (list :failure (concat "its place is made, but no session started: " session)
                                   :directory (plist-get plan :directory) :branch (plist-get plan :branch))
                           (drover-task--started-plist 'started plan session
                                                       (and (eq (plist-get plan :kind) 'worktree)
                                                            (plist-get plan :how-note))))))))))))
     (lambda (plan)
       (condition-case err
           (drover-quietly
             (drover-task-org-write marker (drover-task--attempt-properties plan)
                                    (drover-task--start-note plan))
             (drover-task-read marker))
         (error (setq unwritten (drover-error-message err))))))))

(defun drover-task--same-place-p (a b)
  "Return non-nil when A and B name one directory, of this host or another."
  (and (stringp a) (stringp b)
       (or (equal (directory-file-name a) (directory-file-name b))
           (ignore-errors (drover-task-same-file-p a b)))))

(defun drover-task--attempt-unasked (info directory)
  "Return the attempt of INFO to continue, asking nothing.
The one it has; of several, the one working in DIRECTORY, else refuse,
naming them (see `drover-task--refuse')."
  (let ((attempts (plist-get info :attempts)))
    (cond
     ((null (cdr attempts)) (car attempts))
     ((and directory
           (seq-find (lambda (attempt) (drover-task--same-place-p (plist-get attempt :directory) directory))
                     attempts)))
     (t (drover-task--refuse "The task works in several places: give directory, one of %s"
                    (mapconcat (lambda (attempt) (plist-get attempt :directory)) attempts ", "))))))

(defun drover-task--continue-unshown (marker info directory agent callback)
  "Start another session in the place of the task INFO tells of, at MARKER.
In no window, on the host the place is on; DIRECTORY names the place
among several, and AGENT the agent the session runs, or nil for the
harness's default.  CALLBACK gets what `drover-task-start-quietly'
answers."
  (let* ((attempt (drover-task--attempt-unasked info directory))
         (plan (append (and agent (list :agent agent))
                       (drover-task--plan-of-attempt info attempt)
                       (list :body (with-current-buffer (marker-buffer marker)
                                     (org-with-point-at marker (drover-task-org-body))))))
         (host (plist-get plan :host))
         (place (plist-get plan :directory)))
    (cond
     ((not (or (null host) (drover-host-local-p host)))
      (drover-task--ask-quietly marker plan host (drover-task--session-request plan) 'continued callback))
     ((not (and place (file-directory-p place)))
      (drover-task--refuse "Its place, %s, is gone: `drover-task-start' in Emacs makes it again from its branch %s"
                  (if place (abbreviate-file-name place) "none") (or (plist-get plan :branch) "none")))
     (t
      (let ((failed (and (plist-get plan :worktree)
                         (eq (plist-get (drover-task-git-read-marker (plist-get plan :worktree)) :setup) 'failed))))
        (drover-task--agent-refusal
         plan
         (lambda (why)
           (drover-task--quietly callback
             (if why
                 (funcall callback (list :failure (concat why "; no session started")))
               (drover-task-start-session
                plan t
                (lambda (session)
                  (funcall callback
                           (if (stringp session)
                               (list :failure (concat "no session started: " session))
                             (drover-task--started-plist
                              'continued plan session
                              (and failed "The setup of its worktree failed when it was made: run it again there")))))))))))))))

(defun drover-task--ask-quietly (marker plan host request outcome callback)
  "Ask HOST REQUEST about the task PLAN at MARKER, then call CALLBACK.
REQUEST starts it there, or a session in its place; OUTCOME is `started'
or `continued'.  Nothing is waited for.  CALLBACK gets what
`drover-task-start-quietly' answers, its session named by :key, its key
here, which this host may not list yet."
  (require 'drover-remote)
  (drover-remote-ask-task
   host request
   (lambda (reply error)
     (drover-task--quietly callback
       (let ((noted (drover-task--note-started-there marker plan host reply error)))
         (funcall callback
                  (cond
                   ((plist-get noted :failure)
                    (list :failure (format "%s: %s" host (plist-get noted :failure))
                          :directory (plist-get noted :directory) :branch (plist-get noted :branch)))
                   ((not (plist-get noted :key))
                    (list :failure (format "%s told no session it started" host)
                          :directory (plist-get noted :directory) :branch (plist-get noted :branch)))
                   (t (list :outcome outcome :key (plist-get noted :key) :host host
                            :id (plist-get plan :id) :title (plist-get plan :title)
                            :directory (or (plist-get noted :directory) (plist-get plan :directory))
                            :branch (or (plist-get noted :branch) (plist-get plan :branch))
                            :note (plist-get noted :how-note))))))))
   (+ drover-task-setup-timeout 120)))

(defun drover-task-start-host (info choices)
  "Return the host a session of the task INFO tells of starts on, as CHOICES ask.
As `drover-task-start-quietly' chooses it, CHOICES being its own: a
task working somewhere already continues on the host of its place, the
one CHOICES's :directory names among several, else refused (see
`drover-task--refuse'); another starts on CHOICES's :host.  A peer's
name, or nil for this host."
  (let ((host (if (plist-get info :attempts)
                  (plist-get (drover-task--attempt-unasked info (plist-get choices :directory)) :host)
                (plist-get choices :host))))
    (and host (not (drover-host-local-p host)) host)))

(defun drover-task-start-quietly (marker choices callback)
  "Start the task of the heading at MARKER, or continue it, asking nothing.
As `drover-task-start' does on the heading, for a caller nobody watches,
such as an agent: nothing shows, nothing asks and nothing waits.
CHOICES is a plist of what the caller chooses: :repo, a name of
`drover-task-repositories', written on the heading as DROVER_REPO
first; :directory, the folder of a task working in a folder, written as
DROVER_FOLDER, or, for a task working in several places, the one to
continue in; :host, the peer starting it, nil for this host; :agent,
the agent its session runs, nil for `drover-task-agent', else the
harness's default.

A task working somewhere already continues: another session starts in
its place, on the host it is on, nothing written.  Otherwise its place
is made and a session started there, sent a prompt linking the heading.
What the heading and CHOICES leave open is refused, never asked:
several repositories, neither a repository nor a folder.  So is an
agent its harness does not offer where it works, those it offers named,
before its place is made (see `drover-task--agent-refusal'); the host
starting it tells of its own.

CALLBACK is called once, perhaps before this returns, with a plist:
\(:failure WHY), WHY naming what is missing and the values that work,
with :directory and :branch when its place was made all the same; else
:outcome, `started' or `continued', :session, its session, or for one
of another host :key, its key here, and :host, then :id and :title, the
task's, :directory and :branch, where it works, and :note, a line more
or nil, such as how the repository of a new worktree works."
  (let ((callback (drover-task--once callback))
        (repo (plist-get choices :repo))
        (directory (plist-get choices :directory))
        (host (plist-get choices :host))
        (agent (plist-get choices :agent)))
    (drover-task--quietly callback
      (let* ((id (drover-task--ensure-id marker))
             (info (drover-task-read marker id)))
        (if (plist-get info :attempts)
            (drover-task--continue-unshown marker info directory agent callback)
          (when (and repo directory)
            (drover-task--refuse "Give repo or directory, not both: a task works in a repository or in a folder"))
          (when (and repo (not (drover-task-repository repo)))
            (drover-task--refuse "No repository %s in `drover-task-repositories': give %s" repo
                        (or (drover-task--repository-choices) "directory, the folder it works in")))
          (when (or repo directory)
            (drover-task-org-write marker (if repo
                                              (list (cons "DROVER_REPO" repo))
                                            (list (cons "DROVER_FOLDER" (abbreviate-file-name directory)))))
            (setq info (drover-task-read marker id)))
          (let ((plan (append (and agent (list :agent agent))
                              (drover-task--plan-unasked marker info directory host))))
            (drover-task--plan-how
             plan info
             (lambda (plan)
               (drover-task--quietly callback
                 (cond
                  ((stringp plan) (funcall callback (list :failure plan)))
                  ((plist-get plan :host)
                   (drover-task--ask-quietly marker plan (plist-get plan :host)
                                             (drover-task--start-request plan) 'started callback))
                  (t
                   (drover-task--agent-refusal
                    plan
                    (lambda (why)
                      (drover-task--quietly callback
                        (if why
                            (funcall callback (list :failure (concat why "; nothing started")))
                          (drover-task--start-unshown marker plan callback))))))))))))))))

;;;; Reviewing how a task works

;;;###autoload
(defun drover-task-review-how ()
  "Show how the repository of the task point refers to works, to change it.
The task is that of the Org heading point refers to (see
`drover-task-org-at-point'), else of the session at point.  What drover
read of the repository shows with where it read it: how finished work
lands, where worktrees go, the setup and the checks.  A change is
written on the heading, as its DROVER_ properties, for this task and
those below it.  Starting a task asks none of it, and notes it in the
heading's LOGBOOK."
  (interactive)
  (drover-start)
  (pcase-let* ((`(,marker . ,info)
                (if (drover-task-org-here-p)
                    (let ((marker (drover-task--heading-marker)))
                      (cons marker (drover-task-org-read marker)))
                  (drover-task--finish-context)))
               (repository (or (drover-task-repository (plist-get (car (plist-get info :attempts)) :repo))
                               (drover-task--resolve-repository info marker nil)))
               (_ (when (eq repository 'folder)
                    (user-error "Task %s works in a folder, of no repository" (plist-get info :title))))
               (checkout (drover-task-checkout repository)))
    (unless (and checkout (file-directory-p checkout))
      (user-error "No checkout of %s on this host: see `drover-task-repositories'" (car repository)))
    ;; Asking for the repository may have written it on the heading.
    (drover-task--review-how marker (drover-task-org-read marker) (drover-repo-facts-now checkout))))

;;;; Finishing

(defun drover-task--finish-context ()
  "Return the task to finish here, as (MARKER . INFO), or signal.
The task of the Org heading point refers to (see
`drover-task-org-here-p'), else of the session at point."
  (if (drover-task-org-here-p)
      (let* ((marker (drover-task--heading-marker))
             (id (or (org-entry-get marker "ID") (user-error "This heading is no task"))))
        (cons marker (drover-task-read marker id)))
    (let* ((session (drover-session-at-point))
           (id (or (drover-task-id-of session) (user-error "This session serves no task")))
           (marker (or (drover-task-org-marker id)
                       (user-error "The heading of task %s is not found: visit its file" id))))
      (cons marker (drover-task-read marker id)))))

(defun drover-task--snapshot-name (plan)
  "Return the ref the snapshot of PLAN's worktree goes to.
PLAN's :snapshot-ref, else one named after its branch."
  (or (plist-get plan :snapshot-ref)
      (concat "refs/drover/snapshots/"
              (replace-regexp-in-string "[^A-Za-z0-9._/-]" "-" (or (plist-get plan :branch) (plist-get plan :slug) "task")))))

;;;###autoload
(defun drover-task-finish ()
  "Finish the task of the heading point refers to, or of the session at point.
The Org heading of an agenda entry, of a link, or the one point is on
or under (see `drover-task-org-at-point').  As its repository's
settings say (:finish of `drover-task-repositories'): its branch
merged into the target in the main checkout, `merge'; merged,
checked and pushed, `merge-push'; pushed and a pull request opened,
`pr', the task cleaned up once the pull request is merged, when
finished again.  Conflicts are looked for first, and stop it.  Then the
task is cleaned up: a snapshot of its worktree kept as a ref, its
teardown run, the worktree unlocked and removed, its branch deleted
once merged, its sessions archived, and the heading marked done if you
said so.  What would be lost, uncommitted changes, is asked about once,
first.  A task of another host is finished by that host."
  (interactive)
  (drover-start)
  (pcase-let* ((`(,marker . ,info) (drover-task--finish-context))
               (_ (when (cdr (plist-get info :attempts))
                    (user-error "Task %s has %d attempts: keep one first (%s)" (plist-get info :title)
                                (length (plist-get info :attempts))
                                (substitute-command-keys "\\[drover-fanout]"))))
               (attempt (or (drover-task--attempt-here info)
                            (user-error "Task %s works nowhere" (plist-get info :title))))
               (plan (drover-task--plan-of-attempt info attempt))
               (host (plist-get plan :host)))
    (if (and host (not (equal host drover-host)))
        (drover-task--finish-there marker info plan)
      (drover-task--finish-here marker info plan))))

(defun drover-task--dirty-files (worktree)
  "Return the files of WORKTREE with uncommitted changes, waited for."
  (let ((result (drover-task--git-now worktree '("status" "--porcelain=v1" "--untracked-files=all"))))
    (unless (plist-get result :ok)
      (user-error "Git status failed in %s: %s" worktree (drover-task-git-why result)))
    (drover-task-git-parse-status (plist-get result :output))))

(defun drover-task--pr-state (plan)
  "Return the state of PLAN's pull request, a plist (:state :head), waited for."
  (let ((result (drover-task--wait
                 (lambda (callback)
                   (drover-task-run (plist-get plan :worktree) drover-task-gh-program
                                    (list "pr" "view" (plist-get plan :pr) "--json" "state,headRefOid")
                                    callback :timeout 30))
                 40 "gh pr view")))
    (unless (plist-get result :ok)
      (user-error "The pull request's state is unknown: %s" (drover-task-git-why result)))
    (let ((data (json-parse-string (plist-get result :output) :object-type 'plist)))
      (list :state (plist-get data :state) :head (plist-get data :headRefOid)))))

(defun drover-task--with-how (info plan)
  "Return PLAN, the task INFO tells of, with how its repository works.
Read in its main checkout (see `drover-task-how'); PLAN alone without a
checkout here."
  (let ((checkout (plist-get plan :checkout)))
    (if (not (and checkout (file-directory-p checkout)))
        plan
      (let ((how (drover-task-how info checkout)))
        (append (list :finish (plist-get how :finish) :placement (plist-get how :placement)
                      :setup (plist-get how :setup) :checks (plist-get how :checks)
                      :teardown (plist-get how :teardown) :how-note (plist-get how :how-note)
                      :finish-unknown (plist-get how :finish-unknown))
                plan)))))

(defun drover-task--finish-here (marker info plan)
  "Finish PLAN, the task INFO tells of at MARKER, on this host."
  (let* ((title (plist-get info :title))
         (plan (drover-task--with-how info plan))
         (method (and (plist-get plan :worktree) (plist-get plan :finish)))
         (worktree (plist-get plan :worktree))
         (exists (and worktree (file-directory-p worktree)))
         (_ (when-let* ((why (and exists (plist-get plan :finish-unknown))))
              (user-error "Task %s left as it is: %s" title why)))
         (pr-state (and (eq method 'pr) (plist-get plan :pr) exists (drover-task--pr-state plan)))
         (cleanup (or (not (eq method 'pr))
                      (and pr-state (not (equal (plist-get pr-state :state) "OPEN")))))
         (_ (when (and pr-state (equal (plist-get pr-state :state) "OPEN"))
              (user-error "%s's pull request is still open: %s" title (plist-get plan :pr))))
         (_ (when (and pr-state (equal (plist-get pr-state :state) "CLOSED")
                       (not (y-or-n-p (format "%s's pull request was closed unmerged: clean the task up (a snapshot stays)? "
                                              title))))
              (user-error "Task %s left as it is" title)))
         (dirty (and exists cleanup (drover-task--dirty-files worktree)))
         (_ (when (and dirty
                       (not (yes-or-no-p
                             (format "%s has uncommitted changes: %s%s.  They go to %s, then the worktree goes: finish? "
                                     (abbreviate-file-name worktree)
                                     (string-join (seq-take dirty 5) ", ")
                                     (if (> (length dirty) 5) (format " and %d more" (- (length dirty) 5)) "")
                                     (drover-task--snapshot-name plan)))))
              (user-error "Task %s left as it is" title)))
         (done (and cleanup (not (plist-get info :done))
                    (y-or-n-p (format "Then mark %s %s? " title
                                      (with-current-buffer (marker-buffer marker)
                                        (if (member "DONE" org-done-keywords) "DONE" (car org-done-keywords)))))))
         (plan (append (list :dirty dirty :pr-state pr-state :mark-done done :method method
                             :cleanup cleanup :exists exists)
                       plan)))
    (message "Finishing %s…" title)
    (drover-task-finish-plan
     plan nil
     (lambda (outcome)
       (drover-with-reporting "task finish"
         (drover-task--finished marker info plan outcome))))))

(defun drover-task--finished (marker info plan outcome)
  "Note on the heading at MARKER how PLAN, the task of INFO, ended: OUTCOME.
OUTCOME is a plist: :failure, why it stopped; :note, what was done;
:pr, a pull request opened; :removed, non-nil once its worktree went."
  (let ((title (plist-get info :title)))
    (cond
     ((plist-get outcome :failure)
      (when-let* ((note (plist-get outcome :note)))
        (drover-task-org-write marker nil note))
      (drover-warn "Task %s not finished: %s" title (plist-get outcome :failure)))
     ((plist-get outcome :pr)
      (drover-task-org-write marker (list (cons "DROVER_PR" (plist-get outcome :pr)))
                             (format "Pull request %s opened." (plist-get outcome :pr)))
      (drover-task-read marker)
      (drover-message "Task %s: pull request %s; finish it again once merged" title (plist-get outcome :pr)))
     (t
      (drover-task-org-write marker
                             (mapcar (lambda (name) (cons name nil)) drover-task-attempt-property-names)
                             (plist-get outcome :note))
      (let ((sessions (drover-task-sessions info)))
        (when sessions
          (drover-archive sessions)))
      (when (plist-get plan :mark-done)
        (drover-task-org-mark-done marker))
      (drover-task-read marker)
      (drover-message "Task %s finished: %s" title (or (plist-get outcome :note) "done"))))))

(defun drover-task--merge-message (plan)
  "Return the message of the merge of PLAN's branch."
  (format "Merge %s: %s%s" (plist-get plan :branch) (plist-get plan :title)
          (if-let* ((key (plist-get plan :jira))) (format " (%s)" key) "")))

(defun drover-task--step-target-checked-out (context next)
  "Check the main checkout of CONTEXT is on its target branch, for NEXT."
  (drover-task-git (drover-task--get context :checkout) '("symbolic-ref" "--quiet" "--short" "HEAD")
                   (lambda (result)
                     (let ((branch (drover-task-git-line result))
                           (target (drover-task--get context :target)))
                       (funcall next (unless (equal branch target)
                                       (format "the main checkout %s is on %s, not %s"
                                               (abbreviate-file-name (drover-task--get context :checkout))
                                               (or branch "no branch") target)))))))

(defun drover-task--step-update-target (context next)
  "Fetch the target of CONTEXT, fast-forward the main checkout to it, for NEXT.
A target ahead of origin stays as it is, its commits pushed with the
merge."
  (let ((checkout (drover-task--get context :checkout))
        (target (drover-task--get context :target)))
    (drover-task-git checkout (list "fetch" "--quiet" "--no-tags" "origin" target)
                     (lambda (result)
                       (if (not (plist-get result :ok))
                           (funcall next (concat "fetching origin failed: " (drover-task-git-why result)))
                         (drover-task-git checkout (list "merge" "--ff-only" "--quiet" (concat "origin/" target))
                                          (lambda (merged)
                                            (if (plist-get merged :ok)
                                                (funcall next nil)
                                              ;; Diverged: local commits go with the push.
                                              (drover-task-git checkout (list "merge-base" "--is-ancestor"
                                                                              (concat "origin/" target) target)
                                                               (lambda (ahead)
                                                                 (funcall next (unless (plist-get ahead :ok)
                                                                                 (concat "the main checkout's " target
                                                                                         " and origin's diverged: "
                                                                                         (drover-task-git-why merged)))))))))))
                     :timeout drover-task-fetch-timeout)))

(defun drover-task--step-conflicts (context next)
  "Look for conflicts between the branch of CONTEXT and its target, for NEXT."
  (let ((target (or (drover-task--get context :merge-into) (drover-task--get context :target))))
    (drover-task-git (drover-task--get context :checkout)
                     (list "merge-tree" "--write-tree" "--name-only" "--no-messages"
                           target (drover-task--get context :branch))
                     (lambda (result)
                       (funcall next
                                (pcase (plist-get result :exit)
                                  (0 nil)
                                  (1 (format "%s conflicts with %s in %s" (drover-task--get context :branch) target
                                             (string-join (seq-take (cdr (split-string (or (plist-get result :output) "")
                                                                                       "\n" t))
                                                                    5)
                                                          ", ")))
                                  (_ (concat "git merge-tree failed: " (drover-task-git-why result)))))))))

(defun drover-task--step-ahead (context next)
  "Count the commits of the branch of CONTEXT past its target, for NEXT."
  (drover-task-git (drover-task--get context :checkout)
                   (list "rev-list" "--count" (format "%s..%s" (or (drover-task--get context :merge-into)
                                                                   (drover-task--get context :target))
                                                      (drover-task--get context :branch)))
                   (lambda (result)
                     (if (plist-get result :ok)
                         (progn (drover-task--put context :ahead (string-to-number (or (drover-task-git-line result) "0")))
                                (funcall next nil))
                       (funcall next (concat "git rev-list failed: " (drover-task-git-why result)))))))

(defun drover-task--step-merge (context next)
  "Merge the branch of CONTEXT into its target, in the main checkout, for NEXT."
  (if (zerop (or (drover-task--get context :ahead) 0))
      (progn (drover-task--put context :note-merge "nothing to merge")
             (funcall next nil))
    (drover-task-git (drover-task--get context :checkout)
                     (list "merge" "--no-ff" "-m" (drover-task--merge-message (drover-task--plan context))
                           (drover-task--get context :branch))
                     (lambda (result)
                       (if (not (plist-get result :ok))
                           (funcall next (concat "git merge failed: " (drover-task-git-why result)))
                         (drover-task-git (drover-task--get context :checkout) '("rev-parse" "--short=12" "HEAD")
                                          (lambda (head)
                                            (drover-task--put context :note-merge
                                                              (format "merged %d commit%s into %s as %s"
                                                                      (drover-task--get context :ahead)
                                                                      (if (= 1 (drover-task--get context :ahead)) "" "s")
                                                                      (drover-task--get context :target)
                                                                      (drover-task-git-line head)))
                                            (drover-task--put context :merged t)
                                            (funcall next nil)))))
                     :timeout 300)))

(defun drover-task--step-checks (context next)
  "Run the checks of the repository of CONTEXT in the main checkout, for NEXT."
  (let ((commands (drover-task--get context :checks)))
    (if (or (null commands) (not (drover-task--get context :merged)))
        (funcall next nil)
      (let ((buffer (drover-task--commands-buffer (drover-task--get context :title))))
        (drover-task--insert buffer (format "Checking %s once merged\n\n" (drover-task--get context :checkout)))
        (unless (drover-task--get context :hidden)
          (display-buffer buffer '(nil (inhibit-same-window . t))))
        (drover-task-run-commands commands (drover-task--get context :checkout)
                                  (drover-task--environment (drover-task--plan context)) buffer
                                  (lambda (why)
                                    (funcall next (and why (format "%s, %s: checks failed, not pushed: %s"
                                                                   (drover-task--get context :note-merge)
                                                                   "locally" why)))))))))

(defun drover-task--step-push-target (context next)
  "Push the target of CONTEXT, merged, for NEXT."
  (if (not (drover-task--get context :merged))
      (funcall next nil)
    (drover-task-git (drover-task--get context :checkout)
                     (list "push" "origin" (drover-task--get context :target))
                     (lambda (result)
                       (if (plist-get result :ok)
                           (progn (drover-task--put context :note-merge
                                                    (concat (drover-task--get context :note-merge) ", pushed"))
                                  (funcall next nil))
                         (funcall next (format "%s, but pushing failed: %s" (drover-task--get context :note-merge)
                                               (drover-task-git-why result)))))
                     :timeout 300)))

(defun drover-task--step-open-pr (context next)
  "Push the branch of CONTEXT and open its pull request with gh, for NEXT."
  (let ((worktree (drover-task--get context :worktree))
        (branch (drover-task--get context :branch))
        (plan (drover-task--plan context)))
    (drover-task-git worktree (list "push" "--set-upstream" "origin" branch)
                     (lambda (pushed)
                       (if (not (plist-get pushed :ok))
                           (funcall next (concat "pushing the branch failed: " (drover-task-git-why pushed)))
                         (drover-task-run
                          worktree drover-task-gh-program
                          (list "pr" "create" "--base" (drover-task--get context :target) "--head" branch
                                "--title" (concat (plist-get plan :title)
                                                  (if-let* ((key (plist-get plan :jira))) (format " (%s)" key) ""))
                                "--body" (or (plist-get plan :body) (plist-get plan :title)))
                          (lambda (result)
                            (if-let* ((url (and (plist-get result :ok)
                                                (seq-find (lambda (line) (string-match-p "\\`https?://" line))
                                                          (split-string (or (plist-get result :output) "") "\n" t)))))
                                (progn (drover-task--put context :pr url)
                                       (funcall next 'stop))
                              (funcall next (concat "gh pr create failed: " (drover-task-git-why result)))))
                          :timeout 120)))
                     :timeout 300)))

(defun drover-task--step-snapshot (context next)
  "Keep the state of CONTEXT's worktree as a ref, before removing it, for NEXT.
Its branch's commit when clean; else a commit of every file, untracked
ones too, made through a temporary index, the branch's commit its
parent, so that what is discarded can be restored.  The index is
removed however the snapshot ends."
  (let* ((worktree (drover-task--get context :worktree))
         (ref (drover-task--snapshot-name (drover-task--plan context)))
         (index (make-temp-name (expand-file-name "drover-snapshot-index-" temporary-file-directory)))
         (env (concat "GIT_INDEX_FILE=" index))
         (done (lambda (failure)
                 (dolist (file (list index (concat index ".lock")))
                   (when (file-exists-p file) (ignore-errors (delete-file file))))
                 (funcall next failure))))
    (cl-flet ((update (commit)
                (drover-task-git worktree (list "update-ref" ref commit)
                                 (lambda (result)
                                   (if (plist-get result :ok)
                                       (progn (drover-task--put context :snapshot ref) (funcall done nil))
                                     (funcall done (concat "keeping a snapshot failed: " (drover-task-git-why result)))))))
              (env-git (arguments callback)
                (let ((drover-command-environment (list env)))
                  (drover-task-git worktree arguments callback))))
      (if (not (drover-task--get context :dirty))
          (update "HEAD")
        (env-git '("read-tree" "HEAD")
                 (lambda (read)
                   (if (not (plist-get read :ok))
                       (funcall done (concat "snapshot: " (drover-task-git-why read)))
                     (env-git '("add" "--all")
                              (lambda (added)
                                (if (not (plist-get added :ok))
                                    (funcall done (concat "snapshot: " (drover-task-git-why added)))
                                  (env-git '("write-tree")
                                           (lambda (tree)
                                             (if-let* ((sha (and (plist-get tree :ok) (drover-task-git-line tree))))
                                                 (drover-task-git worktree (list "commit-tree" sha "-p" "HEAD" "-m"
                                                                                 (format "drover: snapshot of %s"
                                                                                         (drover-task--get context :title)))
                                                                  (lambda (commit)
                                                                    (if-let* ((commit (and (plist-get commit :ok)
                                                                                           (drover-task-git-line commit))))
                                                                        (update commit)
                                                                      (funcall done (concat "snapshot: " (drover-task-git-why commit))))))
                                               (funcall done (concat "snapshot: " (drover-task-git-why tree))))))))))))))))

(defun drover-task--step-teardown (context next)
  "Run the teardown of the repository of CONTEXT in its worktree, for NEXT.
A failure is told, and the cleanup goes on."
  (let ((commands (drover-task--get context :teardown)))
    (if (null commands)
        (funcall next nil)
      (let ((buffer (drover-task--commands-buffer (drover-task--get context :title))))
        (drover-task-run-commands commands (drover-task--get context :worktree)
                                  (drover-task--environment (drover-task--plan context)) buffer
                                  (lambda (why)
                                    (when why
                                      (drover-warn "Teardown of %s: %s" (drover-task--get context :title) why))
                                    (funcall next nil)))))))

(defconst drover-task-remove-wait 30
  "Seconds removing a worktree waits at most for drover's commands in it to end.
Windows deletes no directory a process works in: a command reading the
worktree then, as a fan-out's comparison reads its attempts, would have
the removal fail.")

(defun drover-task--when-unused (directory then &optional until)
  "Call THEN once no command of drover runs in DIRECTORY, or at UNTIL.
UNTIL defaults to `drover-task-remove-wait' seconds from now; THEN is
called at once when none runs (see `drover-command-running-in-p')."
  (let ((until (or until (+ (float-time) drover-task-remove-wait))))
    (if (or (not (drover-command-running-in-p directory)) (> (float-time) until))
        (funcall then)
      (run-at-time 0.1 nil (lambda ()
                             (drover-with-reporting "worktree removal"
                               (drover-task--when-unused directory then until)))))))

(defun drover-task--step-remove (context next)
  "Unlock and remove the worktree of CONTEXT, for NEXT; forced only once kept.
Once no command of drover runs in it (see `drover-task--when-unused')."
  (let ((checkout (drover-task--get context :checkout))
        (worktree (directory-file-name (drover-task--get context :worktree))))
    (drover-task--when-unused
     worktree
     (lambda ()
       (drover-task-git checkout (list "worktree" "unlock" worktree)
                        (lambda (_)
                          (drover-task-git checkout (append (list "worktree" "remove")
                                                            (and (drover-task--get context :dirty)
                                                                 (drover-task--get context :snapshot)
                                                                 (list "--force"))
                                                            (list worktree))
                                           (lambda (result)
                                             (if (plist-get result :ok)
                                                 (progn (drover-task--put context :removed t)
                                                        (funcall next nil))
                                               (funcall next (concat "git worktree remove failed: "
                                                                     (drover-task-git-why result)))))
                                           :timeout 300)))))))

(defun drover-task--step-delete-branch (context next)
  "Delete the branch of CONTEXT once merged, for NEXT; kept otherwise, as told."
  (let ((checkout (drover-task--get context :checkout))
        (branch (drover-task--get context :branch))
        (pr-state (drover-task--get context :pr-state)))
    (drover-task-git checkout (list "branch" "-d" branch)
                     (lambda (result)
                       (cond
                        ((plist-get result :ok)
                         (drover-task--put context :branch-deleted t)
                         (funcall next nil))
                        ;; Squash-merged: Git cannot tell, its pull request can.
                        ((equal (plist-get pr-state :state) "MERGED")
                         (drover-task-git checkout (list "rev-parse" (concat "refs/heads/" branch))
                                          (lambda (tip)
                                            (if (equal (drover-task-git-line tip) (plist-get pr-state :head))
                                                (drover-task-git checkout (list "branch" "-D" branch)
                                                                 (lambda (deleted)
                                                                   (drover-task--put context :branch-deleted
                                                                                     (plist-get deleted :ok))
                                                                   (funcall next nil)))
                                              (funcall next nil)))))
                        (t (funcall next nil)))))))

(defun drover-task--cleanup-notes (context)
  "Return what cleaning the worktree of the steps' CONTEXT up did, as lines.
Its snapshot kept, the worktree removed, its branch deleted or kept."
  (let ((branch (drover-task--get context :branch))
        (removed (drover-task--get context :removed)))
    (delq nil (list (and (drover-task--get context :snapshot)
                         (format "snapshot %s" (drover-task--get context :snapshot)))
                    (and removed
                         (format "worktree %s removed"
                                 (abbreviate-file-name (drover-task--get context :worktree))))
                    (and removed branch
                         (if (drover-task--get context :branch-deleted)
                             (format "branch %s deleted" branch)
                           (format "branch %s kept" branch)))))))

(defun drover-task-finish-plan (plan hidden callback)
  "Finish PLAN as its method says, clean it up, call CALLBACK with the outcome.
PLAN is a plan of `drover-task--plan-of-attempt' with :method,
:cleanup, :dirty, the uncommitted files the user agreed to lose, and
:pr-state.  HIDDEN runs the checks in no window.  The outcome is a
plist: :failure, why it stopped, :note, what was done, :pr, a pull
request opened, :removed, non-nil once the worktree went."
  (let* ((context (drover-task--context (append (list :hidden hidden) plan)))
         (method (plist-get plan :method))
         (worktree (plist-get plan :worktree))
         (steps
          (append
           (when (and worktree (plist-get plan :exists))
             (pcase method
               ('merge (list #'drover-task--step-target-checked-out #'drover-task--step-conflicts
                             #'drover-task--step-ahead #'drover-task--step-merge))
               ('merge-push (list #'drover-task--step-target-checked-out #'drover-task--step-update-target
                                  #'drover-task--step-conflicts #'drover-task--step-ahead
                                  #'drover-task--step-merge #'drover-task--step-checks
                                  #'drover-task--step-push-target))
               ('pr (unless (plist-get plan :pr)
                      (list (lambda (context next)
                              (drover-task-git (drover-task--get context :checkout)
                                               (list "fetch" "--quiet" "--no-tags" "origin"
                                                     (drover-task--get context :target))
                                               (lambda (result)
                                                 (drover-task--put context :merge-into
                                                                   (concat "origin/" (drover-task--get context :target)))
                                                 (funcall next (unless (plist-get result :ok)
                                                                 (concat "fetching origin failed: "
                                                                         (drover-task-git-why result)))))
                                               :timeout drover-task-fetch-timeout))
                            #'drover-task--step-conflicts #'drover-task--step-open-pr)))))
           (when (and worktree (plist-get plan :exists) (plist-get plan :cleanup))
             (list #'drover-task--step-snapshot #'drover-task--step-teardown
                   #'drover-task--step-remove #'drover-task--step-delete-branch)))))
    (drover-task-git-steps
     steps context
     (lambda (why)
       (let ((note (string-join
                    (delq nil (append (list (drover-task--get context :note-merge))
                                      (drover-task--cleanup-notes context)
                                      (list (and worktree (not (plist-get plan :exists))
                                                 (format "worktree %s already gone"
                                                         (abbreviate-file-name worktree))))))
                    "; ")))
         (funcall callback
                  (append (and why (list :failure why))
                          (list :note (if (string-empty-p note) "nothing to clean up" note)
                                :removed (drover-task--get context :removed))
                          (and (drover-task--get context :pr) (null why)
                               (list :pr (drover-task--get context :pr))))))))))

(defun drover-task--finish-there (marker info plan)
  "Have the host of PLAN, the task INFO tells of at MARKER, finish it."
  (require 'drover-remote)
  (let* ((host (plist-get plan :host))
         (title (plist-get info :title))
         (done (and (not (plist-get info :done))
                    (y-or-n-p (format "Once finished, mark %s done? " title))))
         (request (append
                   (list :kind "finish" :task (plist-get info :id) :title title
                        :repo (or (plist-get plan :repo) :false)
                        :worktree (or (plist-get plan :worktree) :false)
                        :directory (or (plist-get plan :directory) :false)
                        :branch (or (plist-get plan :branch) :false)
                        :jira (or (plist-get plan :jira) :false)
                        :pr (or (plist-get plan :pr) :false)
                        :discard :false)
                  (drover-task--request-overrides plan '(:finish :checks :teardown :target)))))
    (cl-labels ((ask (request)
                  (drover-remote-ask-task
                   host request
                   (lambda (reply error)
                     (drover-with-reporting "task finish"
                       (cond
                        (error (drover-warn "Task %s not finished on %s: %s" title host error))
                        ((plist-get reply :dirty)
                         (if (yes-or-no-p (format "%s has uncommitted changes on %s: %s.  They go to a snapshot, then the worktree goes: finish? "
                                                  title host (plist-get reply :dirty)))
                             (ask (plist-put (copy-sequence request) :discard t))
                           (message "Task %s left as it is" title)))
                        (t (drover-task--finished marker info (plist-put (copy-sequence plan) :mark-done done)
                                                  reply)))))
                   (+ drover-task-setup-timeout 120))))
      (message "Finishing %s on %s…" title host)
      (ask request))))

;;;; Linking sessions by hand

(defun drover-task--info-here ()
  "Return what the heading of the Org task point refers to tells, given an ID.
See `drover-task--heading-marker'."
  (let ((marker (drover-task--heading-marker)))
    (drover-task-read marker (drover-task--ensure-id marker))))

(defun drover-task--serves-p (session info)
  "Return non-nil when SESSION serves the task INFO tells of."
  (when-let* ((id (drover-task-id-of session)))
    (member id (delq nil (list (plist-get info :id) (plist-get info :orig-id))))))

(defun drover-task--toggle-link (session info)
  "Link SESSION to the task INFO tells of, or unlink it when it serves it."
  (if (drover-task--serves-p session info)
      (progn (drover-task-link session nil)
             (message "%s no longer linked by hand" (drover-session-display-title session)))
    (drover-task-link session (plist-get info :id))
    (message "%s now serves %s" (drover-session-display-title session) (plist-get info :title))))

;;;###autoload
(defun drover-task-link-session ()
  "Link a session to a task, or unlink it.
On a link to a heading in a session's buffer, that session is linked
to the heading's task at once, or unlinked when it serves it.  On
another Org task point refers to, a heading, an agenda entry or a
link (see `drover-task-org-at-point'), the session is read among the
live ones.  On a session, in a list or its buffer, the task is read
among those known.  The link is kept in `drover-state-directory'."
  (interactive)
  (drover-start)
  (cond
   ((when-let* (((eq (plist-get (drover-task-org-at-point) :source) 'link))
                (session (drover-session-at-point t)))
      (drover-task--toggle-link session (drover-task--info-here))
      t))
   ((drover-task-org-here-p)
    (let* ((info (drover-task--info-here))
           (sessions (sort (seq-filter #'drover-session-title (drover-sessions))
                           :key (lambda (session) (- (or (drover-session-updated session) 0)))))
           (choices (mapcar (lambda (session)
                              (cons (format "%s%s" (drover-session-display-title session)
                                            (if (drover-task--serves-p session info) " (linked)" ""))
                                    session))
                            sessions)))
      (drover-task--toggle-link (alist-get (completing-read (format "Link to %s: " (plist-get info :title))
                                                            (mapcar #'car choices) nil t)
                                           choices nil nil #'equal)
                                info)))
   (t
    (let* ((session (drover-session-at-point))
           (tasks nil))
      (maphash (lambda (id info)
                 (when (and (not (plist-member info :missing)) (equal id (plist-get info :id)))
                   (push (cons (plist-get info :title) id) tasks)))
               drover-task--infos)
      (unless tasks
        (user-error "No task known yet: link from the task's heading"))
      (let* ((none "No task")
             (choice (completing-read (format "Task of %s: " (drover-session-display-title session))
                                      (cons none (mapcar #'car tasks)) nil t)))
        (drover-task-link session (and (not (equal choice none)) (cdr (assoc choice tasks))))
        (message "%s linked" (drover-session-display-title session)))))))

;;;; Sweeping

;; A sweep lists the linked worktrees of this host's repositories, and of
;; each peer's sweeping for this one, and removes those the user agrees
;; to, as finishing a task cleans its place up.  The host owning a
;; worktree lists and removes it (`drover-task-sweep-list',
;; `drover-task-sweep-remove'); the host the user sits at tells what each
;; is, from the headings it reads, and asks.

(defun drover-task--sweep-repositories ()
  "Return the main checkouts of this host whose worktrees a sweep lists.
Those of `drover-task-repositories', and of the 500 sessions active
last.  By their real names, as Git names their worktrees, so that one
named through a link and as Git names it is listed once (see
`drover-task-real-name'): each name resolved once."
  (seq-uniq
   (mapcar #'drover-task-real-name
           (delete-dups
            (delq nil
                  (append (mapcar #'drover-task-checkout drover-task-repositories)
                          (mapcar (lambda (session)
                                    (when-let* ((directory (drover-session-local-directory session))
                                                ((drover-git-directory-cached directory)))
                                      (drover-task-git-main-checkout directory)))
                                  (seq-take (sort (drover-sessions)
                                                  :key (lambda (session) (or (drover-session-updated session) 0))
                                                  :reverse t)
                                            500))))))
   #'drover-task-same-file-p))

(defun drover-task--sweep-candidate (worktree)
  "Return WORKTREE, of `drover-task-git-parse-worktrees', as a sweep lists it.
A plist: :path; :branch, or nil when detached; :locked, its reason or
t; :prunable, non-nil when Git tells its directory gone; :gone,
non-nil when it is; :task, the ID of the task its marker names."
  (let* ((path (plist-get worktree :path))
         (gone (not (file-directory-p path)))
         (marker (and (not gone) (drover-task-git-read-marker path))))
    (list :path path :branch (plist-get worktree :branch) :locked (plist-get worktree :locked)
          :prunable (and (plist-get worktree :prunable) t) :gone gone :task (plist-get marker :id))))

(defun drover-task--sweep-worktrees (checkout callback)
  "Call CALLBACK with the linked worktrees of CHECKOUT, as a sweep lists them.
Each as `drover-task--sweep-candidate' makes it, never the main
checkout; nil when Git does not list them."
  (drover-task-git checkout '("worktree" "list" "--porcelain")
                   (lambda (result)
                     (drover-with-reporting "task sweep"
                       (funcall callback
                                (and (plist-get result :ok)
                                     (mapcar #'drover-task--sweep-candidate
                                             (cdr (drover-task-git-parse-worktrees (plist-get result :output))))))))))

(defun drover-task--sweep-checkouts ()
  "Return the main checkouts a sweep of this host lists, found here."
  (seq-filter #'file-directory-p (drover-task--sweep-repositories)))

(defun drover-task-sweep-list (callback)
  "List the worktrees of this host that may go, then call CALLBACK with them.
An alist (CHECKOUT . WORKTREES) sorted by checkout, of the repositories
of `drover-task-repositories' and of the sessions listed, found here,
each worktree as `drover-task--sweep-candidate' makes it; nil without a
repository.  For this host's sweep, and a peer's."
  (let* ((checkouts (drover-task--sweep-checkouts))
         (left (length checkouts))
         (found nil))
    (if (zerop left)
        (funcall callback nil)
      (dolist (checkout checkouts)
        (drover-task--sweep-worktrees
         checkout
         (lambda (worktrees)
           (push (cons checkout worktrees) found)
           (when (zerop (cl-decf left))
             (funcall callback (sort found :key #'car)))))))))

(defun drover-task-sweep-remove (checkout path how callback)
  "Remove the worktree PATH of CHECKOUT, as a sweep here lists it, for CALLBACK.
As finishing a task cleans its place up (see `drover-task-finish-plan'):
what its directory holds kept as a snapshot, a ref, the teardown run,
the worktree unlocked and removed, forced only once kept, its branch
deleted once merged, kept otherwise; of a worktree whose directory is
gone, what Git keeps of it removed.  HOW is a plist: :discard, non-nil
to lose the uncommitted changes its directory holds, the snapshot
keeping them; :teardown, the commands of its task's teardown, run in
it first.  CALLBACK gets a plist: :dirty, the uncommitted files, when
there are some and HOW does not discard them, nothing done; else
:note, what was done, :removed, non-nil once it went, and :failure,
why it stopped.  A CHECKOUT no sweep of this host lists, or a PATH no
linked worktree of it, is a :failure, nothing done.  Names are compared
with their links resolved, Git naming worktrees by their real paths."
  (let ((main (seq-find (lambda (repository) (drover-task-same-place-p repository checkout))
                        (drover-task--sweep-checkouts))))
    (if (not main)
        (funcall callback (list :failure (format "%s is no repository this host sweeps" checkout)))
      (drover-task--sweep-worktrees
       main
       (lambda (worktrees)
         (let ((worktree (seq-find (lambda (worktree) (drover-task-same-place-p (plist-get worktree :path) path))
                                   worktrees)))
           (cond
            ((not worktree)
             (funcall callback (list :failure (format "%s is no worktree of %s" path main))))
            ((plist-get worktree :gone)
             (drover-task--sweep-clean main worktree nil how callback))
            (t
             (drover-task-git (plist-get worktree :path) '("status" "--porcelain=v1" "--untracked-files=all")
                              (lambda (status)
                                (drover-with-reporting "task sweep"
                                  (let ((dirty (drover-task-git-parse-status (plist-get status :output))))
                                    (cond
                                     ((not (plist-get status :ok))
                                      (funcall callback (list :failure (concat "git status failed: "
                                                                               (drover-task-git-why status)))))
                                     ((and dirty (not (plist-get how :discard)))
                                      (funcall callback (list :dirty dirty)))
                                     (t (drover-task--sweep-clean main worktree dirty how callback)))))))))))))))

(defun drover-task--sweep-clean (checkout worktree dirty how callback)
  "Remove WORKTREE of CHECKOUT, DIRTY its uncommitted files, as HOW says.
WORKTREE is as `drover-task--sweep-candidate' makes it; CALLBACK gets
the outcome (see `drover-task-sweep-remove')."
  (let* ((path (plist-get worktree :path))
         (branch (plist-get worktree :branch))
         (exists (not (plist-get worktree :gone)))
         (context (drover-task--context
                   (list :checkout checkout :worktree path :directory path :branch branch
                         ;; Names the snapshot of a detached worktree.
                         :slug (file-name-nondirectory (directory-file-name path))
                         :id (plist-get worktree :task)
                         :title (abbreviate-file-name (directory-file-name path))
                         :dirty dirty :teardown (and exists (plist-get how :teardown))))))
    (drover-task-git-steps
     (append (and exists (list #'drover-task--step-snapshot #'drover-task--step-teardown))
             (list #'drover-task--step-remove)
             (and branch (list #'drover-task--step-delete-branch)))
     context
     (lambda (why)
       (drover-with-reporting "task sweep"
         ;; Its marker went with it.
         (drover-task--changed)
         (let ((notes (drover-task--cleanup-notes context)))
           (funcall callback (append (and why (list :failure why))
                                     (list :note (if notes (string-join notes "; ") "nothing removed")
                                           :removed (drover-task--get context :removed))))))))))

(defun drover-task--sweep-verdict (worktree)
  "Return what may become of WORKTREE, a candidate of a sweep.
As `drover-task--sweep-candidate' makes it.
Its task is told by the heading this host read of it, whatever host
owns the worktree."
  (let* ((id (plist-get worktree :task))
         (info (and id (gethash id drover-task--infos))))
    (cond
     ((plist-get worktree :prunable) "prunable: its directory is gone")
     ((plist-get worktree :gone) "its directory is gone")
     ((and id (plist-get info :done)) (format "its task %s is done: finish it" (plist-get info :title)))
     ((and id (plist-member info :missing)) (format "its task %s is not found" id))
     (id (format "task %s" (or (plist-get info :title) id)))
     ((plist-get worktree :locked)
      (format "locked: %s" (let ((reason (plist-get worktree :locked))) (if (stringp reason) reason "no reason"))))
     (t "made by hand or by an agent"))))

;;;;; The list of worktrees

(defconst drover-task--sweep-buffer "*drover worktrees*"
  "Name of the buffer listing the worktrees that may go.")

(defvar-local drover-task--sweep-hosts nil
  "What the sweep of this buffer found, by host, in order.
An alist (HOST . ENTRY), HOST nil for this one; ENTRY a plist of
:label, how views name HOST, and :found, an alist (CHECKOUT . WORKTREES)
as `drover-task-sweep-list' tells it, :failure, why it told none, or
:waiting, non-nil while it is asked.")

(defvar-local drover-task--sweep-generation 0
  "A count raised whenever the sweep of this buffer starts anew.")

(defvar-keymap drover-task-sweep-mode-map
  :doc "Keys of the list of worktrees that may go."
  :parent special-mode-map
  "x" #'drover-task-sweep-remove-at-point)

(define-derived-mode drover-task-sweep-mode special-mode "Drover worktrees"
  "Mode of the list of worktrees that may go, of this host and others.
\\<drover-task-sweep-mode-map>\\[drover-task-sweep-remove-at-point] removes the one at point, once you agreed, and \\[revert-buffer] lists them all again.

\\{drover-task-sweep-mode-map}"
  (setq-local revert-buffer-function
              (lambda (&rest _) (drover-task--sweep-start (current-buffer)))))

(declare-function drover-remote-hosts "drover-remote" ())

(defun drover-task--sweep-peers ()
  "Return the peers a sweep asks, as (NAME LABEL STATE), in order.
As `drover-remote-hosts' tells them, while `drover-remote-mode' runs."
  (and (bound-and-true-p drover-remote-mode)
       (fboundp 'drover-remote-hosts)
       (drover-remote-hosts)))

;;;###autoload
(defun drover-task-sweep ()
  "List the worktrees that may go, here and on other hosts, to remove some.
Of the repositories of `drover-task-repositories' and of the sessions
listed, on this host and on each peer sweeping for this one, whose
access is full (see `drover-remote-mode'): those Git tells prunable,
whose directory is gone, such as agents' worktrees in the temporary
directory; those of tasks marked done; those of tasks whose heading is
not found; and the others, with the task each serves, and whether it is
locked.  \\<drover-task-sweep-mode-map>\\[drover-task-sweep-remove-at-point] on one removes it, once you agreed (see
`drover-task-sweep-remove-at-point'); none goes otherwise."
  (interactive)
  (drover-start)
  (when (and (null (drover-task--sweep-checkouts)) (null (drover-task--sweep-peers)))
    (user-error "No repository to sweep"))
  (let ((buffer (get-buffer-create drover-task--sweep-buffer)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'drover-task-sweep-mode)
        (drover-task-sweep-mode)))
    (drover-task--sweep-start buffer)
    (display-buffer buffer)))

(defun drover-task--sweep-start (buffer)
  "List in BUFFER the worktrees that may go, asking this host and peers anew."
  (with-current-buffer buffer
    (let ((generation (cl-incf drover-task--sweep-generation)))
      (setq drover-task--sweep-hosts
            (cons (list nil :label (format "%s (this host)" (drover-host-label nil)) :waiting t)
                  (mapcar (pcase-lambda (`(,name ,label ,state))
                            (cons name
                                  (pcase state
                                    ('ready (list :label label :waiting t))
                                    (_ (list :label label :failure "not connected")))))
                          (drover-task--sweep-peers))))
      (drover-task--sweep-draw)
      (pcase-dolist (`(,host . ,entry) drover-task--sweep-hosts)
        (when (plist-get entry :waiting)
          (drover-task--sweep-ask buffer generation host))))))

(defun drover-task--sweep-ask (buffer generation host)
  "Ask HOST its worktrees that may go, for the sweep GENERATION of BUFFER.
HOST is nil for this one."
  (let ((take (lambda (found failure)
                (drover-with-reporting "task sweep"
                  (when (buffer-live-p buffer)
                    (with-current-buffer buffer
                      (when (eql generation drover-task--sweep-generation)
                        (let ((entry (assoc host drover-task--sweep-hosts)))
                          (setcdr entry (append (list :label (plist-get (cdr entry) :label))
                                                (if failure (list :failure failure) (list :found found))))
                          (drover-task--sweep-draw)))))))))
    (if (null host)
        (drover-task-sweep-list (lambda (found) (funcall take found nil)))
      (drover-remote-ask-task host (list :kind "sweep")
                              (lambda (reply error)
                                (if error
                                    (funcall take nil error)
                                  (funcall take (drover-task--sweep-unwire (plist-get reply :repos)) nil)))))))

(defun drover-task--sweep-draw ()
  "Draw the worktrees the current buffer's sweep found, point kept on its line."
  (let ((inhibit-read-only t)
        (line (line-number-at-pos))
        (column (current-column)))
    (erase-buffer)
    (insert (propertize "Worktrees that may go: none goes unless you remove it"
                        'face 'drover-heading)
            (propertize (substitute-command-keys
                         " (\\<drover-task-sweep-mode-map>\\[drover-task-sweep-remove-at-point] on one).\n\n")
                        'face 'drover-dim))
    (pcase-dolist (`(,host . ,entry) drover-task--sweep-hosts)
      (insert (propertize (plist-get entry :label) 'face 'drover-heading) "\n")
      (cond
       ((plist-get entry :waiting) (insert (propertize "  Asking…\n" 'face 'drover-dim)))
       ((plist-get entry :failure)
        (insert (propertize (concat "  " (drover-bound-line (plist-get entry :failure)) "\n") 'face 'drover-dim)))
       ((not (seq-some #'cdr (plist-get entry :found)))
        (insert (propertize "  No worktree may go.\n" 'face 'drover-dim)))
       (t
        (pcase-dolist (`(,checkout . ,worktrees) (plist-get entry :found))
          (when worktrees
            (insert "  " (propertize (abbreviate-file-name checkout) 'face 'bold) "\n")
            (dolist (worktree worktrees)
              (let ((start (point)))
                (insert "    " (abbreviate-file-name (plist-get worktree :path))
                        (if-let* ((branch (plist-get worktree :branch))) (concat "  " branch) "")
                        "\n      " (propertize (drover-task--sweep-verdict worktree) 'face 'drover-dim) "\n")
                (put-text-property start (point) 'drover-task-sweep (list host checkout worktree))))))))
      (insert "\n"))
    (goto-char (point-min))
    (forward-line (1- line))
    (move-to-column column)))

;;;;; Removing a worktree

(defun drover-task-sweep-remove-at-point ()
  "Remove the worktree at point in the list of a sweep, once you agreed.
As finishing a task cleans its place up, by the host owning it (see
`drover-task-sweep-remove'): a snapshot kept, its task's teardown run,
as its heading tells (DROVER_TEARDOWN), the worktree removed, its
branch deleted once merged.  Uncommitted changes it holds are named
first, and asked about again.  A worktree of another host takes that
host's full access."
  (interactive)
  (pcase-let* ((`(,host ,checkout ,worktree)
                (or (get-text-property (point) 'drover-task-sweep)
                    (user-error "No worktree here")))
               (path (plist-get worktree :path))
               (where (if host (format " on %s" (drover-host-label host)) ""))
               (buffer (current-buffer)))
    (unless (yes-or-no-p (format "Remove the worktree %s%s%s (%s)? "
                                 (abbreviate-file-name path)
                                 (if-let* ((branch (plist-get worktree :branch)))
                                     (format ", branch %s" branch)
                                   "")
                                 where (drover-task--sweep-verdict worktree)))
      (user-error "Worktree %s left as it is" (abbreviate-file-name path)))
    (let ((info (and (plist-get worktree :task) (drover-task-info (plist-get worktree :task)))))
      (if host
          (drover-task--sweep-remove-there host checkout worktree info nil buffer)
        (let ((dirty (and (not (plist-get worktree :gone)) (drover-task--dirty-files path))))
          (when (and dirty
                     (not (yes-or-no-p (format "%s has uncommitted changes: %s.  They go to a snapshot, then the worktree goes: remove? "
                                               (abbreviate-file-name path)
                                               (string-join (seq-take dirty 10) ", ")))))
            (user-error "Worktree %s left as it is" (abbreviate-file-name path)))
          (message "Removing %s…" (abbreviate-file-name path))
          (drover-task-sweep-remove
           checkout path
           (list :discard (and dirty t)
                 :teardown (plist-get (drover-task--overrides (plist-get info :overrides)) :teardown))
           (lambda (outcome)
             (drover-task--sweep-removed nil path outcome buffer))))))))

(defun drover-task--sweep-remove-there (host checkout worktree info discard buffer)
  "Have HOST remove WORKTREE of its CHECKOUT, a sweep of BUFFER listing it.
INFO is what the heading of its task tells, or nil, whose teardown goes
with the request; DISCARD non-nil loses the uncommitted changes it
holds, kept in a snapshot.  Asked again, discarding them, once you
agreed to lose those HOST tells."
  (let ((path (plist-get worktree :path)))
    (message "Removing %s on %s…" (abbreviate-file-name path) (drover-host-label host))
    (drover-remote-ask-task
     host (append (list :kind "sweep-remove" :checkout checkout :worktree path :discard (if discard t :false))
                  (drover-task--request-overrides info '(:teardown)))
     (lambda (reply error)
       (drover-with-reporting "task sweep"
         (cond
          (error (drover-warn "%s not removed on %s: %s" (abbreviate-file-name path) (drover-host-label host) error))
          ((and (not discard) (stringp (plist-get reply :dirty)))
           (if (yes-or-no-p (format "%s has uncommitted changes on %s: %s.  They go to a snapshot, then the worktree goes: remove? "
                                    (abbreviate-file-name path) (drover-host-label host)
                                    (drover-bound-line (plist-get reply :dirty) 300)))
               (drover-task--sweep-remove-there host checkout worktree info t buffer)
             (message "Worktree %s left as it is" (abbreviate-file-name path))))
          (t (drover-task--sweep-removed host path (drover-task--sweep-outcome-unwire reply) buffer)))))
     (+ drover-task-setup-timeout 120))))

(defun drover-task--sweep-removed (host path outcome buffer)
  "Tell OUTCOME, how removing PATH on HOST went, and list HOST anew in BUFFER.
OUTCOME is as `drover-task-sweep-remove' gives it."
  (let ((where (if host (format " on %s" (drover-host-label host)) "")))
    (cond
     ((plist-get outcome :dirty)
      (drover-warn "%s%s has uncommitted changes now: it is left as it is" (abbreviate-file-name path) where))
     ((plist-get outcome :failure)
      (drover-warn "%s%s not removed: %s (%s)" (abbreviate-file-name path) where
                   (plist-get outcome :failure) (plist-get outcome :note)))
     (t (drover-message "%s%s: %s" (abbreviate-file-name path) where (plist-get outcome :note)))))
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when-let* ((entry (assoc host drover-task--sweep-hosts)))
        (setcdr entry (list :label (plist-get (cdr entry) :label) :waiting t))
        (drover-task--sweep-draw)
        (drover-task--sweep-ask buffer drover-task--sweep-generation host)))))

;;;;; Sweeping for other hosts

(defconst drover-task--sweep-limits '(64 . 256)
  "How many repositories, and worktrees each, a sweep of a peer takes at most.")

(defun drover-task--sweep-wire (found)
  "Return FOUND, as `drover-task-sweep-list' tells it, as it travels."
  (vconcat
   (mapcar (pcase-lambda (`(,checkout . ,worktrees))
             (list :checkout checkout
                   :worktrees (vconcat
                               (mapcar (lambda (worktree)
                                         (let ((locked (plist-get worktree :locked)))
                                           (list :path (plist-get worktree :path)
                                                 :branch (or (plist-get worktree :branch) :false)
                                                 :locked (cond ((stringp locked) locked) (locked t) (t :false))
                                                 :prunable (if (plist-get worktree :prunable) t :false)
                                                 :gone (if (plist-get worktree :gone) t :false)
                                                 :task (or (plist-get worktree :task) :false))))
                                       (seq-take worktrees (cdr drover-task--sweep-limits))))))
           (seq-take found (car drover-task--sweep-limits)))))

(defun drover-task--sweep-unwire (repos)
  "Return REPOS, a peer's worktrees that may go, checked and bounded.
As `drover-task-sweep-list' tells them; what is not of their shape is
left out."
  (and (vectorp repos)
       (seq-keep
        (lambda (repo)
          (when-let* (((and (consp repo) (keywordp (car repo))))
                      (checkout (drover-task--remote-string (plist-get repo :checkout) 1024))
                      (worktrees (plist-get repo :worktrees))
                      ((vectorp worktrees)))
            (cons (drover-bound-line checkout 1024)
                  (seq-keep
                   (lambda (worktree)
                     (when-let* (((and (consp worktree) (keywordp (car worktree))))
                                 (path (drover-task--remote-string (plist-get worktree :path) 1024)))
                       (let ((locked (plist-get worktree :locked)))
                         (list :path (drover-bound-line path 1024)
                               :branch (and (stringp (plist-get worktree :branch))
                                            (drover-bound-line (plist-get worktree :branch) 200))
                               :locked (cond ((stringp locked) (drover-bound-line locked 200)) ((eq locked t) t))
                               :prunable (eq (plist-get worktree :prunable) t)
                               :gone (eq (plist-get worktree :gone) t)
                               :task (and (stringp (plist-get worktree :task))
                                          (drover-bound-line (plist-get worktree :task) 200))))))
                   (seq-take worktrees (cdr drover-task--sweep-limits))))))
        (seq-take repos (car drover-task--sweep-limits)))))

(defun drover-task--sweep-outcome-wire (outcome)
  "Return OUTCOME, as `drover-task-sweep-remove' gives it, as it travels."
  (if-let* ((dirty (plist-get outcome :dirty)))
      (list :dirty (string-join (seq-take dirty 10) ", "))
    (append (list :note (or (plist-get outcome :note) :false)
                  :removed (if (plist-get outcome :removed) t :false))
            (and (plist-get outcome :failure) (list :failure (plist-get outcome :failure))))))

(defun drover-task--sweep-outcome-unwire (reply)
  "Return REPLY, a peer's outcome of removing a worktree, checked and bounded.
As `drover-task-sweep-remove' gives it, its :dirty a line."
  (append (and (stringp (plist-get reply :dirty)) (list :dirty (drover-bound-line (plist-get reply :dirty) 300)))
          (list :note (and (stringp (plist-get reply :note)) (drover-bound-line (plist-get reply :note) 300))
                :removed (eq (plist-get reply :removed) t))
          (and (stringp (plist-get reply :failure)) (list :failure (drover-bound-line (plist-get reply :failure) 300)))))

(defun drover-task--remote-sweep-remove (message reply)
  "Remove for a peer the worktree MESSAGE names, answering through REPLY.
Only a linked worktree of a repository a sweep of this host lists (see
`drover-task-sweep-remove'), never prompting: uncommitted changes are
told back unless the peer said to discard them."
  (let ((checkout (drover-task--remote-string (plist-get message :checkout) 1024))
        (path (drover-task--remote-string (plist-get message :worktree) 1024)))
    (if (not (and checkout path (file-name-absolute-p checkout) (file-name-absolute-p path)))
        (funcall reply nil "no worktree named")
      (drover-task-sweep-remove checkout path
                                (list :discard (eq (plist-get message :discard) t)
                                      :teardown (plist-get (drover-task--message-overrides message) :teardown))
                                (lambda (outcome)
                                  (funcall reply (drover-task--sweep-outcome-wire outcome)))))))

;;;; Other hosts

(defconst drover-task--slug-regexp "\\`[A-Za-z0-9][A-Za-z0-9._-]\\{0,99\\}\\'"
  "What the name of a task a peer asks for may be.")

(defun drover-task--remote-string (value &optional limit)
  "Return VALUE, a string a peer sent, bounded to LIMIT characters, or nil."
  (and (stringp value) (not (string-empty-p value))
       (if (and limit (> (length value) limit)) (substring value 0 limit) value)))

(defconst drover-task--agent-regexp "\\`[^[:cntrl:]]\\{1,60\\}\\'"
  "What the name of an agent a peer asks for may be.")

(defun drover-task--remote-agent (message)
  "Return the agent MESSAGE, a peer's request, asks its session to run.
A name, nil when it asks for none, or `refused' for one of no known
shape."
  (let ((agent (plist-get message :agent)))
    (cond ((or (null agent) (eq agent :false)) nil)
          ((and (stringp agent) (string-match-p drover-task--agent-regexp agent)) agent)
          (t 'refused))))

(defun drover-task--remote-new-place (message)
  "Return the new place of a task MESSAGE, a peer's request, asks, checked.
A plist of :id, :title, :entry, the repository's of
`drover-task-repositories', :checkout, its checkout here, :mode,
`worktree' or `in-place', :slug and :base; or a line telling why it
cannot be made here."
  (let* ((id (drover-task--remote-string (plist-get message :task) 200))
         (title (drover-task--remote-string (plist-get message :title) 300))
         (entry (drover-task-repository (drover-task--remote-string (plist-get message :repo) 200)))
         (checkout (and entry (drover-task-checkout entry)))
         (mode (pcase (plist-get message :mode) ("worktree" 'worktree) ("in-place" 'in-place)))
         (slug (drover-task--remote-string (plist-get message :slug) 100))
         (base (pcase (plist-get message :base)
                 ("fresh" 'fresh) ("head" 'head)
                 ((and (pred stringp) base) (and (string-match-p "\\`[A-Za-z0-9._/-]\\{1,200\\}\\'" base) base)))))
    (cond
     ((not (and id title)) "no task named")
     ((not entry) (format "no repository %s here" (plist-get message :repo)))
     ((not (and checkout (file-directory-p checkout))) (format "no checkout of %s here" (car entry)))
     ((not mode) "a task works in a worktree or in place here")
     ((not (and slug (string-match-p drover-task--slug-regexp slug))) "no name of a known shape")
     ((not base) "no base of a known shape")
     (t (list :id id :title title :entry entry :checkout checkout :mode mode :slug slug :base base)))))

(defun drover-task--remote-start (peer message reply)
  "Start for PEER the task MESSAGE asks, answering through REPLY.
Its repository is one of `drover-task-repositories' with a checkout
here; its place is made as here, in no window, and a session started
there, in none either, under the goal MESSAGE's :goal asks, if any.
The answer tells where it works."
  (let ((place (drover-task--remote-new-place message)))
    (cond
     ((stringp place) (funcall reply nil place))
     ((eq (drover-task--remote-agent message) 'refused) (funcall reply nil "no agent of a known shape"))
     (t
      (let ((checkout (plist-get place :checkout)))
        ;; Before its place is made: an agent refused makes nothing.
        (drover-task--agent-refusal
         (list :agent (drover-task--remote-agent message) :checkout checkout)
         (lambda (why)
           (drover-with-reporting "remote task start"
             (if why
                 (funcall reply nil why)
               (drover-repo-facts
                checkout
                (lambda (facts)
                  (drover-with-reporting "remote task start"
                    (drover-task--remote-prepare
                     peer message reply
                     (drover-task--remote-plan message place
                                               (drover-task--how facts (drover-task--message-overrides
                                                                        message))))))))))))))))

(defun drover-task--remote-plan (message place how)
  "Return the plan making PLACE, the new place MESSAGE, a peer's request, asks.
PLACE is as `drover-task--remote-new-place' returns it; HOW is how its
repository works (see `drover-task--how'), read here, as the peer's
heading overrides it.  Its session starts in no window."
  (let* ((entry (plist-get place :entry))
         (checkout (plist-get place :checkout))
         (mode (plist-get place :mode)))
    (list :id (plist-get place :id) :title (drover-bound-line (plist-get place :title))
          :jira (drover-task--remote-string (plist-get message :jira) 40)
          :body (and (stringp (plist-get message :body))
                     (drover-bound-text (plist-get message :body) 400 drover-task-org-body-limit))
          :slug (plist-get place :slug) :kind mode :repo (car entry) :entry entry :checkout checkout
          :target (or (plist-get how :target) (drover-git-default-branch checkout t) "main")
          :branch-prefix (or (plist-get (cdr entry) :branch-prefix) "")
          :base-choice (plist-get place :base) :carry (eq (plist-get message :carry) t)
          :directory (and (eq mode 'in-place) checkout) :hidden t
          :agent (drover-task--remote-agent message)
          :placement (plist-get how :placement) :setup (plist-get how :setup)
          :teardown (plist-get how :teardown) :checks (plist-get how :checks)
          :how-note (plist-get how :how-note))))

(defun drover-task--remote-prepare (peer message reply plan)
  "Make the place of PLAN, as MESSAGE asks for PEER, then a session there.
REPLY tells where and how it works.  PLAN is as `drover-task--remote-plan'
makes it."
  (drover-task-prepare
   plan
   (lambda (outcome)
     (drover-with-reporting "remote task start"
       (pcase-let* ((`(,plan . ,why) outcome)
                    (made (list :worktree (or (plist-get plan :worktree) :false)
                                :directory (or (plist-get plan :directory) :false)
                                :branch (or (plist-get plan :branch) :false)
                                :base (or (plist-get plan :base) :false)
                                :base-ref (or (plist-get plan :base-ref) :false)
                                :how (or (and (eq (plist-get plan :kind) 'worktree) (plist-get plan :how-note))
                                         :false))))
         (cond
          ((and why (not (plist-get plan :made)) (eq (plist-get plan :kind) 'worktree)) (funcall reply nil why))
          (why (funcall reply (append (list :failure why) made)))
          (t (drover-task--remote-begin peer message plan made reply))))))))

(defun drover-task--remote-begin (peer message plan made reply)
  "Start the session of PLAN for PEER, under MESSAGE's :goal if any, telling REPLY.
MADE is what the answer tells of the place, a plist."
  (let ((goal (plist-get message :goal))
        (answer (lambda (session goal)
                  (if (stringp session)
                      (funcall reply (append (list :failure (concat "no session started: " session)) made))
                    (funcall reply (append (list :key (vector (symbol-name (drover-session-backend session))
                                                              (drover-session-id session))
                                                 :title (or (drover-session-title session) :false)
                                                 :goal (or (plist-get goal :id) :false))
                                           made))))))
    (if (and (consp goal) (keywordp (car goal)))
        (progn
          (require 'drover-remote-goal)
          (drover-remote-goal-task-start peer goal (list :id (plist-get plan :id) :title (plist-get plan :title))
                                         (append (list :hidden t) plan)
                                         (lambda (session goal)
                                           (drover-with-reporting "remote task goal"
                                             (funcall answer session goal)))))
      (drover-task-start-session plan t (lambda (session) (funcall answer session nil))))))

(defun drover-task--remote-continue (peer message reply)
  "Start for PEER a session in the place of a task of this host, telling REPLY.
MESSAGE names the task, its repository of `drover-task-repositories',
and its place: a worktree of that repository's checkout here whose
marker names the task, or the checkout itself, for a task working in
place.  The session starts in no window, under MESSAGE's :goal if
any."
  (let* ((id (drover-task--remote-string (plist-get message :task) 200))
         (title (drover-task--remote-string (plist-get message :title) 300))
         (entry (drover-task-repository (drover-task--remote-string (plist-get message :repo) 200)))
         (checkout (and entry (drover-task-checkout entry)))
         (worktree (let ((path (drover-task--remote-string (plist-get message :worktree) 1024)))
                     (and path (file-name-absolute-p path) (file-name-as-directory (drover-task-canonical path)))))
         (in-place (eq (plist-get message :in-place) t))
         (marker (and worktree (file-directory-p worktree) (drover-task-git-read-marker worktree))))
    (cond
     ((not (and id title)) (funcall reply nil "no task named"))
     ((not (and entry checkout (file-directory-p checkout)))
      (funcall reply nil (format "no checkout of %s here" (plist-get message :repo))))
     ((and worktree (not (file-directory-p worktree))) (funcall reply nil (format "no worktree %s here" worktree)))
     ((and worktree (not (equal (plist-get marker :id) id)))
      (funcall reply nil (format "%s serves no task %s here" worktree id)))
     ((and worktree (not (drover-task-same-file-p (drover-task-git-main-checkout worktree) checkout)))
      (funcall reply nil (format "%s is no worktree of %s here" worktree (car entry))))
     ((not (or worktree in-place)) (funcall reply nil "no place named"))
     ((eq (drover-task--remote-agent message) 'refused) (funcall reply nil "no agent of a known shape"))
     (t
      (let ((plan (list :id id :title (drover-bound-line title)
                        :jira (drover-task--remote-string (plist-get message :jira) 40)
                        :body (and (stringp (plist-get message :body))
                                   (drover-bound-text (plist-get message :body) 400 drover-task-org-body-limit))
                        :slug (drover-task--remote-string (plist-get message :slug) 100)
                        :kind (if worktree 'worktree 'in-place) :repo (car entry) :entry entry :checkout checkout
                        :worktree worktree :directory (file-name-as-directory (or worktree checkout))
                        :branch (drover-task--remote-string (plist-get message :branch) 200) :hidden t
                        :agent (drover-task--remote-agent message))))
        (drover-task--agent-refusal
         plan
         (lambda (why)
           (drover-with-reporting "remote task session"
             (if why
                 (funcall reply nil why)
               (drover-task--remote-begin peer message plan nil reply))))))))))

(defun drover-task--remote-finish (message reply)
  "Finish for a peer the task MESSAGE asks, answering through REPLY.
Only a worktree of a repository of `drover-task-repositories' here,
whose marker names the task, is finished, never prompting: uncommitted
changes are told back unless the peer said to discard them."
  (let* ((id (drover-task--remote-string (plist-get message :task) 200))
         (entry (drover-task-repository (drover-task--remote-string (plist-get message :repo) 200)))
         (checkout (and entry (drover-task-checkout entry)))
         (worktree (let ((path (drover-task--remote-string (plist-get message :worktree) 1024)))
                     (and path (file-name-absolute-p path) (file-name-as-directory (drover-task-canonical path)))))
         (directory (drover-task--remote-string (plist-get message :directory) 1024))
         (branch (drover-task--remote-string (plist-get message :branch) 200))
         (marker (and worktree (file-directory-p worktree) (drover-task-git-read-marker worktree))))
    (cond
     ((not id) (funcall reply nil "no task named"))
     ((and (not worktree) directory)
      (funcall reply (list :note (format "nothing to clean up in %s" directory))))
     ((not (and entry checkout (file-directory-p checkout)))
      (funcall reply nil (format "no checkout of %s here" (plist-get message :repo))))
     ((not worktree) (funcall reply nil "no worktree named"))
     ((and (file-directory-p worktree) (not (equal (plist-get marker :id) id)))
      (funcall reply nil (format "%s serves no task %s here" worktree id)))
     ((and (file-directory-p worktree)
           (not (drover-task-same-file-p (drover-task-git-main-checkout worktree) checkout)))
      (funcall reply nil (format "%s is no worktree of %s here" worktree (car entry))))
     (t
      (drover-repo-facts
       checkout
       (lambda (facts)
         (drover-with-reporting "remote task finish"
                                (let* ((how (drover-task--how facts (drover-task--message-overrides message)))
                                       (exists (file-directory-p worktree))
                                       (plan (list :id id :title (or (drover-task--remote-string (plist-get message :title) 300) id)
                                                   :jira (drover-task--remote-string (plist-get message :jira) 40)
                                                   :repo (car entry) :entry entry :checkout checkout
                                                   :target (or (plist-get how :target) (drover-git-default-branch checkout t) "main")
                                                   :checks (plist-get how :checks) :teardown (plist-get how :teardown)
                                                   :worktree worktree :directory worktree :branch branch
                                                   :pr (drover-task--remote-string (plist-get message :pr) 300)
                                                   :method (plist-get how :finish) :exists exists)))
                                  (if-let* ((why (and exists (plist-get how :finish-unknown))))
                                      (funcall reply nil why)
                                    (drover-task-git
                                     (if exists worktree checkout) (if exists '("status" "--porcelain=v1" "--untracked-files=all") '("--version"))
                                     (lambda (status)
                                       (drover-with-reporting "remote task finish"
                                                              (let ((dirty (and exists (drover-task-git-parse-status (plist-get status :output)))))
                                                                (if (and dirty (not (eq (plist-get message :discard) t)))
                                                                    (funcall reply (list :dirty (string-join (seq-take dirty 10) ", ")))
                                                                  (let ((finish
                                                                         (lambda (pr-state)
                                                                           (let ((cleanup (or (not (eq (plist-get plan :method) 'pr))
                                                                                              (and pr-state (not (equal (plist-get pr-state :state) "OPEN"))))))
                                                                             (if (and pr-state (equal (plist-get pr-state :state) "OPEN"))
                                                                                 (funcall reply nil (format "its pull request is still open: %s" (plist-get plan :pr)))
                                                                               (drover-task-finish-plan
                                                                                (append (list :dirty dirty :pr-state pr-state :cleanup cleanup) plan) t
                                                                                (lambda (outcome)
                                                                                  (funcall reply (append (list :note (or (plist-get outcome :note) :false)
                                                                                                               :removed (if (plist-get outcome :removed) t :false))
                                                                                                         (and (plist-get outcome :failure)
                                                                                                              (list :failure (plist-get outcome :failure)))
                                                                                                         (and (plist-get outcome :pr)
                                                                                                              (list :pr (plist-get outcome :pr))))))))))))
                                                                    (if (and (eq (plist-get plan :method) 'pr) (plist-get plan :pr) exists)
                                                                        (drover-task-run worktree drover-task-gh-program
                                                                                         (list "pr" "view" (plist-get plan :pr) "--json" "state,headRefOid")
                                                                                         (lambda (result)
                                                                                           (let ((data (and (plist-get result :ok)
                                                                                                            (ignore-errors (json-parse-string (plist-get result :output)
                                                                                                                                              :object-type 'plist)))))
                                                                                             (if data
                                                                                                 (funcall finish (list :state (plist-get data :state)
                                                                                                                       :head (plist-get data :headRefOid)))
                                                                                               (funcall reply nil (concat "gh pr view failed: "
                                                                                                                          (drover-task-git-why result))))))
                                                                                         :timeout 30)
                                                                      (funcall finish nil)))))))))))))))))

(defun drover-task-remote-answer (peer access message reply)
  "Answer the request MESSAGE of PEER, of ACCESS, about tasks, through REPLY.
Its :kind is \"start\", starting a task, or \"session\", a session in
the place of one, for an access starting sessions, `act' or `full';
\"finish\", finishing one, \"sweep\", listing the worktrees that may
go (see `drover-task-sweep-list'), or \"sweep-remove\", removing one
\(see `drover-task-sweep-remove'), for `full' access.  A session under
a goal (:goal) takes `full' access: its checks run commands here.
REPLY takes the answer, or nil and why it is refused."
  (pcase (plist-get message :kind)
    ((and (or "start" "session") (guard (let ((goal (plist-get message :goal)))
                                          (and goal (not (eq goal :false)) (not (eq access 'full))))))
     (funcall reply nil (format "%s has %s access: a goal runs its checks here, which takes full" peer access)))
    ("start"
     (if (memq access '(act full))
         (drover-task--remote-start peer message reply)
       (funcall reply nil (format "%s has %s access, which starts no task" peer access))))
    ("session"
     (if (memq access '(act full))
         (drover-task--remote-continue peer message reply)
       (funcall reply nil (format "%s has %s access, which starts no session" peer access))))
    ("finish"
     (if (eq access 'full)
         (drover-task--remote-finish message reply)
       (funcall reply nil (format "%s has %s access, which finishes no task" peer access))))
    ((or "sweep" "sweep-remove")
     (cond
      ((not (eq access 'full))
       (funcall reply nil (format "%s has %s access, which sweeps no worktree" peer access)))
      ((equal (plist-get message :kind) "sweep")
       (drover-task-sweep-list (lambda (found) (funcall reply (list :repos (drover-task--sweep-wire found))))))
      (t (drover-task--remote-sweep-remove message reply))))
    ("fanout"
     (cond
      ((not (memq access '(act full)))
       (funcall reply nil (format "%s has %s access, which fans out no task" peer access)))
      ((and (eq (plist-get message :goal) t) (not (eq access 'full)))
       (funcall reply nil (format "%s has %s access: a goal runs its checks here, which takes full" peer access)))
      (t (require 'drover-fanout)
         (drover-fanout-remote-answer peer message reply))))
    (_ (funcall reply nil "unknown request about tasks"))))

;;;; What other hosts write on headings

(defun drover-task-write (id properties &optional note marker)
  "Write PROPERTIES and NOTE on the heading of task ID, when this host holds it.
At MARKER when given, else where `drover-task-org-marker' finds it, as
`drover-task-org-write' takes them; what the heading tells is read
anew.  Return non-nil once written, nil when this host holds no
heading of ID."
  (when-let* ((at (or marker (drover-task-org-marker id))))
    (unwind-protect
        (progn (drover-task-org-write at properties note)
               (drover-task-read at id)
               t)
      (unless (eq at marker)
        (set-marker at nil)))))

(defvar drover-task--remote-writers (make-hash-table :test #'equal)
  "The tasks peers may write the attempts of on their headings, by (ID . PEER).
Those asked to fan out since Emacs started (see `drover-fanout').")

(defun drover-task-remote-writes (id peer)
  "Let PEER write where the attempts of task ID work on its heading.
As a host fanning out a task of this one makes its attempts: see
`drover-task-remote-write'."
  (puthash (cons id peer) t drover-task--remote-writers))

(defconst drover-task--remote-property-regexp
  (concat "\\`" (regexp-opt drover-task-attempt-property-names) "\\(?:_[2-9]\\|_[1-9][0-9]\\)?\\'")
  "What the name of a property a peer writes on a heading may be.")

(defun drover-task-remote-held-p (message)
  "Return non-nil when this host holds the heading of the task MESSAGE names.
Its ID is :task; the heading is found as `drover-task-org-marker' finds
it, in the file the ID locations name or a buffer visiting one:
nothing is searched."
  (when-let* ((id (drover-task--remote-string (plist-get message :task) 200))
              (marker (drover-task-org-marker id)))
    (set-marker marker nil)
    t))

(defun drover-task-remote-write (peer access message)
  "Write on its task's heading what PEER, of ACCESS, says of the attempts it runs.
MESSAGE holds the task's ID (:task), properties (:props, [NAME VALUE]
each, VALUE false removing it), a LOGBOOK note (:note) and the host the
fan-out runs for (:for), which an older drover leaves out.  Only the
properties of attempts' places, DROVER_HOST naming PEER, on the
heading of a task PEER was asked to fan out, or one of whose attempts
works there already, or, for a peer of act or full access, of a task
it fans out for another host, this host holding its heading; anything
else is refused whole, and told.  Return nil once written, else why
not, a line."
  (let* ((id (drover-task--remote-string (plist-get message :task) 200))
         (for (drover-task--remote-string (plist-get message :for) 200))
         (marker (and id (drover-task-org-marker id)))
         (raw (plist-get message :props))
         (properties (and (vectorp raw) (length< raw 100)
                          (mapcar (lambda (pair)
                                    (and (vectorp pair) (length= pair 2)
                                         (stringp (aref pair 0))
                                         (string-match-p drover-task--remote-property-regexp (aref pair 0))
                                         (or (eq (aref pair 1) :false)
                                             (and (stringp (aref pair 1)) (length< (aref pair 1) 1025)
                                                  (not (string-match-p "[\n\r]" (aref pair 1)))))
                                         (cons (aref pair 0) (and (stringp (aref pair 1)) (aref pair 1)))))
                                  raw)))
         (note (and (stringp (plist-get message :note)) (drover-bound-text (plist-get message :note) 20 4000))))
    (unwind-protect
        (if-let* ((why (cond
                        ((not marker) (format "the heading of task %s is not found here" id))
                        ((not (or (gethash (cons id peer) drover-task--remote-writers)
                                  (seq-some (lambda (attempt) (equal (plist-get attempt :host) peer))
                                            (plist-get (drover-task-read marker id) :attempts))
                                  (and for (memq access '(act full)))))
                         (format "it may not write on the heading of task %s: it runs none of its attempts%s" id
                                 (if for (format ", and has %s access here" access) "")))
                        ((or (memq nil properties) (not (listp properties))
                             (seq-some (lambda (property)
                                         (and (string-prefix-p "DROVER_HOST" (car property)) (cdr property)
                                              (not (equal (cdr property) peer))))
                                       properties))
                         (format "what it wrote on the heading of task %s is no attempt of its" id)))))
            (progn (drover-warn "%s: %s, refused" peer why)
                   why)
          (drover-task-write id properties note marker)
          nil)
      (when marker
        (set-marker marker nil)))))

;;;; The mode

(defvar drover-task--oc-timer nil
  "The timer reading the first prompts of OpenCode's sessions, or nil.")

(defvar drover-task--oc-ticked nil
  "Non-nil once OpenCode's first prompts were read for the tasks they link.")

(defun drover-task--oc-tick ()
  "Have OpenCode's first prompts read now and then, while lists show.
Their sessions serve the tasks they link (see
`drover-opencode-read-first-prompts')."
  (drover-with-reporting "task prompts of OpenCode"
    (when (and (fboundp 'drover-opencode-read-first-prompts)
               (or (not drover-task--oc-ticked)
                   (seq-some (lambda (buffer) (and (buffer-local-value 'drover-view-p buffer)
                                                   (get-buffer-window buffer t)))
                             (buffer-list))))
      (setq drover-task--oc-ticked t)
      (when (drover-opencode-read-first-prompts drover-task-prompt-days)
        (clrhash drover-task--prompts)
        (drover-task--changed)
        (drover-task--views-changed)))))

;;;###autoload
(define-minor-mode drover-task-mode
  "Show the tasks of sessions in drover's lists, and their projects' colours.
Lists then show the project of a session's task, its Org category, in
its colour, group sessions by task (=g) and filter them by project
\(=p).  See `drover-task-start' for what tasks are."
  :global t
  :group 'drover
  (if drover-task-mode
      (progn
        (setq drover-session-task-function #'drover-task--session-task)
        (add-hook 'enable-theme-functions #'drover-task--theme-changed)
        (add-hook 'disable-theme-functions #'drover-task--theme-changed)
        (unless (timerp drover-task--oc-timer)
          (setq drover-task--oc-timer (run-with-timer 2 60 #'drover-task--oc-tick))))
    (when (eq drover-session-task-function #'drover-task--session-task)
      (setq drover-session-task-function nil))
    (remove-hook 'enable-theme-functions #'drover-task--theme-changed)
    (remove-hook 'disable-theme-functions #'drover-task--theme-changed)
    (when (timerp drover-task--oc-timer)
      (cancel-timer drover-task--oc-timer))
    (setq drover-task--oc-timer nil))
  (when (fboundp 'drover-view-settings-changed)
    (drover-view-settings-changed)))

;; Package reloaders read it: turned on while on, as after drover's
;; files load anew, the mode sets up what lists read again.
(put 'drover-task-mode 'restart-on-reload t)

;; Loaded once peers were told this host's sessions, which told no task
;; then: they are told the tasks now.
(when drover-task-changed-hook
  (drover-task--changed))

(provide 'drover-task)
;;; drover-task.el ends here
