;;; drover-anvil.el --- Agents acting on drover's sessions through Anvil  -*- lexical-binding: t; -*-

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

;; MCP tools, served by Anvil, through which agents list, read, start,
;; fork, prompt, wait on, answer, interrupt and archive the sessions
;; drover knows, of every harness and host, through drover's operations
;; as the user's commands do, start the task of an Org heading, have
;; their own session prompted after an event such as a restart, schedule
;; prompts for later, once or recurring, and fire events:
;; `drover-anvil-enable' registers them with Anvil,
;; `drover-anvil-disable' removes them.
;;
;; Agents may do everything the tools offer, on every session of every
;; host, but take over work another session owns: drover refuses only
;; what cannot be done, and a call acting on a session that owns open
;; work, or starting a session on a task another session owns, unless
;; its caller is the owner or the call carries an override, which the
;; harness asks the user for (see `drover-owners').  What a harness
;; lets its agents call is the harness's permissions to say.  The caller is
;; the session whose agent calls, as its client tells it
;; (`drover-anvil-callers'): OpenCode names it in each call's `_meta',
;; and Claude Code records the conversation of the process that started
;; Anvil's bridge.  No session waits on itself, on a session above it,
;; whose turn waits for its own, nor on a session waiting on it: such a
;; wait would only end at its timeout.  Every call is logged, in
;; `drover-anvil-log-file'; a log that cannot be written is warned
;; about, and the call goes on.
;;
;; What ends later (a turn, a recap, a session starting) is a job:
;; while the client waits (`anvil-server-can-defer-p', Anvil's stdio
;; bridge), the tool answers once the job did, Anvil polling it, never
;; Emacs waiting; otherwise the tool answers with the job, whose answer
;; `drover-job' returns once there.  Outputs are bounded: lines and
;; texts as drover bounds them, lists to `drover-anvil-list-limit'
;; sessions; nothing of the hosts' or services' credentials is told.
;;
;; The file needs Anvil only once the tools are registered: it declares
;; what it uses of it.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'iso8601)
(require 'drover-core)
(require 'drover-model)
(require 'drover-links)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 47))
  (load "drover-core" nil t))

(declare-function anvil-server-register-tool "ext:anvil-server" (handler &rest properties))
(declare-function anvil-server-unregister-tool "ext:anvil-server" (tool-id &optional server-id))
(declare-function anvil-server-defer "ext:anvil-server" (poll &rest keys))
(declare-function anvil-server-can-defer-p "ext:anvil-server" ())
(declare-function drover-claude-code-pid-session-id "drover-claude-code" (pid))
(declare-function drover-remote-peer-named "drover-remote" (host))
(declare-function drover-remote-session-key "drover-remote" (name key))
(declare-function drover-remote-start-later "drover-remote"
                  (name directory local harness engine choose text callback))
(declare-function drover-remote-schedule-later "drover-remote-schedule"
                  (session when text argument by callback &optional options))
(defvar anvil-server-request-meta)
(defvar anvil-server-transport-pid)

;;;; Options

(defgroup drover-anvil nil
  "Agents acting on drover's sessions through Anvil's MCP tools."
  :group 'drover
  :prefix "drover-anvil-")

(defcustom drover-anvil-server-id "emacs-eval"
  "Identifier of Anvil's server the tools are registered with."
  :type 'string
  :group 'drover-anvil)

(defcustom drover-anvil-callers '(drover-anvil-opencode-caller drover-anvil-claude-code-caller)
  "Functions naming the session whose agent calls a tool.
Each is called with the `_meta' of the call, an alist, and returns the
key of the calling session, (BACKEND . ID), or nil; the first non-nil
wins.  A function may look at the call's transport too, as
`drover-anvil-claude-code-caller' does."
  :type '(repeat function)
  :group 'drover-anvil)

(defcustom drover-anvil-wait-timeout 600
  "Seconds `drover-session-wait' waits by default."
  :type 'natnum
  :group 'drover-anvil)

(defcustom drover-anvil-wait-limit 3600
  "Seconds `drover-session-wait' waits at most, whatever the agent asks."
  :type 'natnum
  :group 'drover-anvil)

(defcustom drover-anvil-list-limit 200
  "Sessions `drover-sessions' lists at most in one answer."
  :type 'natnum
  :group 'drover-anvil)

(defcustom drover-anvil-log-file nil
  "File logging every call of the tools, or nil for the default.
The default is anvil.log in `drover-state-directory'.  Each line tells
when, which tool, the caller, the session, what came of it and a
bounded note.  Past `drover-anvil-log-size' bytes, the file is renamed
with the suffix .1, over the one before, and a new one begins."
  :type '(choice (const :tag "In drover's state directory" nil) file)
  :group 'drover-anvil)

(defcustom drover-anvil-log-size 1048576
  "Bytes past which the log of the tools begins anew, the older one kept."
  :type 'natnum
  :group 'drover-anvil)

;;;; Text and data

(defun drover-anvil--line (value &optional limit)
  "Return VALUE, a string, as a plain line of LIMIT characters at most, or nil."
  (and (stringp value)
       (not (string-empty-p value))
       (substring-no-properties (drover-bound-line value limit))))

(defun drover-anvil--text (value &optional lines limit)
  "Return VALUE, a string, as a plain text bounded to LINES and LIMIT, or nil."
  (and (stringp value)
       (not (string-blank-p value))
       (substring-no-properties (drover-bound-text value lines limit))))

(defun drover-anvil--time (time)
  "Return TIME, a float time or nil, as an ISO 8601 string, or nil."
  (and (numberp time) (> time 0)
       (format-time-string "%FT%T%z" time)))

(defun drover-anvil--read-time (value)
  "Return VALUE, epoch seconds or an ISO 8601 string, as a float time, or nil."
  (cond
   ((numberp value) (float value))
   ((and (stringp value) (string-match-p "\\`[0-9]+\\(?:\\.[0-9]+\\)?\\'" value))
    (string-to-number value))
   ((and (stringp value) (< (length value) 64))
    (condition-case nil
        (float-time (encode-time (iso8601-parse value)))
      (error nil)))))

(defun drover-anvil--true-p (value)
  "Return non-nil when VALUE, a parameter received, means true."
  (or (eq value t) (equal value "true")))

(defun drover-anvil--false-p (value)
  "Return non-nil when VALUE, a parameter received, means false."
  (or (eq value :json-false) (equal value "false")))

(defun drover-anvil--compact (alist)
  "Return ALIST without its entries whose value is nil."
  (seq-remove (lambda (entry) (null (cdr entry))) alist))

(defun drover-anvil--json (alist)
  "Return ALIST, without its nil entries, as JSON text."
  (let ((json-encoding-pretty-print nil))
    (json-encode (drover-anvil--compact alist))))

(define-error 'drover-anvil-refused "Refused")

(defconst drover-anvil--refusal-length 20000
  "Characters at most of a refusal.
One may name the values that work, or each item of a list refused,
however many, in a few hundred characters each: past it, the refusal
is cut, and nothing of the call is kept.")

(defun drover-anvil--refuse (format-string &rest args)
  "Signal that the tool refuses, as FORMAT-STRING and ARGS tell, to the agent.
The error is Anvil's tool error, which the agent reads."
  (signal (if (get 'anvil-server-tool-error 'error-conditions) 'anvil-server-tool-error 'drover-anvil-refused)
          (list (drover-bound-line (apply #'format-message format-string args) drover-anvil--refusal-length))))

;;;; Keys

(defun drover-anvil-key-string (session)
  "Return the key of SESSION as the tools name it, a string.
BACKEND/ID, and for a session of another host, which its proxy names
by its owner's key, BACKEND/OWNER-BACKEND/ID."
  (let ((id (drover-session-id session)))
    (if (consp id)
        (format "%s/%s/%s" (drover-session-backend session) (car id) (cdr id))
      (format "%s/%s" (drover-session-backend session) id))))

(defun drover-anvil--parse-key (string)
  "Return the key STRING names, (BACKEND . ID), or nil.
Only registered backends are named: nothing is interned."
  (when (and (stringp string) (< (length string) 512)
             (string-match "\\`\\([^/]+\\)/\\(.+\\)\\'" string))
    (let* ((backend (intern-soft (match-string 1 string)))
           (rest (match-string 2 string)))
      (when (and backend (memq backend (drover-backends)))
        (if (drover-backend-property backend :remote)
            (when (string-match "\\`\\([^/]+\\)/\\(.+\\)\\'" rest)
              (when-let* ((owner (intern-soft (match-string 1 rest))))
                (cons backend (cons owner (match-string 2 rest)))))
          (cons backend rest))))))

(defun drover-anvil--session (string)
  "Return the live session STRING names, or refuse."
  (let ((key (drover-anvil--parse-key string)))
    (or (and key (drover-index-session key))
        (drover-anvil--refuse "No live session %s: list them with drover-sessions"
                              (drover-bound-line (format "%s" string) 200)))))

(defun drover-anvil--link (session)
  "Return the target of the Org link to SESSION, or nil.
As `org-store-link' stores it, such as agent-session:opencode/ses_1,
naming its host for a session of another: what an agent writes in an
Org heading, where a key is no link, a terminal's naming no
conversation.  Nil while its conversation is not known yet, and for an
engine links do not name (see `drover-links-conversation')."
  (when-let* ((conversation (drover-links-conversation session)))
    (drover-anvil--line (drover-links-link conversation) 300)))

;;;; The caller

(defun drover-anvil-opencode-caller (meta)
  "Return the key of the OpenCode session META names, or nil.
OpenCode names the session calling an MCP tool in the call's `_meta',
as ai.opencode/sessionID."
  (let ((id (alist-get 'ai.opencode/sessionID meta)))
    (and (stringp id)
         (string-match-p "\\`[A-Za-z0-9_-]\\{1,128\\}\\'" id)
         (cons 'opencode id))))

(defconst drover-anvil--client-depth 3
  "How many processes above Anvil's bridge are looked at for its client.
The client is the bridge's parent, or above it when a program, such as
cmd or env, starts the bridge for it.")

(defun drover-anvil--claude-code-conversation (pid)
  "Return the conversation of the nearest Claude Code process above PID, or nil.
PID is a process identifier, as `process-attributes' takes it, of this
machine, even in a remote directory.  The walk stops at a process
started after the one below it: it took the identifier of a process
that ended.  See `drover-anvil-claude-code-caller'."
  (let* ((default-directory temporary-file-directory)
         (attributes (process-attributes pid))
         (depth 0)
         (id nil))
    (while (and attributes (null id) (< depth drover-anvil--client-depth))
      (let* ((parent (alist-get 'ppid attributes))
             (above (and (natnump parent) (> parent 0) (process-attributes parent)))
             (start (alist-get 'start attributes))
             (parent-start (alist-get 'start above)))
        (setq depth (1+ depth)
              attributes (and above
                              (not (and start parent-start (time-less-p start parent-start)))
                              above))
        (when attributes
          (setq id (drover-claude-code-pid-session-id parent)))))
    id))

(defun drover-anvil-claude-code-caller (_meta)
  "Return the key of the Claude Code session calling the tool, or nil.
Claude Code names no session in a call's `_meta'.  It starts Anvil's
stdio bridge, a process for each of its sessions, which tells its
process (`anvil-server-transport-pid'), and it records the conversation
each of its processes runs, rewritten as /clear or /resume switches it
\(`drover-claude-code-pid-session-id').  The caller is the session
listed for the conversation of the nearest Claude Code process above
the bridge, among `drover-anvil--client-depth' processes (see
`drover-index-conversation'): a front end's buffer showing the
conversation before its transcript.  A conversation drover has not
learned yet, as that of a terminal just started, names none."
  (when-let* (((featurep 'drover-claude-code))
              (pid (bound-and-true-p anvil-server-transport-pid))
              ((natnump pid))
              (id (drover-anvil--claude-code-conversation pid)))
    (drover-index-conversation (cons 'claude-code id))))

(defun drover-anvil--caller ()
  "Return the key of the session calling the tool, or nil when unknown."
  (let ((meta (and (boundp 'anvil-server-request-meta) anvil-server-request-meta)))
    (when (listp meta)
      (seq-some (lambda (function)
                  (drover-with-reporting "Anvil caller"
                    (funcall function meta)))
                drover-anvil-callers))))

(defun drover-anvil--above (key)
  "Return the keys of the sessions above the session KEY, nearest first."
  (let ((above nil)
        (seen (make-hash-table :test #'equal)))
    (while (and key (not (gethash key seen)))
      (puthash key t seen)
      (setq key (drover-index-parent key))
      (when key
        (push key above)))
    (nreverse above)))

(defun drover-anvil--busy-with-caller-p (caller key)
  "Return non-nil when the session KEY is CALLER, or a session above it.
Its turn waits for the caller's: waiting for it would wait for the
caller itself."
  (and caller (or (equal key caller) (member key (drover-anvil--above caller)))))

;;;; Projects

(defvar drover-anvil--started (make-hash-table :test #'equal)
  "The sessions agents started through the tools, by key.
Each maps to the key of the session that started it.")

(defun drover-anvil--worktree-main (dotgit)
  "Return the main worktree of the repository of DOTGIT, a .git file, or nil.
DOTGIT is the file a linked worktree has in place of a directory."
  (when-let* ((text (with-temp-buffer
                      (insert-file-contents dotgit nil 0 4096)
                      (buffer-string)))
              ((string-match "\\`gitdir: *\\(.+?\\)[ \t\r]*$" text))
              (gitdir (expand-file-name (drover--native-file-name (match-string 1 text))
                                        (file-name-directory dotgit)))
              (commondir (expand-file-name "commondir" gitdir))
              ((file-readable-p commondir))
              (common (with-temp-buffer
                        (insert-file-contents commondir nil 0 4096)
                        (string-trim (buffer-string))))
              (common (directory-file-name (expand-file-name (drover--native-file-name common) gitdir))))
    (and (equal (file-name-nondirectory common) ".git")
         (file-name-directory common))))

(defvar drover-anvil--roots nil
  "The projects of the directories looked at during a call, by directory, or nil.
A call looking at many sessions binds it to a table, so that each
directory's repository is looked for once.")

(defun drover-anvil--project-root (directory)
  "Return the project of DIRECTORY, as a true directory name, or nil.
It is the main worktree of DIRECTORY's repository, the same for every
worktree of it, else DIRECTORY itself; nil for no DIRECTORY."
  (when (and (stringp directory) (not (file-remote-p directory)))
    (let ((directory (file-name-as-directory (expand-file-name directory))))
      (or (and drover-anvil--roots (gethash directory drover-anvil--roots))
          (let* ((top (ignore-errors (locate-dominating-file directory ".git")))
                 (dotgit (and top (expand-file-name ".git" top)))
                 (root (file-name-as-directory
                        (file-truename (cond ((null top) directory)
                                             ((file-directory-p dotgit) top)
                                             ((ignore-errors (drover-anvil--worktree-main dotgit)))
                                             (t top))))))
            (when drover-anvil--roots
              (puthash directory root drover-anvil--roots))
            root)))))

(defun drover-anvil--in-project-p (caller directory)
  "Return non-nil when DIRECTORY is in the project of the session CALLER, a key."
  (when-let* ((record (and caller (drover-index-session caller)))
              ((null (drover-session-host record)))
              (own (drover-session-directory record))
              ((stringp directory))
              ((not (file-remote-p directory))))
    (equal (drover-anvil--project-root own) (drover-anvil--project-root directory))))

;;;; The log

(defun drover-anvil--log-file ()
  "Return the file logging the calls of the tools."
  (or drover-anvil-log-file (expand-file-name "anvil.log" drover-state-directory)))

(defun drover-anvil--log (tool caller key outcome &optional note)
  "Log the call of TOOL by CALLER on the session KEY, with its OUTCOME and NOTE.
CALLER and KEY are keys or nil, OUTCOME a word, NOTE a string or nil.
Return non-nil once logged; a failure is warned about, once in a while,
since what agents do then leaves no account."
  (let ((file (drover-anvil--log-file))
        (line (concat (format-time-string "%FT%T%z")
                      "\t" tool
                      "\tcaller=" (if caller (drover-anvil--key-of caller) "-")
                      "\tsession=" (if key (drover-anvil--key-of key) "-")
                      "\t" outcome
                      (if note (concat "\t" (replace-regexp-in-string "[\t\n]+" " " (drover-bound-line note 300))) "")
                      "\n")))
    (condition-case err
        (let ((inhibit-message t)
              (message-log-max nil)
              (coding-system-for-write 'utf-8-unix)
              (attributes (file-attributes file)))
          (make-directory (file-name-directory file) t)
          (when (and attributes (> (file-attribute-size attributes) drover-anvil-log-size))
            (rename-file file (concat file ".1") t))
          (write-region line nil file t 'silent)
          t)
      (error
       (when (drover--report-due-p (list "Anvil tools log" (car-safe err)))
         (drover-warn "Agents' calls of drover's tools go unlogged: %s cannot be written: %s"
                      (abbreviate-file-name file) (drover-error-message err)))
       nil))))

;;;; Jobs

;; A job is a plist: :tool, :caller and :key, as logged; :state,
;; `pending', `done' or `failed'; :value, the answer, an alist, or the
;; failure's message; :poll, a function of the job's identifier run as
;; it is polled, settling it when it can; :deadline, past which
;; :timeout, a function of the identifier returning the answer,
;; settles it, or it fails; :finally, a function of the identifier run
;; once it settled; :born, :settled; and what its tool notes as it
;; goes.  Functions name their job by its identifier, never hold it.

(defvar drover-anvil--jobs (make-hash-table :test #'equal)
  "The jobs of the tools, by identifier.")

(defvar drover-anvil--job-counter 0
  "Counter of the identifiers of jobs.")

(defconst drover-anvil--job-keep 600
  "Seconds a job settled and not taken is kept.")

(defun drover-anvil--job-get (id property)
  "Return PROPERTY of the job ID."
  (plist-get (gethash id drover-anvil--jobs) property))

(defun drover-anvil--job-put (id property value)
  "Set PROPERTY of the job ID, if any, to VALUE."
  (when-let* ((job (gethash id drover-anvil--jobs)))
    (puthash id (plist-put job property value) drover-anvil--jobs)))

(defun drover-anvil--sweep ()
  "Forget the jobs settled and never taken, and those pending, long ago.
That is `drover-anvil--job-keep' seconds after they settled, or after
their deadline."
  (let ((now (float-time))
        (gone nil))
    (maphash (lambda (id job)
               (when (if (eq (plist-get job :state) 'pending)
                         (> now (+ (plist-get job :deadline) drover-anvil--job-keep))
                       (> now (+ (plist-get job :settled) drover-anvil--job-keep)))
                 (push id gone)))
             drover-anvil--jobs)
    (mapc #'drover-anvil--drop gone)))

(cl-defun drover-anvil--job (tool caller key &key poll (seconds 30) timeout finally)
  "Start a job of TOOL for CALLER on the session KEY, and return its identifier.
POLL, TIMEOUT and FINALLY are its functions, SECONDS how long it may
take; see the plist of jobs."
  (drover-anvil--sweep)
  (let ((id (format "j%d-%d" (cl-incf drover-anvil--job-counter) (truncate (float-time)))))
    (puthash id (list :tool tool :caller caller :key key :state 'pending
                      :poll poll :timeout timeout :finally finally
                      :born (float-time) :deadline (+ (float-time) seconds))
             drover-anvil--jobs)
    id))

(defun drover-anvil--settle (id state value &optional outcome)
  "Settle the job ID, pending, in STATE, `done' or `failed', with VALUE.
Its outcome is logged, as OUTCOME, a word, by default STATE's name, and
its :finally run."
  (when (eq (drover-anvil--job-get id :state) 'pending)
    (drover-anvil--job-put id :state state)
    (drover-anvil--job-put id :value value)
    (drover-anvil--job-put id :settled (float-time))
    (drover-anvil--log (drover-anvil--job-get id :tool) (drover-anvil--job-get id :caller)
                       (drover-anvil--job-get id :key) (or outcome (symbol-name state))
                       (if (stringp value) value (alist-get 'outcome value)))
    (when-let* ((finally (drover-anvil--job-get id :finally)))
      (drover-with-reporting "Anvil job"
        (funcall finally id)))))

(defun drover-anvil--done (id value)
  "Settle the job ID with VALUE, an alist."
  (drover-anvil--settle id 'done value))

(defun drover-anvil--fail (id message)
  "Fail the job ID, telling MESSAGE."
  (drover-anvil--settle id 'failed (drover-bound-line (format "%s" (or message "failed"))
                                                       drover-anvil--refusal-length)))

(defun drover-anvil--fail-text (id message)
  "Fail the job ID, telling MESSAGE, a text of several lines, its end if long."
  (drover-anvil--settle id 'failed (drover-bound-text (string-trim (format "%s" message)) 400
                                                       drover-anvil--refusal-length t)))

(defun drover-anvil--refuse-job (id message)
  "Fail the job ID, logged as refused, telling MESSAGE."
  (drover-anvil--settle id 'failed (drover-bound-line message drover-anvil--refusal-length) "refused"))

(defun drover-anvil--drop (id)
  "Forget the job ID, settling it first if pending: no one waits for it."
  (drover-anvil--settle id 'failed "no one waits for it any more")
  (remhash id drover-anvil--jobs))

(defun drover-anvil--advance (id)
  "Poll the job ID, if pending: run its :poll, then its :timeout past its deadline."
  (when (eq (drover-anvil--job-get id :state) 'pending)
    (when-let* ((poll (drover-anvil--job-get id :poll)))
      (condition-case err
          (drover-quietly
            (funcall poll id))
        (error (drover-anvil--fail id (drover-error-message err)))))
    (when (and (eq (drover-anvil--job-get id :state) 'pending)
               (> (float-time) (drover-anvil--job-get id :deadline)))
      (if-let* ((timeout (drover-anvil--job-get id :timeout)))
          (condition-case err
              (drover-anvil--done id (funcall timeout id))
            (error (drover-anvil--fail id (drover-error-message err))))
        (drover-anvil--fail id "it did not end in time")))))

(defun drover-anvil--take (id)
  "Return the answer of the job ID as JSON text once settled, else nil.
The job is forgotten once its answer is taken.
A job failed signals its message, as the tool's error."
  (drover-anvil--advance id)
  (pcase (drover-anvil--job-get id :state)
    ('nil (drover-anvil--refuse "No job %s: its answer was taken, or it was forgotten"
                                (drover-bound-line (format "%s" id) 64)))
    ('pending nil)
    (state (let ((value (drover-anvil--job-get id :value)))
             (remhash id drover-anvil--jobs)
             (if (eq state 'done)
                 (drover-anvil--json value)
               (drover-anvil--refuse "%s" value))))))

(defun drover-anvil--answer (id)
  "Return what the tool starting the job ID answers.
The job's answer when there already; while the client waits, a
deferral answering once the job did; otherwise the job, for
`drover-job'."
  (or (drover-anvil--take id)
      (let ((seconds (+ 30 (max 0 (- (drover-anvil--job-get id :deadline) (float-time))))))
        (if (and (fboundp 'anvil-server-can-defer-p) (anvil-server-can-defer-p))
            (anvil-server-defer (lambda () (drover-anvil--take id))
                                :seconds seconds
                                :cancel (lambda () (drover-anvil--drop id)))
          (drover-anvil--json
           `((pending . t) (job . ,id)
             (note . "This client cannot wait for the answer: call drover-job with this job until it is not pending")))))))

;;;; Calling backends for a job

(defun drover-anvil--call (id function &rest arguments)
  "Call FUNCTION with ARGUMENTS for the job ID, failing it on an error."
  (condition-case err
      (drover-quietly
        (apply function arguments))
    (error (drover-anvil--fail id (drover-error-message err)))))

(defun drover-anvil--else (id)
  "Return a function of a message and more arguments failing the job ID."
  (lambda (&optional message &rest _)
    (drover-with-reporting "Anvil job"
      (drover-anvil--fail id (or message "refused")))))

;;;; Owners

;; One owner per item (see `drover-owners'): a call acting on a session
;; that owns open work, or starting a session on a task another session
;; owns, is refused unless its caller is the owner, or another session
;; of its host running the owner's bot, or the call carries an override,
;; which the harness asks the user for in every mode.  So is a call
;; starting a session running a bot's agent, which would count as the
;; bot, unless its caller is a run of that bot.

(declare-function drover-owners-check "drover-owners" (subject caller callback))
(declare-function drover-owners-refusal "drover-owners" (tool entries caller))
(declare-function drover-owners-of-record "drover-owners" (session))
(declare-function drover-owners-as-one-p "drover-owners" (a b))
(declare-function drover-owners-start-check "drover-owners" (start caller callback))
(declare-function drover-task-start-host "drover-task" (info choices))
(declare-function drover-task--directory-id "drover-task" (directory))
(declare-function drover-task-prompt-id "drover-task" (text))
(declare-function drover-task-id-of "drover-task" (session))
(declare-function drover-task-read "drover-task" (marker &optional id))

(defun drover-anvil--override (value)
  "Return the reason VALUE, the parameter override, gives, or nil for none.
A blank one is none.  Refuse one that is no text."
  (cond
   ((or (null value) (eq value :json-false) (and (stringp value) (string-blank-p value))) nil)
   ((stringp value) (drover-bound-text (substring-no-properties value) 20 2000))
   (t (drover-anvil--refuse "override is the reason the user should let this call act on work another session owns: a text"))))

(defun drover-anvil--subject-session (session)
  "Return the subject of a check of the work SESSION owns.
See `drover-owners-check'."
  (require 'drover-owners)
  (list :session (drover-owners-of-record session)))

(defun drover-anvil--subject-headings (ids)
  "Return the subject of a check of the tasks of the headings of IDS, or nil.
Nil for no ID."
  (when-let* ((ids (seq-uniq (delq nil ids))))
    (list :headings ids)))

(defun drover-anvil--owned (id caller subject override then &optional start)
  "Call THEN once the job ID, of CALLER, may act on SUBJECT; else fail the job.
SUBJECT is as `drover-owners-check' takes it, or nil for no work owned.
START, for a call starting a session, tells what it runs, as
`drover-owners-start-check' takes it: a session running a bot's agent
is started by that bot's own runs alone.  A call carrying OVERRIDE, the
reason it gives, which the harness asked the user for, acts, the
override logged; so does one whose caller is the session SUBJECT names,
or counts as it, another session of its host running the same bot (see
`drover-owners-as-one-p').  Otherwise the work is looked for on every
host, and a call on work open that another session owns is refused,
naming the owners, as is one starting a bot's session for another
caller: every reason is told at once, the user to be told or the call
made again with an override.  THEN is called at once when everything is
known here."
  (let ((tool (drover-anvil--job-get id :tool))
        (key (drover-anvil--job-get id :key)))
    (cond
     ((and (null subject) (null (plist-get start :agent))) (funcall then))
     (override
      (drover-anvil--log tool caller key "override" override)
      (funcall then))
     (t
      (require 'drover-owners)
      (let* ((calling (and caller
                           (if-let* ((record (drover-index-session caller)))
                               (drover-owners-of-record record)
                             (list :key caller))))
             (owned-p (and subject
                           (not (and calling (eq (car subject) :session)
                                     (drover-owners-as-one-p calling (cadr subject))))))
             (pending (if owned-p 2 1))
             (bot nil)
             (owned nil))
        (if (and (not owned-p) (null (plist-get start :agent)))
            (funcall then)
          (cl-flet ((one ()
                      (when (zerop (cl-decf pending))
                        (drover-anvil--call
                         id (lambda ()
                              (when (eq (drover-anvil--job-get id :state) 'pending)
                                (when-let* ((unchecked (plist-get owned :unchecked)))
                                  (drover-anvil--log tool caller key "unchecked"
                                                     (mapconcat (lambda (entry) (format "%s: %s" (car entry) (cdr entry)))
                                                                unchecked "; ")))
                                (if-let* ((why (drover-anvil--refusal tool (plist-get bot :why) owned calling)))
                                    (drover-anvil--refuse-job id why)
                                  (funcall then))))))))
            (drover-owners-start-check start calling (lambda (result) (setq bot result) (one)))
            (when owned-p
              (drover-owners-check subject calling (lambda (result) (setq owned result) (one)))))))))))

(defun drover-anvil--refusal (tool bot owned caller)
  "Return why TOOL, an agent's tool, is refused, or nil when it is not.
BOT is the first sentence of the refusal of a session started running a
bot's agent, or nil (see `drover-owners-start-check'); OWNED is what
`drover-owners-check' told of the work the call acts on, or nil, for
CALLER, the calling session named as owners are.  Every reason is told,
then what to do: tell the user, or call again with an override."
  (let ((owners (cond
                 ((plist-get owned :failure)
                  (format "Refused: only the owner of open work acts on it, and who owns the work of this call is not known: %s.  Tell the user, or, if the user should let this call through anyway, call %s again with override, saying why: the user is asked to allow it"
                          (plist-get owned :failure) tool))
                 ((plist-get owned :owned)
                  (drover-owners-refusal tool (plist-get owned :owned) caller)))))
    (cond
     ((and bot owners) (concat bot ".  " owners))
     (bot (format "%s.  Tell the user, or, if the user should let this call start it anyway, call %s again with override, saying why: the user is asked to allow it"
                  bot tool))
     (owners))))

;;;; Sessions as data

(defun drover-anvil--requests-data (session)
  "Return the requests of SESSION, as its record summarizes them, as data."
  (vconcat (mapcar (lambda (request)
                     (drover-anvil--compact
                      `((kind . ,(and (symbolp (plist-get request :kind)) (symbol-name (plist-get request :kind))))
                        (summary . ,(drover-anvil--line (plist-get request :summary) 300)))))
                   (seq-take (seq-filter #'listp (drover-session-requests session)) 5))))

(defun drover-anvil--key-of (key)
  "Return the key KEY, of a live session or not, as the tools name it."
  (if-let* ((record (drover-index-session key)))
      (drover-anvil-key-string record)
    (drover-bound-line (if (consp (cdr key))
                           (format "%s/%s/%s" (car key) (cadr key) (cddr key))
                         (format "%s/%s" (car key) (cdr key)))
                       300)))

(defun drover-anvil--session-data (session caller)
  "Return SESSION as data the tools answer with, bounded, for the session CALLER."
  (let* ((key (drover-session-key session))
         (parent (drover-index-parent key)))
    (drover-anvil--compact
     `((key . ,(drover-anvil-key-string session))
       (link . ,(drover-anvil--link session))
       (title . ,(drover-anvil--line (drover-session-display-title session) 160))
       (status . ,(symbol-name (drover-session-status session)))
       (since . ,(drover-anvil--time (drover-session-since session)))
       (updated . ,(drover-anvil--time (drover-session-updated session)))
       (needs_user . ,(and (drover-session-attention-p session) t))
       (summary . ,(drover-anvil--line (drover-session-summary session) 300))
       (requests . ,(and (drover-session-requests session) (drover-anvil--requests-data session)))
       (background . ,(and (drover-session-background session)
                           (vconcat (mapcar (lambda (line) (drover-anvil--line line 160))
                                            (drover-session-background session)))))
       (harness . ,(symbol-name (drover-session-harness session)))
       (engine . ,(and (drover-session-engine session) (symbol-name (drover-session-engine session))))
       (host . ,(drover-anvil--line (drover-session-host session) 100))
       (stale . ,(and (drover-session-stale session) t))
       (project . ,(drover-anvil--line (drover-session-project session) 100))
       (directory . ,(and (stringp (drover-session-directory session))
                          (drover-anvil--line (abbreviate-file-name (drover-session-directory session)) 300)))
       (branch . ,(drover-anvil--line (drover-session-branch session) 100))
       (agent . ,(drover-anvil--line (drover-session-agent session) 60))
       (model . ,(drover-anvil--line (drover-session-model session) 80))
       (effort . ,(drover-anvil--line (drover-session-effort session) 40))
       (provider . ,(drover-anvil--line (drover-session-provider-name session) 60))
       (parent . ,(and parent (drover-anvil--key-of parent)))
       (archived . ,(and (drover-session-archived-p session) t))
       (caller . ,(and caller (equal key caller) t))
       (started_by_caller . ,(and caller (equal (gethash key drover-anvil--started) caller) t))))))

(defun drover-anvil--recap-data (recap)
  "Return RECAP, as `drover-recap' tells it, as data."
  (if-let* ((failure (plist-get recap :failure)))
      `((recap_failure . ,(drover-anvil--line failure 300)))
    (drover-anvil--compact
     `((prompt . ,(drover-anvil--text (plist-get recap :prompt)))
       (reply . ,(drover-anvil--text (plist-get recap :reply)))
       (error . ,(drover-anvil--text (plist-get recap :error)))
       (changes . ,(and (plist-get recap :changes)
                        (vconcat (mapcar (lambda (change)
                                           (drover-anvil--compact
                                            `((file . ,(drover-anvil--line (format "%s" (car change)) 300))
                                              (additions . ,(and (natnump (nth 1 change)) (nth 1 change)))
                                              (deletions . ,(and (natnump (nth 2 change)) (nth 2 change))))))
                                         (seq-take (seq-filter #'consp (plist-get recap :changes)) 50)))))))))

(defun drover-anvil--request-detail (request)
  "Return REQUEST, as a backend's :requests tells it, as data."
  (drover-anvil--compact
   `((id . ,(drover-anvil--line (format "%s" (plist-get request :id)) 200))
     (kind . ,(and (symbolp (plist-get request :kind)) (symbol-name (plist-get request :kind))))
     (title . ,(drover-anvil--line (plist-get request :title) 300))
     (detail . ,(drover-anvil--text (plist-get request :detail) 20 2000))
     (choices . ,(and (plist-get request :choices) (vconcat (seq-take (plist-get request :choices) 3))))
     (fields . ,(and (plist-get request :fields)
                     (vconcat (mapcar (lambda (field)
                                        (let ((body (drover-anvil--text (plist-get field :body)
                                                                        drover-question-body-lines
                                                                        drover-question-body-limit)))
                                          (drover-anvil--compact
                                           `((key . ,(drover-anvil--line (plist-get field :key) 64))
                                             (type . ,(plist-get field :type))
                                             (title . ,(drover-anvil--line (plist-get field :title) 300))
                                             (description . ,(drover-anvil--text (plist-get field :description)))
                                             (body . ,body)
                                             (body_cut . ,(and body (natnump (plist-get field :body-cut))
                                                                  (plist-get field :body-cut)))
                                             (options . ,(and (plist-get field :options)
                                                              (vconcat (mapcar (lambda (option) (drover-anvil--line option 200))
                                                                               (seq-take (plist-get field :options) 50)))))
                                             (custom . ,(if (plist-get field :custom) t :json-false))))))
                                      (seq-take (plist-get request :fields) 20))))))))

;;;; Details fetched for a job

(defun drover-anvil--fetch-details (id session recap requests)
  "Fetch for the job ID the RECAP of SESSION's last turn and what its REQUESTS ask.
Each when non-nil; they arrive in the job's :recap and :requests, nil
until then."
  (when recap
    (drover-anvil--job-put id :recap-asked t)
    (drover-anvil--call id #'drover-recap session
                        (lambda (recap)
                          (drover-anvil--job-put id :recap (or recap '(:failure "no recap"))))))
  (when requests
    (drover-anvil--job-put id :requests-asked t)
    (if (not (drover-supports-p session :requests))
        (drover-anvil--job-put id :requests 'none)
      (drover-anvil--call id #'drover-backend-call session :requests
                          (lambda (requests)
                            (drover-with-reporting "Anvil requests"
                              (drover-anvil--job-put id :requests (or requests 'none))))))))

(defun drover-anvil--details-ready-p (id)
  "Return non-nil once every detail the job ID asked for arrived."
  (not (or (and (drover-anvil--job-get id :recap-asked) (null (drover-anvil--job-get id :recap)))
           (and (drover-anvil--job-get id :requests-asked) (null (drover-anvil--job-get id :requests))))))

(defun drover-anvil--details (id)
  "Return the details the job ID fetched, as data, with a note on those missing."
  (let ((recap (drover-anvil--job-get id :recap))
        (requests (drover-anvil--job-get id :requests)))
    (append
     (and recap (drover-anvil--recap-data recap))
     (pcase requests
       ((or 'nil 'none) nil)
       (`(:failure ,message . ,_) `((requests_failure . ,(drover-anvil--line message 300))))
       (_ `((pending_requests . ,(vconcat (mapcar #'drover-anvil--request-detail
                                                  (seq-take (seq-filter #'consp requests) 20)))))))
     (and (not (drover-anvil--details-ready-p id))
          '((details_note . "Some details did not arrive in time"))))))

;;;; Listing

(defun drover-anvil--split (value)
  "Return VALUE, a string of words or an array of strings, as a list of words."
  (cond
   ((vectorp value) (delq nil (mapcar (lambda (item) (and (stringp item) (string-trim item))) value)))
   ((stringp value) (split-string value "[ ,]+" t))))

(defun drover-anvil--matcher (status harness project host attention query subagents caller)
  "Return a predicate of a session matching the filters of `drover-sessions'.
STATUS, HARNESS, PROJECT, HOST, ATTENTION, QUERY and SUBAGENTS are its
parameters; CALLER the calling session's key."
  (let ((statuses (drover-anvil--split status))
        (harnesses (drover-anvil--split harness))
        (root (cond ((member project '("here" ".")) 'caller)
                    ;; Absolute as this host spells it: c:/... on Windows.
                    ((and (stringp project) (file-name-absolute-p project))
                     (drover-anvil--project-root project))))
        (query (and (stringp query) (not (string-blank-p query)) (downcase query))))
    (when (and (eq root 'caller) (null caller))
      (drover-anvil--refuse "The project \"here\" needs the caller, which its client does not name"))
    (lambda (session)
      (and (or (null statuses) (member (symbol-name (drover-session-status session)) statuses))
           (or (null harnesses) (member (symbol-name (drover-session-harness session)) harnesses))
           (cond
            ((eq root 'caller) (and (null (drover-session-host session))
                                    (drover-anvil--in-project-p caller (drover-session-directory session))))
            (root (and (null (drover-session-host session))
                       (equal (drover-anvil--project-root (drover-session-directory session)) root)))
            ((and (stringp project) (not (string-empty-p project)))
             (equal (downcase (or (drover-session-project session) "")) (downcase project)))
            (t t))
           (pcase host
             ((or 'nil "") t)
             ((or "local" "here") (null (drover-session-host session)))
             (_ (and (drover-session-host session)
                     (or (equal (drover-session-host session) host)
                         (equal (drover-host-label (drover-session-host session)) host)))))
           (or (not (drover-anvil--true-p attention)) (drover-session-attention-p session))
           (or (not (drover-anvil--false-p attention)) (not (drover-session-attention-p session)))
           (or (drover-anvil--true-p subagents)
               (null (drover-index-parent (drover-session-key session)))
               (equal (drover-session-key session) caller))
           (or (null query)
               (string-search query (downcase (or (drover-session-display-title session) ""))))))))

(defun drover-anvil--tool-sessions (&optional status harness project host attention query subagents limit)
  "List the live sessions drover knows, the most urgent first.
STATUS, HARNESS, PROJECT, HOST, ATTENTION, QUERY and SUBAGENTS filter
them, LIMIT bounds them, as the parameters below tell.

MCP Parameters:
  status - Statuses to keep, comma-separated, among waiting, failed,
      done, retrying, working and idle
  harness - Harnesses to keep, comma-separated, such as opencode,
      claude-code-ide, agent-shell, claude-code or codex
  project - A project's name, \"here\" for the caller's project, or a
      directory, whose repository's sessions to keep
  host - \"local\" for this host's sessions, or a host's name
  attention - (boolean) true for the sessions needing the user alone,
      false for the others
  query - Text their titles hold
  subagents - (boolean) true to list subagents too
  limit - (integer) Sessions listed at most, 30 by default"
  (drover-start)
  (let ((caller (drover-anvil--caller))
        (drover-anvil--roots (make-hash-table :test #'equal)))
    (let* ((match (drover-anvil--matcher status harness project host attention query subagents caller))
           (limit (max 1 (min drover-anvil-list-limit (if (natnump limit) limit 30))))
           (sessions (drover-sort (seq-filter match (drover-index-sessions)))))
      (drover-anvil--log "drover-sessions" caller nil "done" (format "%d listed" (length sessions)))
      (drover-anvil--json
       `((caller . ,(and caller (drover-anvil--key-of caller)))
         (count . ,(length sessions))
         (sessions . ,(vconcat (mapcar (lambda (session) (drover-anvil--session-data session caller))
                                       (seq-take sessions limit))))
         (truncated . ,(and (> (length sessions) limit) t)))))))

;;;; Reading

(defun drover-anvil--now-data (key caller)
  "Return the session KEY as it stands now, as data for CALLER.
A session no longer live is told gone."
  (if-let* ((record (drover-index-session key)))
      (drover-anvil--session-data record caller)
    `((key . ,(drover-anvil--key-of key)) (gone . t))))

(defun drover-anvil--tool-session (key &optional recap)
  "Read the session KEY: what it is, where it stands, its last turn.
Unless RECAP is false, the recap of its last turn comes too, the
user's last prompt and the agent's reply, and what its pending
requests ask.

MCP Parameters:
  key - The session's key, as drover-sessions tells it
  recap - (boolean) false to leave out the last turn and the requests'
      details, true by default"
  (drover-start)
  (let* ((caller (drover-anvil--caller))
         (session (drover-anvil--session key))
         (key (drover-session-key session))
         (recap (not (drover-anvil--false-p recap))))
    (let ((id (drover-anvil--job
               "drover-session" caller key :seconds 20
               :poll (lambda (id)
                       (when (drover-anvil--details-ready-p id)
                         (drover-anvil--done id (append (drover-anvil--now-data key caller)
                                                        (drover-anvil--details id)))))
               :timeout (lambda (id)
                          (append (drover-anvil--now-data key caller) (drover-anvil--details id))))))
      (if recap
          (drover-anvil--fetch-details id session t (and (drover-session-requests session) t))
        (drover-anvil--done id (drover-anvil--now-data key caller)))
      (drover-anvil--answer id))))

;;;; Waiting

(defvar drover-anvil--waits (make-hash-table :test #'equal)
  "The waits of the tools, by caller.
Each caller's key maps to the identifiers of the jobs of its waits.")

(defvar drover-anvil--sent (make-hash-table :test #'equal)
  "When a prompt last went to each session through the tools, by key.")

(defun drover-anvil--waited-by (caller)
  "Return the keys of the sessions the session CALLER waits for through the tools."
  (delq nil (mapcar (lambda (id) (drover-anvil--job-get id :key))
                    (gethash caller drover-anvil--waits))))

(defun drover-anvil--waits-for-p (from to)
  "Return non-nil when the session FROM waits for the session TO.
Through these tools, directly or through other sessions waiting."
  (let ((seen (make-hash-table :test #'equal))
        (stack (list from))
        (found nil))
    (while (and stack (not found))
      (let ((key (pop stack)))
        (unless (gethash key seen)
          (puthash key t seen)
          (dolist (next (drover-anvil--waited-by key))
            (if (equal next to)
                (setq found t)
              (push next stack))))))
    found))

(defun drover-anvil--outcome (session)
  "Return how the turn of SESSION, ended or waiting for the user, came out, a word."
  (pcase (drover-session-status session)
    ('waiting "needs_user")
    ('failed "failed")
    (_ "ended")))

(defun drover-anvil--wait-poll (id key since caller recap)
  "Poll the wait of the job ID on the session KEY, for CALLER.
SINCE is the time after which the turn awaited ends, or nil; RECAP non-nil
to fetch the last turn's recap once it ended."
  (let ((record (drover-index-session key)))
    (cond
     ((null record)
      (drover-anvil--done id `((outcome . "gone") (key . ,(drover-anvil--key-of key))
                               (note . "The session is no longer live: archived, deleted, or its host gone"))))
     ((drover-session-busy-p record)
      (drover-anvil--job-put id :active t))
     ((drover-anvil--job-get id :settling)
      (when (or (drover-anvil--details-ready-p id)
                (> (float-time) (drover-anvil--job-get id :settling)))
        (drover-anvil--done id (append `((outcome . ,(drover-anvil--outcome record))
                                         (waited . ,(round (- (float-time) (drover-anvil--job-get id :born)))))
                                       (drover-anvil--session-data record caller)
                                       (drover-anvil--details id)))))
     ((or (drover-anvil--job-get id :active)
          (null since)
          (>= (max (or (drover-session-since record) 0) (or (drover-session-updated record) 0)) since))
      ;; Its turn ended: the details follow, for a few seconds at most.
      (drover-anvil--job-put id :settling (+ (float-time) 15))
      (drover-anvil--fetch-details id record recap
                                   (and recap (eq (drover-session-status record) 'waiting)))
      (drover-anvil--wait-poll id key since caller recap)))))

(defun drover-anvil--tool-wait (key &optional timeout since recap)
  "Wait until the turn of the session KEY ends, or it needs the user.
A turn that ended with work left running in the background ends once
the session went on with the work's report (see
`drover-session-busy-p').  TIMEOUT bounds the wait, SINCE tells
which turn, RECAP whether its recap comes, as the parameters below tell.
Emacs never waits: the client does, while Anvil polls.

MCP Parameters:
  key - The session's key, as drover-sessions tells it
  timeout - (integer) Seconds to wait at most, 600 by default
  since - The time after which the turn awaited ends, seconds since
      the epoch or ISO 8601; by default, when the last prompt sent
      through these tools went, else any turn not running counts
  recap - (boolean) false to leave out the turn's recap, true by default"
  (drover-start)
  (let* ((caller (drover-anvil--caller))
         (session (drover-anvil--session key))
         (key (drover-session-key session))
         (since (or (drover-anvil--read-time since) (gethash key drover-anvil--sent)))
         (seconds (max 1 (min drover-anvil-wait-limit
                              (if (natnump timeout) timeout drover-anvil-wait-timeout))))
         (recap (not (drover-anvil--false-p recap))))
    (when-let* ((why (cond ((equal key caller) "a session cannot wait for itself")
                           ((drover-anvil--busy-with-caller-p caller key)
                            "its turn waits for the caller's: waiting for it would wait for itself")
                           ((and caller (drover-anvil--waits-for-p key caller))
                            "it waits for the caller: waiting for it would wait for itself"))))
      (drover-anvil--log "drover-session-wait" caller key "refused" why)
      (drover-anvil--refuse "%s: %s" (drover-anvil-key-string session) why))
    (drover-anvil--log "drover-session-wait" caller key "waiting" (format "%ds" seconds))
    (let ((id (drover-anvil--job
               "drover-session-wait" caller key :seconds seconds
               :poll (lambda (id) (drover-anvil--wait-poll id key since caller recap))
               :timeout (lambda (_id)
                          (append `((outcome . "timeout") (waited . ,seconds))
                                  (drover-anvil--now-data key caller)))
               :finally (lambda (id)
                          (when caller
                            (let ((left (delete id (gethash caller drover-anvil--waits))))
                              (if left
                                  (puthash caller left drover-anvil--waits)
                                (remhash caller drover-anvil--waits))))))))
      (when caller
        (push id (gethash caller drover-anvil--waits)))
      (drover-anvil--answer id))))

;;;; Prompting

(defun drover-anvil--prompt (prompt)
  "Return PROMPT, a prompt received, or refuse it."
  (cond
   ((not (and (stringp prompt) (not (string-blank-p prompt))))
    (drover-anvil--refuse "The prompt is empty"))
   (t (substring-no-properties prompt))))

(defun drover-anvil--signature (caller &optional there)
  "Return the line naming the session CALLER as a prompt's sender, or nil.
\"From agent session LINK, not the user:\", LINK an Org link to CALLER
described by its title, else its title quoted: a prompt an agent sends
reads as the user's otherwise, and its reader acts on it as a decision
of the user's.  THERE non-nil, the prompt goes to another host, and
the link names this one.  Nil when CALLER is unknown."
  (when-let* ((record (and caller (drover-index-session caller))))
    (let* ((title (replace-regexp-in-string
                   "[ \n\r\t]+" " "
                   (replace-regexp-in-string "[][]" "" (format "%s" (drover-session-display-title record)))))
           (conversation (drover-links-conversation record))
           (conversation (if (and there conversation (null (plist-get conversation :host)))
                             (plist-put (copy-sequence conversation) :host drover-host)
                           conversation)))
      (format "From agent session %s, not the user:"
              (if conversation
                  (format "[[%s][%s]]" (drover-links-link conversation) (drover-bound-line title 120))
                (format "\"%s\"" (drover-bound-line title 120)))))))

(defun drover-anvil--signed (caller target prompt &optional there)
  "Return PROMPT the session CALLER sends to the session TARGET, signed.
Its first line names CALLER (see `drover-anvil--signature').  A prompt
to CALLER itself, or one beginning with a command, which the line
would keep from running, goes as it is, and so does one from a caller
unknown.  TARGET is a session record, or nil for a session to start;
THERE non-nil, that session starts on another host."
  (let ((there (or there (and target (drover-session-host target) t))))
    (if-let* (((not (string-prefix-p "/" prompt)))
              ((not (and target caller (equal (drover-session-key target) caller))))
              (signature (drover-anvil--signature caller there)))
        (concat signature "\n\n" prompt)
      prompt)))

(defun drover-anvil--prompt-note (prompt)
  "Return a note on PROMPT for the log: its length and beginning."
  (format "%d characters: %s" (length prompt) (drover-bound-line prompt 80)))

(defun drover-anvil--tool-send (key prompt &optional override)
  "Send PROMPT to the session KEY, as its front end delivers prompts.
OpenCode queues it or steers the running turn with it, as it delivers
prompts sent while a turn runs; a terminal or a shell takes it only
with no draft typed and no turn running, and the tool says why not,
but another host's queues it until it can, which the outcome
\"queued\" tells, with why.  A session that owns open work, an item it
took or a task it served first, takes a prompt from itself alone, or
with OVERRIDE (see `drover-anvil--owned').

MCP Parameters:
  key - The session's key, as drover-sessions tells it
  prompt - The prompt, Markdown
  override - Why this call should act though another session owns the
      work, after drover refused it naming the owner: the user is
      asked to allow it, and drover logs it.  Never without a refusal"
  (drover-start)
  (let* ((caller (drover-anvil--caller))
         (session (drover-anvil--session key))
         (key (drover-session-key session))
         (prompt (drover-anvil--signed caller session (drover-anvil--prompt prompt)))
         (override (drover-anvil--override override)))
    (unless (drover-supports-p session :submit)
      (drover-anvil--refuse "%s takes no prompt from an agent" (drover-anvil-key-string session)))
    (when-let* (((drover-session-buffer session))
                (blocker (drover-backend-property session :blocker))
                (why (drover-with-reporting "Anvil prompt"
                       (funcall blocker session))))
      (drover-anvil--log "drover-session-send" caller key "refused" why)
      (drover-anvil--refuse "%s cannot take a prompt now: %s" (drover-anvil-key-string session) why))
    (drover-anvil--log "drover-session-send" caller key "acting" (drover-anvil--prompt-note prompt))
    (let ((id (drover-anvil--job "drover-session-send" caller key :seconds 60)))
      (drover-anvil--owned
       id caller (drover-anvil--subject-session session) override
       (lambda ()
         (condition-case err
             (drover-quietly
               (drover-unarchive-to-send session))
           (error (drover-anvil--fail id (drover-error-message err))))
         (when (eq (drover-anvil--job-get id :state) 'pending)
           (drover-anvil--call
            id #'drover-backend-call session :submit prompt
            (lambda (&optional queued &rest _)
              (drover-with-reporting "Anvil prompt"
                (let ((now (float-time)))
                  (puthash key now drover-anvil--sent)
                  (drover-anvil--done id `((outcome . ,(if (stringp queued) "queued" "sent"))
                                           (key . ,(drover-anvil--key-of key))
                                           (sent_at . ,now)
                                           (note . ,(if (stringp queued)
                                                        (format "Its host queued it: %s" queued)
                                                      "Wait for its turn with drover-session-wait")))))))
            (drover-anvil--else id)))))
      (drover-anvil--answer id))))

;;;; Starting

(defun drover-anvil--match-model (name models)
  "Return the model of MODELS NAME names, or nil.
NAME is PROVIDER/ID, an identifier or a display name, case ignored."
  (let ((wanted (downcase name)))
    (seq-find (lambda (model)
                (or (and (drover-model-provider-id model)
                         (equal (downcase (concat (drover-model-provider-id model) "/" (drover-model-id model)))
                                wanted))
                    (equal (downcase (drover-model-id model)) wanted)
                    (equal (downcase (or (drover-model-name model) "")) wanted)))
              models)))

(defun drover-anvil--find-model (name directory)
  "Return the model NAME names among those offered in DIRECTORY, or refuse.
NAME is PROVIDER/ID, an identifier or a display name."
  (or (drover-anvil--match-model name (drover-models directory))
      (drover-anvil--refuse "No model %s is offered in %s" (drover-bound-line name 100)
                            (abbreviate-file-name directory))))

(defun drover-anvil--find-variant (effort model)
  "Return the variant EFFORT names, a symbol, for MODEL, or refuse."
  (cond
   ((null effort) nil)
   ((and model (drover-model-variants-known model))
    (or (car (seq-find (lambda (variant)
                         (or (equal (symbol-name (car variant)) effort)
                             (equal (plist-get (cdr variant) :effort) effort)))
                       (drover-model-variants model)))
        (drover-anvil--refuse "%s runs no effort %s" (drover-model-label model) (drover-bound-line effort 40))))
   ((string-match-p "\\`[a-z0-9-]\\{1,20\\}\\'" effort) (intern effort))
   (t (drover-anvil--refuse "No effort %s" (drover-bound-line effort 40)))))

(defun drover-anvil--startable-backends ()
  "Return the backends starting sessions here, the user's preferred first.
See `drover-preferred-backends'."
  (drover-preferred-backends
   (seq-filter (lambda (backend)
                 (and (functionp (drover-backend-property backend :create))
                      (drover-backend-engines backend)))
               (drover-backends))))

(defun drover-anvil--tool-create (&optional harness directory prompt model effort agent title engine host override)
  "Start a session, without showing it, and send it PROMPT; return its key.
HARNESS, DIRECTORY, MODEL, EFFORT, AGENT, TITLE, ENGINE and HOST tell
what starts where, as the parameters below tell.  A session that would
serve the task of a heading another session owns, its first prompt
linking the heading or its directory a worktree of the task, is started
by the owner alone, and one running a bot's agent by that bot's own
runs alone, or with OVERRIDE (see `drover-anvil--owned').

MCP Parameters:
  harness - The harness starting it, such as opencode, claude-code-ide
      or agent-shell; the user's preferred by default, the first of
      `drover-prompt-new-targets' installed
  directory - Its directory, the caller's by default; on another host,
      one of that host's, where the caller's directory maps there by
      default
  host - The host starting it, by name, such as core; this one by
      default
  prompt - Its first prompt, Markdown; none to start it idle
  model - Its model, PROVIDER/ID or ID, the harness's default otherwise
  effort - Its reasoning effort, a variant of the model, such as high
  agent - Its agent, such as build or plan.  A bot's agent is started
      by that bot's own runs alone
  title - Its title
  engine - The engine it runs, for a harness running several
  override - Why this call should act though another session owns the
      work, or start a session of a bot's agent, after drover refused
      it: the user is asked to allow it, and drover logs it.  Never
      without a refusal"
  (drover-start)
  (let ((override (drover-anvil--override override)))
    (if-let* ((name (drover-anvil--peer-of host)))
        (drover-anvil--create-there name harness directory prompt model effort agent title engine override)
      (drover-anvil--create-here harness directory prompt model effort agent title engine override))))

(defun drover-anvil--start-subject (prompt &optional directory)
  "Return the subject of a check of the tasks a session started would serve.
The session's first prompt is PROMPT, a string or nil, its directory
DIRECTORY, one of this host or nil: it serves the task of the heading
its first prompt links first, and that of a worktree a task made (see
`drover-task-id-of').  Nil when it would serve none."
  (require 'drover-task)
  (drover-anvil--subject-headings
   (list (and (stringp prompt) (drover-task-prompt-id prompt))
         (and (stringp directory) (not (file-remote-p directory)) (file-directory-p directory)
              (drover-task--directory-id directory)))))

(defun drover-anvil--peer-of (host)
  "Return the name of the peer HOST names, or nil for this host; refuse another.
HOST is nil, empty, \"local\" or \"here\", or this host's name, for this
one, else a peer's name or label."
  (cond
   ((or (not (stringp host)) (string-blank-p host)
        (member (downcase host) '("local" "here"))
        (drover-host-local-p host))
    nil)
   ((and (featurep 'drover-remote) (drover-remote-peer-named host)))
   (t (drover-anvil--refuse "No host %s: %s" (drover-bound-line host 60)
                            (if (featurep 'drover-remote)
                                "drover-sessions tells the hosts of the sessions drover knows"
                              "drover-remote-mode is off, so drover knows no other host")))))

(defun drover-anvil--run-data (session given)
  "Return what SESSION, just started, runs, as data the tools answer with.
That is its model, effort and provider, as its record tells them, else,
for a session of this host whose record names no model yet, as its
backend's :options do.  Without a model, and unless GIVEN, non-nil when
the caller named one, model_note says it runs its harness's default."
  (let* ((record-model (drover-session-model session))
         (options (and (not record-model)
                       (null (drover-session-host session))
                       (functionp (drover-backend-property session :options))
                       (drover-with-reporting "Anvil start"
                         (drover-backend-call session :options))))
         (model (plist-get options :model))
         (variant (plist-get options :variant)))
    (drover-anvil--compact
     (if record-model
         `((model . ,(drover-anvil--line record-model 80))
           (effort . ,(drover-anvil--line (drover-session-effort session) 40))
           (provider . ,(drover-anvil--line (drover-session-provider-name session) 60)))
       `((model . ,(and model (drover-anvil--line (or (drover-model-name model) (drover-model-id model)) 80)))
         (effort . ,(and variant (symbolp variant) (drover-anvil--line (symbol-name variant) 40)))
         (provider . ,(and model (drover-anvil--line (or (drover-model-provider-name model)
                                                         (drover-model-provider-id model))
                                                     60)))
         (model_note . ,(and (not model) (not given)
                             "No model was named, and its harness tells none: it runs the harness's default model, which nobody chose.  Name one with model to choose it")))))))

(defun drover-anvil--create-here (harness directory prompt model effort agent title engine override)
  "Start a session on this host, as `drover-anvil--tool-create' tells.
HARNESS, DIRECTORY, PROMPT, MODEL, EFFORT, AGENT, TITLE, ENGINE and
OVERRIDE are its parameters."
  (let* ((caller (drover-anvil--caller))
         (record (and caller (drover-index-session caller)))
         (directory (cond ((and (stringp directory) (not (string-blank-p directory)))
                           (expand-file-name directory))
                          ((and record (stringp (drover-session-directory record))
                                (null (drover-session-host record)))
                           (drover-session-directory record))
                          (t (drover-anvil--refuse "Name the directory: the caller's is unknown"))))
         (startable (drover-anvil--startable-backends))
         (backend (if (and (stringp harness) (not (string-blank-p harness)))
                      (or (seq-find (lambda (backend) (equal (symbol-name backend) harness)) startable)
                          (drover-anvil--refuse "%s starts no session here; %s do"
                                                (drover-bound-line harness 40)
                                                (if startable (mapconcat #'symbol-name startable ", ") "none")))
                    (or (car startable) (drover-anvil--refuse "No harness starts sessions here"))))
         (engines (drover-backend-engines backend))
         (engine (if (and (stringp engine) (not (string-blank-p engine)))
                     (or (seq-find (lambda (candidate) (equal (symbol-name candidate) engine)) engines)
                         (drover-anvil--refuse "%s runs no engine %s" backend (drover-bound-line engine 40)))
                   (car engines)))
         (prompt (and prompt (not (equal prompt "")) (drover-anvil--signed caller nil (drover-anvil--prompt prompt)))))
    (unless (file-directory-p directory)
      (drover-anvil--log "drover-session-create" caller nil "refused" "not a directory")
      (drover-anvil--refuse "%s is not a directory" (abbreviate-file-name directory)))
    (let* ((model (and (stringp model) (not (string-blank-p model)) (drover-anvil--find-model model directory)))
           (_ (when (and model (not (drover-model-runs-on-p model engine)))
                (drover-anvil--refuse "%s does not run %s" (drover-engine-label engine) (drover-model-label model))))
           (variant (drover-anvil--find-variant (and (stringp effort) (not (string-blank-p effort)) effort) model))
           (options (list :agent (and (stringp agent) (not (string-blank-p agent)) (drover-bound-line agent 60))
                          :model model :variant variant
                          :title (and (stringp title) (not (string-blank-p title)) (drover-bound-line title 160))
                          :hidden t)))
      (drover-anvil--log "drover-session-create" caller nil "acting"
                         (format "%s in %s%s" backend (abbreviate-file-name directory)
                                 (if prompt (concat ", " (drover-anvil--prompt-note prompt)) "")))
      (let ((id (drover-anvil--job "drover-session-create" caller nil :seconds 120)))
        (drover-anvil--owned
         id caller (drover-anvil--start-subject prompt directory) override
         (lambda ()
           (drover-anvil--call
            id (drover-backend-property backend :create) directory engine options
            (lambda (session)
              (drover-with-reporting "Anvil start"
                (let ((key (drover-session-key session)))
                  (drover-anvil--job-put id :key key)
                  (when caller
                    (puthash key caller drover-anvil--started))
                  (when prompt
                    (drover-quietly
                      (drover-backend-call session :send prompt nil))
                    (puthash key (float-time) drover-anvil--sent))
                  (drover-anvil--done id `((outcome . "started")
                                           (key . ,(drover-anvil-key-string session))
                                           (link . ,(drover-anvil--link session))
                                           (directory . ,(abbreviate-file-name directory))
                                           ,@(drover-anvil--run-data session model)
                                           (sent . ,(if prompt t :json-false))
                                           (note . ,(if prompt
                                                        "Wait for its first turn with drover-session-wait"
                                                      "Send it a prompt with drover-session-send")))))))
            (drover-anvil--else id)))
         (list :agent (plist-get options :agent)))
        (drover-anvil--answer id)))))

;; On another host, nothing is waited for in the call: the remote layer
;; answers from its process filter, settling the job, which then waits
;; for the session to be listed here, so that its key is of use at once.

(defun drover-anvil--told-link (host engine id)
  "Return the link to the conversation ID of ENGINE on HOST, as its host told it.
Nil unless both are told: a session not listed here yet has no record
to name its conversation."
  (and (symbolp engine) engine (stringp id) (not (string-empty-p id))
       (drover-anvil--line (drover-links-link (list :engine engine :id id :host host)) 300)))

(defun drover-anvil--listed-poll (id)
  "Settle the job ID once the session another host started for it is listed here.
With its :answer, the session's key in its :started; its link is then
the one its record tells, when it tells one, and what it runs is told
as its record tells it (see `drover-anvil--run-data'), the model named
when the job's :model-given is set."
  (when-let* ((key (drover-anvil--job-get id :started))
              (record (drover-index-session key)))
    (let ((answer (copy-alist (drover-anvil--job-get id :answer))))
      (when-let* ((link (drover-anvil--link record)))
        (setf (alist-get 'link answer) link))
      (drover-anvil--done id (append answer (drover-anvil--run-data
                                             record (drover-anvil--job-get id :model-given)))))))

(defun drover-anvil--unlisted-answer (id host)
  "Return what the job ID answers when HOST's session is not listed in time.
Its :answer, telling so; signal an error when HOST never answered."
  (if-let* ((answer (drover-anvil--job-get id :answer)))
      (append answer `((listed . :json-false)
                       (listed_note . ,(format "%s started it, but it is not listed here yet" host))))
    (error "%s did not answer in time" host)))

(defun drover-anvil--create-there (name harness directory prompt model effort agent title engine override)
  "Have the peer NAME start a session, as `drover-anvil--tool-create' tells.
HARNESS, DIRECTORY, PROMPT, MODEL, EFFORT, AGENT, TITLE, ENGINE and
OVERRIDE are its parameters, DIRECTORY one of NAME's.  The task a
worktree there makes its session serve is that host's to tell: the
heading its first prompt links is checked here, on every host."
  (let* ((caller (drover-anvil--caller))
         (record (and caller (drover-index-session caller)))
         (local (and record (null (drover-session-host record)) (drover-session-directory record)))
         (symbol (lambda (value)
                   (and (stringp value) (string-match-p "\\`[a-z0-9-]\\{1,40\\}\\'" value) (intern value))))
         (harness (and (stringp harness) (not (string-blank-p harness))
                       (or (funcall symbol harness) (drover-anvil--refuse "No harness %s" (drover-bound-line harness 40)))))
         (engine (and (stringp engine) (not (string-blank-p engine))
                      (or (funcall symbol engine) (drover-anvil--refuse "No engine %s" (drover-bound-line engine 40)))))
         (directory (and (stringp directory) (not (string-blank-p directory)) (string-trim directory)))
         (prompt (and prompt (not (equal prompt "")) (drover-anvil--signed caller nil (drover-anvil--prompt prompt) t)))
         (model (and (stringp model) (not (string-blank-p model)) model))
         (effort (and (stringp effort) (not (string-blank-p effort)) effort))
         (options (list :agent (and (stringp agent) (not (string-blank-p agent)) (drover-bound-line agent 60))
                        :title (and (stringp title) (not (string-blank-p title)) (drover-bound-line title 160))))
         (choose (lambda (target catalog)
                   (let ((chosen (and model (drover-anvil--match-model model (plist-get catalog :models)))))
                     (cond
                      ((and model (not chosen))
                       (format "No model %s is offered for %s on %s" (drover-bound-line model 100)
                               (plist-get target :label) name))
                      ((and chosen (drover-model-engines chosen)
                            (not (memq (plist-get target :engine) (drover-model-engines chosen))))
                       (format "%s does not run %s" (plist-get target :label) (drover-model-label chosen)))
                      (t (append options (list :model chosen
                                               :variant (drover-anvil--find-variant effort chosen))))))))
         (id nil))
    (drover-anvil--log "drover-session-create" caller nil "acting"
                       (format "%s on %s in %s%s" (or harness "default harness") name (or directory "default directory")
                               (if prompt (concat ", " (drover-anvil--prompt-note prompt)) "")))
    (setq id (drover-anvil--job
              "drover-session-create" caller nil :seconds 150
              :poll #'drover-anvil--listed-poll
              :timeout (lambda (id) (drover-anvil--unlisted-answer id name))))
    (drover-anvil--job-put id :model-given (and model t))
    (drover-anvil--owned
     id caller (drover-anvil--start-subject prompt) override
     (lambda ()
       (drover-remote-start-later
        name directory local harness engine choose prompt
        (lambda (result)
          (drover-with-reporting "Anvil start"
            (if-let* ((why (plist-get result :failure)))
                (drover-anvil--fail id why)
              (let* ((key (drover-remote-session-key name (plist-get result :key)))
                     (unsent (plist-get result :unsent))
                     (sent (and prompt (not unsent))))
                (drover-anvil--job-put id :key key)
                (when caller
                  (puthash key caller drover-anvil--started))
                (when sent
                  (puthash key (float-time) drover-anvil--sent))
                (drover-anvil--job-put
                 id :answer
                 `((outcome . "started")
                   (key . ,(drover-anvil--key-of key))
                   (link . ,(drover-anvil--told-link name (plist-get result :engine) (plist-get result :eid)))
                   (host . ,name)
                   (directory . ,(plist-get result :directory))
                   (harness . ,(symbol-name (plist-get result :backend)))
                   (title . ,(plist-get result :title))
                   (sent . ,(if sent t :json-false))
                   (note . ,(cond (unsent (format "Its harness did not take the prompt: %s; send it with drover-session-send"
                                                  unsent))
                                  (prompt "Wait for its first turn with drover-session-wait")
                                  (t "Send it a prompt with drover-session-send")))))
                (drover-anvil--job-put id :started key)
                (drover-anvil--advance id)))))))
     (list :agent (plist-get options :agent) :host name))
    (drover-anvil--answer id)))

;;;; Tasks

(declare-function drover-task-org-find "drover-task-org" (id callback))
(declare-function drover-task-start-quietly "drover-task" (marker choices callback))
(declare-function drover-task-link "drover-task" (session id))
(declare-function drover-prompt-apply-options "drover-prompt" (session options then &optional else))
(declare-function org-entry-get "org" (epom property &optional inherit literal-nil))
(defvar drover-task-setup-timeout)

(defconst drover-anvil--task-id-regexp "\\`[A-Za-z0-9][A-Za-z0-9_.:-]\\{0,99\\}\\'"
  "What the Org ID of a heading looks like, as links to tasks name it.")

(defun drover-anvil--given (value &optional limit)
  "Return VALUE, a parameter received, trimmed, when it is a nonblank string.
Of LIMIT characters at most, 1000 by default; nil otherwise."
  (and (stringp value)
       (not (string-blank-p value))
       (length< value (or limit 1000))
       (substring-no-properties (string-trim value))))

(defun drover-anvil--task-id (value)
  "Return the Org ID VALUE names, or refuse.
VALUE is the ID itself, or a link to its heading, in Org or in
Markdown: [[id:ID]], [[id:ID][TITLE]], [TITLE](id:ID) or id:ID."
  (let* ((text (drover-anvil--given value))
         (id (cond ((null text) nil)
                   ((drover-task-prompt-id text))
                   ((string-prefix-p "id:" text) (substring text 3))
                   (t text))))
    (if (and id (string-match-p drover-anvil--task-id-regexp id))
        id
      (drover-anvil--refuse "No Org ID in %s: give a heading's ID, or a link to it, [[id:ID]]"
                            (drover-bound-line (format "%s" value) 100)))))

(defun drover-anvil--task-directory (value)
  "Return the directory VALUE names, a parameter received, or nil for none.
Refuse one that is not absolute, or of another machine."
  (when-let* ((directory (drover-anvil--given value)))
    (unless (and (or (file-name-absolute-p directory) (string-prefix-p "~" directory))
                 (not (file-remote-p directory)))
      (drover-anvil--refuse "%s is not a directory of this host, absolute or under ~"
                            (drover-bound-line directory 200)))
    (file-name-as-directory (expand-file-name directory))))

(defun drover-anvil--task-started (id caller result)
  "Settle the job ID, of drover-task-start for CALLER, with RESULT.
RESULT is what `drover-task-start-quietly' answers.  A session of this
host settles it at once; one another host started, once listed here, so
that its key is of use (see `drover-anvil--listed-poll')."
  (if-let* ((why (plist-get result :failure)))
      (drover-anvil--fail id why)
    (let* ((session (plist-get result :session))
           (key (if session (drover-session-key session) (plist-get result :key)))
           (host (plist-get result :host))
           (directory (plist-get result :directory))
           (answer `((outcome . ,(symbol-name (plist-get result :outcome)))
                     (key . ,(if session (drover-anvil-key-string session) (drover-anvil--key-of key)))
                     (link . ,(and session (drover-anvil--link session)))
                     (host . ,(drover-anvil--line host 100))
                     (task . ,(drover-anvil--line (plist-get result :id) 100))
                     (title . ,(drover-anvil--line (plist-get result :title) 160))
                     ;; Another host's directory is named as that host names it.
                     (directory . ,(and (stringp directory)
                                        (drover-anvil--line (if host directory (abbreviate-file-name directory)) 300)))
                     (branch . ,(drover-anvil--line (plist-get result :branch) 200))
                     (note . ,(concat (if-let* ((note (plist-get result :note))) (concat note ".  ") "")
                                      "Its first prompt links the heading and quotes its body: wait for its turn with drover-session-wait")))))
      (when caller
        (puthash key caller drover-anvil--started))
      (puthash key (float-time) drover-anvil--sent)
      (if session
          (drover-anvil--done id (append answer (drover-anvil--run-data session nil)))
        (drover-anvil--job-put id :answer answer)
        (drover-anvil--job-put id :started key)
        (drover-anvil--advance id)))))

(defun drover-anvil--agent (value)
  "Return the agent VALUE names, a parameter received, or nil for none."
  (when-let* ((agent (drover-anvil--given value 200)))
    (drover-bound-line agent 60)))

(defun drover-anvil--tool-task-start (id &optional repo directory host agent override)
  "Start the task of the Org heading ID, as `drover-task-start' does on it.
In no window, asking nothing: its place is made, a worktree of its
repository, its main checkout or a folder, and a session started there,
whose first prompt links the heading and quotes its body.  REPO,
DIRECTORY and HOST choose what the heading leaves open, and AGENT the
agent the session runs, as the parameters below tell; a choice still
open is refused, naming what is missing and the values that work, never
asked, and so is an agent its harness does not offer.  A task working
somewhere already continues: another session starts in its place.  A
task another session owns, serving it first, or that owns an open item
of the heading, is started by its owner alone, and a session running a
bot's agent by that bot's own runs alone, or with OVERRIDE (see
`drover-anvil--owned').

MCP Parameters:
  id - The heading's Org ID, or a link to it, [[id:ID]]
  repo - Its repository, a name of drover-task-repositories, written on
      the heading as DROVER_REPO; for a heading naming several
      repositories, or neither a repository nor a folder
  directory - The folder of a task that works in a folder, absolute or
      under ~, written on the heading as DROVER_FOLDER; for a task
      working in several places already, the one to continue in
  host - The host starting it, by name, such as core; this one by
      default
  agent - The agent its session runs, such as build or plan; the
      harness's default otherwise.  One the harness does not offer is
      refused, those it offers named; a bot's agent is started by that
      bot's own runs alone
  override - Why this call should act though another session owns the
      work, or start a session of a bot's agent, after drover refused
      it: the user is asked to allow it, and drover logs it.  Never
      without a refusal"
  (drover-start)
  (require 'drover-task)
  (let* ((caller (drover-anvil--caller))
         (id (drover-anvil--task-id id))
         (repo (drover-anvil--given repo 200))
         (directory (drover-anvil--task-directory directory))
         (peer (drover-anvil--peer-of host))
         (agent (drover-anvil--agent agent))
         (override (drover-anvil--override override))
         (job nil))
    (drover-anvil--log "drover-task-start" caller nil "acting"
                       (concat "task " id
                               (if repo (concat ", repo " repo) "")
                               (if directory (concat ", in " (abbreviate-file-name directory)) "")
                               (if peer (concat ", on " peer) "")
                               (if agent (concat ", agent " agent) "")))
    (setq job (drover-anvil--job
               "drover-task-start" caller nil
               ;; Its owners are asked of every host, its place is made, then set up, before its session starts.
               :seconds (+ drover-task-setup-timeout 240)
               :poll #'drover-anvil--listed-poll
               :timeout (lambda (job)
                          (if (drover-anvil--job-get job :answer)
                              (drover-anvil--unlisted-answer job peer)
                            (error "The task did not start in time: its place may still be set up, and its session starts once it is; drover-sessions lists it then")))))
    (drover-anvil--call
     job #'drover-task-org-find id
     (lambda (marker)
       (drover-anvil--call
        job (lambda ()
              (if (null marker)
                  (drover-anvil--fail job (format "No heading of ID %s in the Org files drover reads: those visited, and those the ID locations and the agenda name"
                                                  id))
                ;; Read now, so that its owners are told from its heading as found.
                (let* ((info (drover-task-read marker id))
                       (choices (list :repo repo :directory directory :host peer :agent agent)))
                  (drover-anvil--owned
                   job caller (drover-anvil--subject-headings (list id (org-entry-get marker "ID"))) override
                   (lambda ()
                     (drover-task-start-quietly
                      marker choices
                      (lambda (result)
                        (drover-anvil--call job #'drover-anvil--task-started job caller result))))
                   (and agent (list :agent agent :host (drover-task-start-host info choices))))))))))
    (drover-anvil--answer job)))

;;;; Forking

(defun drover-anvil--fork-agent-refusal (session)
  "Say why a fork of SESSION cannot be given an agent, or nil when it can.
A fork runs what its original runs: its agent is set once it exists, as
the prompt sets the options of a running session, which its backend
must apply (see :apply-options and :settable in
`drover-register-backend')."
  (unless (and (drover-session-engine session)
               (drover-supports-p session :apply-options)
               (or (not (drover-supports-p session :settable))
                   (memq :agent (drover-backend-call session :settable))))
    (format "its harness, %s, sets no agent on a running session: leave agent out"
            (drover-harness-name (drover-session-harness session)))))

(defun drover-anvil--fork (id caller session task prompt &optional agent)
  "Fork SESSION in no window for the job ID, of CALLER, and settle it.
The fork is linked to TASK, the ID of an Org heading, when given,
switched to AGENT, when given, then sent PROMPT, when given.  PROMPT
goes as an agent's prompt does, through the backend's :submit when it
has one: a fork holds the thinking of its original's turns, which
OpenCode refuses a turn for unless the prompt consents to lose it, and
a prompt sent as the user's own asks the user.  A fork whose agent
could not be set is sent nothing: the job fails, naming it; so does one
that did not take its prompt."
  (let ((source (drover-anvil-key-string session)))
    (drover-anvil--call
     id #'drover-backend-call session :fork-hidden
     (lambda (fork)
       (drover-anvil--call
        id (lambda ()
             (let ((key (drover-session-key fork))
                   (answer
                    (lambda ()
                      (drover-anvil--done
                       id `((outcome . "forked")
                            (key . ,(drover-anvil-key-string fork))
                            (link . ,(drover-anvil--link fork))
                            (forked_from . ,source)
                            (task . ,task)
                            (agent . ,agent)
                            (directory . ,(and (stringp (drover-session-directory fork))
                                               (drover-anvil--line (abbreviate-file-name (drover-session-directory fork)) 300)))
                            (sent . ,(if prompt t :json-false))
                            (note . ,(if prompt
                                         "Wait for its turn with drover-session-wait"
                                       "It holds the conversation so far: send it a prompt with drover-session-send"))))))
                   (finish nil))
               (setq finish
                     (lambda ()
                       (cond
                        ((null prompt) (funcall answer))
                        ;; An agent's prompt, sent as drover-session-send sends one: nobody is
                        ;; there to consent to what the fork loses of its original's thinking,
                        ;; which its harness then refuses the turn for.
                        ((and (functionp (drover-backend-property fork :submit))
                              (drover-supports-p fork :submit))
                         (drover-anvil--call
                          id #'drover-backend-call fork :submit prompt
                          (lambda (&rest _)
                            (drover-with-reporting "Anvil fork"
                              (puthash key (float-time) drover-anvil--sent)
                              (funcall answer)))
                          (lambda (&optional message &rest _)
                            (drover-with-reporting "Anvil fork"
                              (drover-anvil--fail
                               id (format "The fork exists, %s, but did not take its prompt: %s"
                                          (drover-anvil-key-string fork) (or message "refused")))))))
                        (t
                         (drover-backend-call fork :send prompt nil)
                         (puthash key (float-time) drover-anvil--sent)
                         (funcall answer)))))
               (when caller
                 (puthash key caller drover-anvil--started))
               ;; A fork's first prompt is the original's, which names no item.
               (when task
                 (drover-task-link fork task))
               (if (null agent)
                   (funcall finish)
                 (drover-prompt-apply-options
                  fork (list :agent agent)
                  (lambda () (drover-anvil--call id finish))
                  (lambda (why)
                    (drover-anvil--fail
                     id (format "The fork exists, %s, but its agent could not be set to %s, and it was sent nothing: %s"
                                (drover-anvil-key-string fork) agent why)))))))))
     (drover-anvil--else id))))

(defun drover-anvil--fork-checked (id caller session task prompt agent)
  "Fork SESSION for the job ID, of CALLER, once AGENT is known to be offered.
As `drover-anvil--fork', TASK, PROMPT and AGENT its own.  An AGENT the
harness of SESSION does not offer in its directory fails the job,
naming those it offers, and nothing is forked; one it cannot tell of is
tried."
  (let ((engine (drover-session-engine session))
        (directory (drover-session-local-directory session)))
    (if (not (and agent directory))
        (drover-anvil--fork id caller session task prompt agent)
      (drover-engine-agents-later
       engine directory
       (lambda (names)
         (drover-anvil--call
          id (lambda ()
               (if-let* ((why (drover-agent-refusal agent engine directory names)))
                   (drover-anvil--fail id (concat why ": nothing was forked"))
                 (drover-anvil--fork id caller session task prompt agent)))))))))

(defun drover-anvil--tool-fork (&optional key task prompt agent override)
  "Fork the session KEY whole into a new session, in no window; return its key.
The fork holds the conversation so far, and goes its own way from
there.  TASK links it to an Org heading, AGENT is the agent it runs,
PROMPT is sent to it, as the parameters below tell.  A session whose
harness cannot fork is refused, its harness named: nothing else is
started in its place.  So is an agent its harness does not offer, or
cannot set.  A fork serves the task it is linked to, else its
original's: one of a task another session owns is made by the owner
alone, and one running a bot's agent, given or its original's, by that
bot's own runs alone, or with OVERRIDE (see `drover-anvil--owned').

MCP Parameters:
  key - The session to fork, as drover-sessions tells it; the caller's
      own by default
  task - An Org heading's ID, or a link to it, [[id:ID]]: the fork is
      linked to that heading as its task, which its first prompt, the
      original's, cannot tell
  prompt - A prompt sent to the fork once it exists, Markdown, such as
      the item of the conversation it takes on
  agent - The agent the fork runs, such as build or plan, set before
      the prompt goes; the agent the session runs otherwise.  One the
      harness does not offer is refused, those it offers named; a
      bot's agent is forked by that bot's own runs alone
  override - Why this call should act though another session owns the
      work, or start a session of a bot's agent, after drover refused
      it: the user is asked to allow it, and drover logs it.  Never
      without a refusal"
  (drover-start)
  (require 'drover-task)
  (let* ((caller (drover-anvil--caller))
         (session (if (drover-anvil--given key)
                      (drover-anvil--session key)
                    (or (and caller (drover-index-session caller))
                        (drover-anvil--refuse "Name the session to fork: the caller is unknown, its client naming no session drover knows"))))
         (source (drover-session-key session))
         (task (and (drover-anvil--given task) (drover-anvil--task-id task)))
         (prompt (and prompt (not (equal prompt "")) (drover-anvil--prompt prompt)))
         (agent (drover-anvil--agent agent))
         (override (drover-anvil--override override))
         ;; A fork runs the agent of the session it forks, unless given another.
         (runs (or agent (drover-session-agent session)))
         (start (and runs (list :agent runs :host (drover-session-host session) :kept (null agent)))))
    (when-let* ((why (or (drover-fork-refusal session)
                         (and agent (drover-anvil--fork-agent-refusal session)))))
      (drover-anvil--log "drover-session-fork" caller source "refused" why)
      (drover-anvil--refuse "%s cannot be forked%s: %s" (drover-anvil-key-string session)
                            (if (drover-fork-refusal session) "" (format " to run %s" agent)) why))
    (when agent
      (require 'drover-prompt))
    (drover-anvil--log "drover-session-fork" caller source "acting"
                       (concat (if task (concat "task " task) "no task")
                               (if agent (concat ", agent " agent) "")
                               (if prompt (concat ", " (drover-anvil--prompt-note prompt)) "")))
    (let ((id (drover-anvil--job "drover-session-fork" caller source :seconds 120)))
      (if (null task)
          (drover-anvil--owned
           id caller (drover-anvil--subject-headings (list (drover-task-id-of session))) override
           (lambda () (drover-anvil--fork-checked id caller session nil prompt agent))
           start)
        ;; The heading first: a fork linked to no heading would be lost to its task.
        (drover-anvil--call
         id #'drover-task-org-find task
         (lambda (marker)
           (drover-anvil--call
            id (lambda ()
                 (if (null marker)
                     (drover-anvil--fail id (format "No heading of ID %s in the Org files drover reads: nothing was forked"
                                                    task))
                   (let ((found (or (org-entry-get marker "ID") task)))
                     (drover-task-read marker task)
                     (drover-anvil--owned
                      id caller (drover-anvil--subject-headings (list task found)) override
                      (lambda () (drover-anvil--fork-checked id caller session found prompt agent))
                      start))))))))
      (drover-anvil--answer id))))

;;;; Answering

(defun drover-anvil--answer-value (value)
  "Return VALUE, a field's answer received, as a backend's :answer takes it."
  (cond
   ((stringp value) (drover-bound-text value 20 4096))
   ((vectorp value) (and (seq-every-p #'stringp value)
                         (vconcat (mapcar (lambda (text) (drover-bound-text text 20 4096)) (seq-take value 50)))))
   ((numberp value) value)
   ((eq value t) t)
   ((eq value :json-false) :false)))

(defun drover-anvil--answer-of (request decision answers dismiss)
  "Return the answer to REQUEST that DECISION, ANSWERS and DISMISS tell.
A string tells why they answer nothing."
  (cond
   ((drover-anvil--true-p dismiss) (list :dismiss t))
   ((eq (plist-get request :kind) 'permission)
    (if (member decision (or (plist-get request :choices) '("once" "always" "reject")))
        (list :decision decision)
      "a permission is answered with a decision: once, always or reject"))
   ((not (and (listp answers) answers))
    "a question is answered with answers, an object of its fields' keys")
   (t (let ((pairs (delq nil (mapcar (lambda (entry)
                                       (when-let* ((key (car-safe entry))
                                                   (value (drover-anvil--answer-value (cdr entry))))
                                         (cons (drover-bound-line (format "%s" key) 64) value)))
                                     (seq-take answers 20)))))
        (if pairs (list :answer pairs) "no answer fits the question's fields")))))

(defun drover-anvil--answer-requests (id key requests request decision answers dismiss)
  "Answer, for the job ID, one of REQUESTS of the session KEY.
REQUEST names it, else the oldest; DECISION, ANSWERS and DISMISS tell
the answer."
  (let* ((record (drover-index-session key))
         (chosen (if (stringp request)
                     (seq-find (lambda (candidate) (equal (format "%s" (plist-get candidate :id)) request)) requests)
                   (car requests)))
         (answer (and chosen (drover-anvil--answer-of chosen decision answers dismiss))))
    (cond
     ((plist-get requests :failure) (drover-anvil--fail id (plist-get requests :failure)))
     ((null record) (drover-anvil--fail id "the session is no longer live"))
     ((null chosen) (drover-anvil--fail id (if request "no such request pending" "no request pending")))
     ((stringp answer) (drover-anvil--fail id answer))
     (t (drover-anvil--call
         id #'drover-backend-call record :answer (plist-get chosen :id) answer
         (lambda (&rest _)
           (drover-with-reporting "Anvil answer"
             (drover-anvil--done id `((outcome . "answered") (key . ,(drover-anvil--key-of key))
                                      (request . ,(drover-anvil--line (format "%s" (plist-get chosen :id)) 200))
                                      (kind . ,(symbol-name (plist-get chosen :kind)))))))
         (drover-anvil--else id))))))

(defun drover-anvil--tool-answer (key &optional request decision answers dismiss override)
  "Answer a pending request of the session KEY: a permission or a question.
REQUEST names it, the oldest by default; DECISION answers a permission,
ANSWERS a question, DISMISS dismisses it.  drover-session tells what
pending requests ask, their identifiers, choices and fields.  A session
that owns open work is answered by itself alone, or with OVERRIDE (see
`drover-anvil--owned').

MCP Parameters:
  key - The session's key, as drover-sessions tells it
  request - The request's identifier, the oldest pending by default
  decision - For a permission: once, always or reject
  answers - (object) For a question: each field's key to its answer, a
      string, an array of strings for a multiselect, a number or a
      boolean
  dismiss - (boolean) true to dismiss the request instead
  override - Why this call should act though another session owns the
      work, after drover refused it naming the owner: the user is
      asked to allow it, and drover logs it.  Never without a refusal"
  (drover-start)
  (let* ((caller (drover-anvil--caller))
         (session (drover-anvil--session key))
         (key (drover-session-key session))
         (override (drover-anvil--override override)))
    (unless (and (drover-supports-p session :requests) (drover-supports-p session :answer))
      (drover-anvil--refuse "%s's requests are answered in its own buffer" (drover-anvil-key-string session)))
    (drover-anvil--log "drover-session-answer" caller key "acting"
                       (format "%s %s" (or request "oldest")
                               (cond ((drover-anvil--true-p dismiss) "dismiss")
                                     ((stringp decision) (drover-bound-line decision 20))
                                     (t "answers"))))
    (let ((id (drover-anvil--job "drover-session-answer" caller key :seconds 30)))
      (drover-anvil--owned
       id caller (drover-anvil--subject-session session) override
       (lambda ()
         (drover-anvil--call
          id #'drover-backend-call session :requests
          (lambda (requests)
            (drover-with-reporting "Anvil answer"
              (drover-quietly
                (drover-anvil--answer-requests id key requests request decision answers dismiss)))))))
      (drover-anvil--answer id))))

;;;; Interrupting and archiving

(defun drover-anvil--tool-interrupt (key &optional override)
  "Stop the running turn of the session KEY.
A session that owns open work is interrupted by itself alone, or with
OVERRIDE (see `drover-anvil--owned').

MCP Parameters:
  key - The session's key, as drover-sessions tells it
  override - Why this call should act though another session owns the
      work, after drover refused it naming the owner: the user is
      asked to allow it, and drover logs it.  Never without a refusal"
  (drover-start)
  (let* ((caller (drover-anvil--caller))
         (session (drover-anvil--session key))
         (key (drover-session-key session))
         (override (drover-anvil--override override)))
    (if (not (drover-session-turn-active-p session))
        (drover-anvil--json `((outcome . "idle") (key . ,(drover-anvil-key-string session))
                              (note . "No turn runs")))
      (unless (drover-supports-p session :interrupt)
        (drover-anvil--refuse "%s cannot be interrupted from here" (drover-anvil-key-string session)))
      (drover-anvil--log "drover-session-interrupt" caller key "acting" nil)
      (let ((id (drover-anvil--job "drover-session-interrupt" caller key :seconds 30)))
        (drover-anvil--owned
         id caller (drover-anvil--subject-session session) override
         (lambda ()
           (drover-anvil--call id #'drover--call-confirming session :interrupt
                               (lambda ()
                                 (drover-with-reporting "Anvil interrupt"
                                   (drover-anvil--done id `((outcome . "interrupted")
                                                            (key . ,(drover-anvil--key-of key))))))
                               (drover-anvil--else id))))
        (drover-anvil--answer id)))))

(defun drover-anvil--tool-archive (key &optional override)
  "Archive the session KEY, and close its buffer, its conversation kept.
A session that owns open work is archived by itself alone, or with
OVERRIDE (see `drover-anvil--owned').

MCP Parameters:
  key - The session's key, as drover-sessions tells it
  override - Why this call should act though another session owns the
      work, after drover refused it naming the owner: the user is
      asked to allow it, and drover logs it.  Never without a refusal"
  (drover-start)
  (let* ((caller (drover-anvil--caller))
         (session (drover-anvil--session key))
         (key (drover-session-key session))
         (override (drover-anvil--override override)))
    (unless (drover-archivable-p session)
      (drover-anvil--refuse "%s cannot be archived" (drover-anvil-key-string session)))
    (drover-anvil--log "drover-session-archive" caller key "acting" nil)
    (let ((id (drover-anvil--job "drover-session-archive" caller key :seconds 30)))
      (drover-anvil--owned
       id caller (drover-anvil--subject-session session) override
       (lambda ()
         (drover-anvil--call id #'drover--archive-step session
                             (lambda (ok &optional value)
                               (drover-with-reporting "Anvil archive"
                                 (if (not ok)
                                     (drover-anvil--fail id value)
                                   (drover-quietly
                                     (drover--archive-finish session value))
                                   (drover-anvil--done id `((outcome . "archived")
                                                            (key . ,(drover-anvil--key-of key))))))))))
      (drover-anvil--answer id))))

;;;; Prompts

(declare-function drover-prompts-gather "drover-prompts" (since until callback &optional seconds))
(defvar drover-prompts-text-limit)
(defvar drover-prompts-limit)
(defvar drover-prompts-left-out-reasons)
(defvar drover-prompts-timeout)

(defun drover-anvil--host-match-p (host wanted)
  "Return non-nil when HOST, a name or nil for this one, is the host WANTED names.
WANTED is \"local\" or \"here\" for this host, a host's name or label,
or nil or empty for any."
  (pcase wanted
    ((or 'nil "") t)
    ((or "local" "here") (null host))
    (_ (let ((name (or host drover-host)))
         (or (string-equal-ignore-case name wanted)
             (string-equal-ignore-case (drover-host-label host) wanted))))))

(defun drover-anvil--prompt-data (prompt text-limit)
  "Return PROMPT, as `drover-prompts-gather' tells it, as data.
Its text is cut to TEXT-LIMIT characters."
  (let* ((host (or (plist-get prompt :host) drover-host))
         (engine (symbol-name (plist-get prompt :engine)))
         (text (plist-get prompt :text))
         (cut (or (plist-get prompt :cut) (and (length> text text-limit) (length text)))))
    (drover-anvil--compact
     `((host . ,(drover-anvil--line host 100))
       (engine . ,engine)
       (session . ,(plist-get prompt :id))
       (link . ,(format "agent-session://%s/%s/%s" host engine (plist-get prompt :id)))
       (title . ,(drover-anvil--line (plist-get prompt :title) 160))
       (directory . ,(and (plist-get prompt :directory)
                          (drover-anvil--line (abbreviate-file-name (plist-get prompt :directory)) 300)))
       (time . ,(drover-anvil--time (plist-get prompt :time)))
       (text . ,(if (length> text text-limit) (concat (substring text 0 text-limit) "…") text))
       (cut . ,cut)))))

(defun drover-anvil--left-out-data (left)
  "Return LEFT, counts of prompts left out by reason, as data, or nil."
  (and left (mapcar (lambda (entry) (cons (car entry) (cdr entry))) left)))

(defun drover-anvil--hosts-data (hosts)
  "Return HOSTS, as `drover-prompts-gather' tells how each answered, as data."
  (vconcat (mapcar (lambda (entry)
                     (drover-anvil--compact
                      `((host . ,(drover-anvil--line (or (plist-get entry :host) drover-host) 100))
                        (label . ,(drover-anvil--line (plist-get entry :label) 100))
                        (status . ,(symbol-name (plist-get entry :status)))
                        (count . ,(plist-get entry :count))
                        (cut . ,(and (> (or (plist-get entry :cut) 0) 0) (plist-get entry :cut)))
                        (left_out . ,(drover-anvil--left-out-data (plist-get entry :left)))
                        (message . ,(drover-anvil--line (plist-get entry :message) 300))
                        (failures . ,(and (plist-get entry :failures)
                                          (vconcat (mapcar (lambda (failure)
                                                             `((engine . ,(symbol-name (car failure)))
                                                               (message . ,(drover-anvil--line (cdr failure) 300))))
                                                           (seq-take (plist-get entry :failures) 20))))))))
                   hosts)))

(defun drover-anvil--left-out-total (hosts)
  "Return the counts of prompts HOSTS left out, summed by reason, or nil."
  (let ((total nil))
    (dolist (host hosts)
      (pcase-dolist (`(,reason . ,count) (plist-get host :left))
        (setf (alist-get reason total) (+ count (alist-get reason total 0)))))
    (seq-keep (lambda (entry) (assq (car entry) total)) drover-prompts-left-out-reasons)))

(defun drover-anvil--tool-prompts (&optional since until host offset limit text_limit)
  "Return the prompts the user sent agents between SINCE and UNTIL, of every host.
HOST, OFFSET, LIMIT and TEXT_LIMIT narrow the answer, as the parameters
below tell.  Each host reads its own engines; the prompts of subagents
and of programs, and what the engines add as the user, are none.  Left
out and counted, by host and reason: those an automation of an agent
service sent, those drover's queue sent (runs of recurring prompts and
watches, prompts agents scheduled, goals'), those other agents sent
through these tools, those drover sent of its own accord, and those the
user's configuration leaves out.

MCP Parameters:
  since - Start of the period, seconds since the epoch or ISO 8601;
      seven days before its end by default
  until - End of the period, seconds since the epoch or ISO 8601; now
      by default
  host - \"local\" for this host's prompts, or a host's name; every
      host's by default
  offset - (integer) Prompts to skip, oldest first, 0 by default
  limit - (integer) Prompts answered at most, 1000 by default
  text_limit - (integer) Characters of each prompt at most, its whole
      length told past them"
  (drover-start)
  (require 'drover-prompts)
  (let* ((caller (drover-anvil--caller))
         (until (float (or (drover-anvil--read-time until) (float-time))))
         (since (float (or (drover-anvil--read-time since) (- until (* 7 86400)))))
         (offset (if (natnump offset) offset 0))
         (limit (max 1 (min drover-prompts-limit (if (natnump limit) limit 1000))))
         (text-limit (max 20 (min drover-prompts-text-limit
                                  (if (natnump text_limit) text_limit drover-prompts-text-limit))))
         (stop nil))
    (unless (< since until)
      (drover-anvil--refuse "The period ends before it starts"))
    (let ((id (drover-anvil--job
               "drover-prompts" caller nil :seconds (+ drover-prompts-timeout 30)
               :finally (lambda (_id) (when stop (funcall stop))))))
      (condition-case err
          (setq stop
                (drover-prompts-gather
                 since until
                 (lambda (result)
                   (let* ((prompts (seq-filter (lambda (prompt)
                                                 (drover-anvil--host-match-p (plist-get prompt :host) host))
                                               (plist-get result :prompts)))
                          (page (seq-take (nthcdr offset prompts) limit)))
                     (drover-anvil--done
                      id `((outcome . ,(format "%d prompts" (length prompts)))
                           (since . ,(drover-anvil--time since))
                           (until . ,(drover-anvil--time until))
                           (count . ,(length prompts))
                           (offset . ,offset)
                           (truncated . ,(and (> (length prompts) (+ offset limit)) t))
                           (left_out . ,(drover-anvil--left-out-data
                                         (drover-anvil--left-out-total
                                          (seq-filter (lambda (entry)
                                                        (drover-anvil--host-match-p (plist-get entry :host) host))
                                                      (plist-get result :hosts)))))
                           (hosts . ,(drover-anvil--hosts-data
                                      (seq-filter (lambda (entry)
                                                    (drover-anvil--host-match-p (plist-get entry :host) host))
                                                  (plist-get result :hosts))))
                           (prompts . ,(vconcat (mapcar (lambda (prompt) (drover-anvil--prompt-data prompt text-limit))
                                                        page)))))))))
        (error (drover-anvil--fail id (drover-error-message err))))
      (drover-anvil--answer id))))

;;;; Following up

(declare-function drover-schedule-triggers "drover-schedule" (&optional all))
(declare-function drover-schedule--trigger-get "drover-schedule" (trigger property))
(declare-function drover-schedule-session-target "drover-schedule" (session))
(declare-function drover-schedule-add-after-trigger "drover-schedule"
                  (target trigger prompt &optional instruction argument))

(defun drover-anvil--follow-up-events ()
  "Return the events a follow-up may wait for, as (NAME . LABEL), in order.
They are those of `drover-schedule-triggers' that do not repeat: a watch
would prompt the caller on each, and one taking an argument only the
user can tell."
  (seq-remove (lambda (entry) (drover-schedule--trigger-get (car entry) :repeat))
              (drover-schedule-triggers)))

(defun drover-anvil--tool-after (event prompt)
  "Have drover send PROMPT to the calling session after the next EVENT.
EVENT names an event drover knows, such as a restart of the service
the caller's tools come from: the follow-up waits for it as a prompt
the user scheduled does, asking for it, and the user sees it among the
scheduled prompts.  For a step that needs the event, so that the
session carries on once it happened.

MCP Parameters:
  event - The event, by name, such as opencode-restart or emacs-restart;
      a name drover does not know is refused with those it knows
  prompt - The prompt the session gets then, Markdown, such as which
      step to retry"
  (drover-start)
  (require 'drover-schedule)
  (let* ((caller (drover-anvil--caller))
         (record (and caller (drover-index-session caller)))
         (events (drover-anvil--follow-up-events))
         (entry (seq-find (lambda (entry) (equal (symbol-name (car entry)) event)) events))
         (prompt (drover-anvil--prompt prompt)))
    (cond
     ((null record)
      (drover-anvil--log "drover-session-after" caller nil "refused" "unknown caller")
      (drover-anvil--refuse "The caller is unknown: its client names no session drover knows, so none can be followed up"))
     ((null entry)
      (drover-anvil--refuse "No event %s; drover knows %s" (drover-bound-line (format "%s" event) 60)
                            (if events
                                (mapconcat (lambda (entry) (format "%s (%s)" (car entry) (cdr entry))) events ", ")
                              "none"))))
    (let ((target (condition-case err
                      (drover-schedule-session-target record)
                    (user-error
                     (drover-anvil--log "drover-session-after" caller caller "refused" (error-message-string err))
                     (drover-anvil--refuse "%s" (error-message-string err))))))
      (drover-anvil--log "drover-session-after" caller caller "acting"
                         (format "after %s, %s" (car entry) (drover-anvil--prompt-note prompt)))
      (let ((job (drover-quietly
                   (drover-schedule-add-after-trigger target (car entry) prompt
                                                      (concat "after the next " (cdr entry))))))
        (drover-anvil--json
         `((outcome . "scheduled")
           (event . ,(symbol-name (car entry)))
           (key . ,(drover-anvil-key-string record))
           (id . ,(plist-get job :id))
           (note . ,(format "This session gets the prompt after the next %s; the user may cancel it among the scheduled prompts"
                            (cdr entry)))))))))

;;;; Scheduling

(declare-function drover-schedule-when "drover-schedule" (text &optional now))
(declare-function drover-schedule-for-session "drover-schedule"
                  (session text prompt &optional properties argument))
(declare-function drover-schedule-describe "drover-schedule" (when now &optional zone))
(declare-function drover-schedule-trigger-named "drover-schedule" (name))
(declare-function drover-schedule-fire-event "drover-schedule" (trigger &optional cancelled text argument))
(declare-function drover-schedule-session-named "drover-schedule" (name))
(declare-function drover-schedule-load "drover-schedule" ())
(declare-function drover-schedule--jobs "drover-schedule" ())
(declare-function drover-schedule--when "drover-schedule" (job))
(declare-function drover-schedule--status-text "drover-schedule" (job))

(defconst drover-anvil--iso-time-regexp
  "\\`\\(?:[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}T\\|[0-9]\\{9,\\}\\(?:\\.[0-9]+\\)?\\'\\)"
  "Regexp of a time as ISO 8601 or seconds since the epoch, as agents tell times.")

(defun drover-anvil--when (when &optional there)
  "Return WHEN, as an agent tells it, as `drover-schedule-for-session' takes it.
The text the user's scheduling reads, or an ISO 8601 time or seconds
since the epoch, as a time.  Refuse what reads as neither; but with
THERE non-nil, for another host, which reads the text with its own
events, the text is left for it to read."
  (unless (and (stringp when) (not (string-blank-p when)) (length< when 200))
    (drover-anvil--refuse "Tell when, such as in 90m, tomorrow 7:00, every day 7:00 or an ISO 8601 time"))
  (if-let* (((string-match-p drover-anvil--iso-time-regexp (string-trim when)))
            (time (drover-anvil--read-time (string-trim when))))
      (if (< time (float-time))
          (drover-anvil--refuse "%s is past" (string-trim when))
        (seconds-to-time time))
    (if there
        (string-trim when)
      (condition-case err
          (progn (drover-schedule-when when) when)
        (user-error (drover-anvil--refuse "%s" (drover-error-message err)))))))

(defun drover-anvil--by (caller)
  "Return how a prompt the session CALLER schedules names who scheduled it."
  (if caller (concat "agent " (drover-anvil--key-of caller)) "agent"))

(defun drover-anvil--by-link (caller)
  "Return the link of the conversation of the session CALLER, or nil.
A prompt keeps it as :by-link, which names who scheduled it whatever
key the session has later."
  (when-let* ((record (and caller (drover-index-session caller)))
              (conversation (drover-links-conversation record)))
    (drover-links-link conversation)))

(defun drover-anvil--tool-schedule (key prompt when &optional argument override)
  "Have drover send PROMPT to the session KEY later.
Once, recurring, or after an event: WHEN tells when, as the user's own
scheduling reads it; ARGUMENT is what an event taking one concerns.
The prompt joins the user's scheduled prompts, who sees and may cancel
it, survives restarts, and is delivered out of every window.  For a
session of another host, it joins that host's, which reads WHEN with
its own clock, time zone and events; the caller may name its own.  A
session that owns open work has prompts scheduled by itself alone, or
with OVERRIDE (see `drover-anvil--owned').

MCP Parameters:
  key - The session's key, as drover-sessions tells it
  prompt - The prompt it gets then, Markdown
  when - When it goes: \"in 90m\", \"tomorrow 7:00\", \"monday 5pm\",
      \"every day 7:00\", \"every weekday 9am Europe/Paris\", \"every
      mon,wed,fri 18:00\", \"every 30m\", \"when turn ends\", \"after
      LABEL\" of an event drover knows, or an ISO 8601 time
  argument - What the event concerns, for an event that takes one
  override - Why this call should act though another session owns the
      work, after drover refused it naming the owner: the user is
      asked to allow it, and drover logs it.  Never without a refusal"
  (drover-start)
  (require 'drover-schedule)
  (let ((session (drover-anvil--session key))
        (override (drover-anvil--override override)))
    (if (drover-session-host session)
        (drover-anvil--schedule-there session prompt when argument override)
      (drover-anvil--schedule-here session prompt when argument override))))

(defun drover-anvil--schedule-there (session prompt when argument override)
  "Have the host of SESSION, a peer's, schedule PROMPT for it, WHEN tells.
ARGUMENT is what an event taking one concerns, OVERRIDE the reason the
call gives to act on work another session owns.  See
`drover-anvil--tool-schedule'."
  (unless (featurep 'drover-remote)
    (drover-anvil--refuse "%s runs on %s, and drover-remote-mode is off"
                          (drover-anvil-key-string session) (drover-session-host session)))
  (require 'drover-remote-schedule)
  (let* ((caller (drover-anvil--caller))
         (key (drover-session-key session))
         (prompt (drover-anvil--signed caller session (drover-anvil--prompt prompt)))
         (when (drover-anvil--when when t))
         (argument (and (stringp argument) (not (string-blank-p argument)) (drover-bound-line argument 2000)))
         (host (drover-session-host session))
         (id nil))
    (drover-anvil--log "drover-schedule" caller key "acting"
                       (format "on %s, %s, %s" host
                               (if (stringp when) (drover-bound-line when 80) (drover-anvil--time (float-time when)))
                               (drover-anvil--prompt-note prompt)))
    (setq id (drover-anvil--job "drover-schedule" caller key :seconds 90))
    (drover-anvil--owned
     id caller (drover-anvil--subject-session session) override
     (lambda ()
       (drover-anvil--call
        id #'drover-remote-schedule-later session when prompt argument (drover-anvil--by caller)
        (lambda (result)
          (drover-with-reporting "Anvil schedule"
            (if-let* ((why (plist-get result :failure)))
                (drover-anvil--fail id why)
              (drover-anvil--done
               id `((outcome . "scheduled")
                    (id . ,(plist-get result :id))
                    (key . ,(drover-anvil--key-of key))
                    (host . ,host)
                    (when . ,(plist-get result :when))
                    (next . ,(drover-anvil--time (plist-get result :next)))
                    (note . ,(format "The user sees it among %s's scheduled prompts, and may cancel it"
                                     host))))))))))
    (drover-anvil--answer id)))

(defun drover-anvil--schedule-here (session prompt when argument override)
  "Schedule PROMPT for SESSION, of this host, when WHEN tells.
ARGUMENT is what an event taking one concerns, OVERRIDE the reason the
call gives to act on work another session owns.  See
`drover-anvil--tool-schedule'."
  (let* ((caller (drover-anvil--caller))
         (key (drover-session-key session))
         (prompt (drover-anvil--signed caller session (drover-anvil--prompt prompt))))
    (let ((when (drover-anvil--when when))
          (argument (and (stringp argument) (not (string-blank-p argument)) (drover-bound-line argument 2000))))
      (drover-anvil--log "drover-schedule" caller key "acting"
                         (format "%s, %s" (if (stringp when) (drover-bound-line when 80)
                                            (drover-anvil--time (float-time when)))
                                 (drover-anvil--prompt-note prompt)))
      (let ((id (drover-anvil--job "drover-schedule" caller key :seconds 60)))
        (drover-anvil--owned
         id caller (drover-anvil--subject-session session) override
         (lambda ()
           (let ((job (condition-case err
                          (drover-quietly
                            (drover-schedule-for-session session when prompt
                                                         (append (list :hidden t :by (drover-anvil--by caller))
                                                                 (when-let* ((link (drover-anvil--by-link caller)))
                                                                   (list :by-link link)))
                                                         argument))
                        (error (drover-anvil--refuse-job id (drover-error-message err))
                               nil))))
             (when job
               (drover-anvil--done
                id `((outcome . "scheduled")
                     (id . ,(plist-get job :id))
                     (key . ,(drover-anvil--key-of key))
                     (when . ,(drover-anvil--line (drover-schedule--when job) 200))
                     (next . ,(drover-anvil--time (plist-get job :due)))
                     (note . "The user sees it among the scheduled prompts, and may cancel it")))))))
        (drover-anvil--answer id)))))

(defun drover-anvil--tool-fire (event &optional text cancelled argument)
  "Tell drover the event EVENT happened, releasing the prompts waiting for it.
TEXT, what happened, follows each prompt released; CANCELLED tells the
event will not happen, cancelling them instead; ARGUMENT releases only
the prompts waiting for the event on it.

MCP Parameters:
  event - The event's name, such as opencode-restart
  text - What happened, which follows each prompt released
  cancelled - (boolean) true when the event will not happen: the
      prompts waiting for it are cancelled
  argument - What the event concerns, to release only the prompts
      waiting for the event on it"
  (require 'drover-schedule)
  (let* ((caller (drover-anvil--caller))
         (trigger (progn (drover-schedule-load) (drover-schedule-trigger-named event)))
         (cancelled (drover-anvil--true-p cancelled))
         (text (and (stringp text) (not (string-blank-p text)) (drover-bound-text text 40 4000)))
         (argument (and (stringp argument) (not (string-blank-p argument)) argument)))
    (unless trigger
      (drover-anvil--refuse "No event %s; drover knows %s" (drover-bound-line (format "%s" event) 60)
                            (or (mapconcat (lambda (entry) (format "%s (%s)" (car entry) (cdr entry)))
                                           (drover-schedule-triggers t) ", ")
                                "none")))
    (drover-anvil--log "drover-schedule-fire" caller nil "acting"
                       (format "%s%s" trigger (if cancelled ", cancelled" "")))
    (let ((count (drover-quietly (drover-schedule-fire-event trigger cancelled text argument))))
      (drover-anvil--log "drover-schedule-fire" caller nil "done" (format "%d released" count))
      (drover-anvil--json
       `((outcome . ,(if cancelled "cancelled" "fired"))
         (event . ,(symbol-name trigger))
         (released . ,count))))))

(defun drover-anvil--job-session (job)
  "Return the live session the scheduled prompt JOB goes to, or nil."
  (condition-case nil
      (drover-schedule-session-named (plist-get job :link))
    (user-error nil)))

(declare-function drover-remote-schedule-jobs-later "drover-remote-schedule" (callback &optional seconds))
(declare-function drover-remote-automations-later "drover-remote-automations" (callback &optional seconds))
(declare-function drover-automations-read-fresh "drover-automations" (callback &optional seconds))
(declare-function drover-automations-view "drover-automations" (automation))
(declare-function drover-automations-view-when "drover-automations" (view))
(declare-function drover-links-conversation "drover-links" (session))
(declare-function drover-links-parse "drover-links" (path &optional engine))
(defvar drover-links-type)

(defun drover-anvil--link-conversation (link host)
  "Return the conversation LINK names, (HOST ENGINE . ID), or nil.
LINK is an agent-session link without a host, as a scheduled prompt
keeps it; HOST is the host keeping it, nil for this one."
  (let ((prefix (concat drover-links-type ":")))
    (when-let* (((stringp link))
                ((string-prefix-p prefix link))
                (conversation (drover-links-parse (substring link (length prefix)))))
      (cons host (cons (plist-get conversation :engine) (plist-get conversation :id))))))

(defun drover-anvil--scheduled-target (string)
  "Return the session STRING names, as the list of scheduled prompts finds it.
A plist of :key and :conversation, (HOST ENGINE . ID) or nil.  The
session need not be live: an archived or older one drover knows is
found too, and a key naming none matches the prompts keyed so.  Refuse
a key of no backend."
  (let* ((key (or (drover-anvil--parse-key string)
                  (drover-anvil--refuse "No session %s: list them with drover-sessions"
                                        (drover-bound-line (format "%s" string) 200))))
         (record (or (drover-index-session key)
                     (seq-find (lambda (session) (equal (drover-session-key session) key))
                               (drover-known-sessions nil t))))
         (conversation (and record (drover-links-conversation record))))
    (list :key key
          :conversation (and conversation
                             (cons (drover-session-host record)
                                   (cons (plist-get conversation :engine) (plist-get conversation :id)))))))

(defun drover-anvil--local-scheduled (job)
  "Return the scheduled prompt JOB, of this host's queue, as the list tells it.
A plist of :key, its session's key or nil, :status, its name, :created
and :data, what the list answers of it."
  (let ((session (drover-anvil--job-session job)))
    (list :key (and session (drover-session-key session))
          :conversation (drover-anvil--link-conversation (plist-get job :link) nil)
          :status (symbol-name (plist-get job :status))
          :created (plist-get job :created)
          :data (drover-anvil--compact
                 `((id . ,(plist-get job :id))
                   (host . ,drover-host)
                   (key . ,(and session (drover-anvil-key-string session)))
                   (link . ,(drover-anvil--line (plist-get job :link) 300))
                   (title . ,(drover-anvil--line (plist-get job :title) 160))
                   (when . ,(drover-anvil--line (drover-schedule--when job) 200))
                   (next . ,(drover-anvil--time (plist-get job :due)))
                   (status . ,(drover-schedule--status-text job))
                   (prompt . ,(drover-anvil--line (plist-get job :prompt) 300))
                   (by . ,(drover-anvil--line (plist-get job :by) 200))
                   (created . ,(drover-anvil--time (plist-get job :created)))
                   (sent_at . ,(drover-anvil--time (plist-get job :sent-at)))
                   (error . ,(drover-anvil--line (plist-get job :error) 300)))))))

(defun drover-anvil--remote-scheduled (job)
  "Return JOB, a prompt scheduled on another host, as the list tells it.
JOB is as `drover-remote-schedule-jobs-later' gives it; the plist returned is
as `drover-anvil--local-scheduled' returns."
  (let ((status (and (plist-get job :status) (symbol-name (plist-get job :status)))))
    (list :key (plist-get job :key)
          :conversation (drover-anvil--link-conversation (plist-get job :link) (plist-get job :host))
          :status status
          :created (plist-get job :created)
          :data (drover-anvil--compact
                 `((id . ,(plist-get job :id))
                   (host . ,(plist-get job :host))
                   (key . ,(and (plist-get job :key) (drover-anvil--key-of (plist-get job :key))))
                   (link . ,(plist-get job :link))
                   (title . ,(drover-anvil--line (plist-get job :title) 160))
                   (when . ,(cond ((plist-get job :every))
                                  ((plist-get job :turn) "when its turn ends")
                                  ((plist-get job :after)
                                   (concat "after the next " (plist-get job :after)
                                           (if (plist-get job :argument)
                                               (format " (%s)" (plist-get job :argument))
                                             "")))
                                  ((plist-get job :next) "once")))
                   (next . ,(drover-anvil--time (plist-get job :next)))
                   (status . ,status)
                   (prompt . ,(drover-anvil--line (plist-get job :prompt) 300))
                   (by . ,(plist-get job :by))
                   (created . ,(drover-anvil--time (plist-get job :created)))
                   (sent_at . ,(drover-anvil--time (plist-get job :sent)))
                   (error . ,(plist-get job :error)))))))

(defun drover-anvil--scheduled-automation (view)
  "Return VIEW, an automation of an agent's service, as the list tells it.
VIEW is as `drover-automations-view' describes it, of this host or
another; the plist returned is as `drover-anvil--local-scheduled'
returns."
  (let* ((automation (plist-get view :automation))
         (action (plist-get automation :action))
         (host (plist-get view :host))
         (key (plist-get view :key))
         (status (symbol-name (plist-get view :status))))
    (list :key key
          :conversation (drover-anvil--link-conversation (plist-get view :link) host)
          :status status
          :created (plist-get view :created)
          :data (drover-anvil--compact
                 `((id . ,(plist-get automation :id))
                   (host . ,(or host drover-host))
                   (name . ,(drover-anvil--line (plist-get automation :name) 200))
                   (key . ,(and key (drover-anvil--key-of key)))
                   (link . ,(drover-anvil--line (plist-get view :link) 300))
                   (title . ,(drover-anvil--line (plist-get view :title) 160))
                   (directory . ,(drover-anvil--line (plist-get automation :directory) 300))
                   (when . ,(drover-anvil--line (drover-automations-view-when view) 200))
                   (next . ,(drover-anvil--time (plist-get view :next)))
                   (expires . ,(drover-anvil--time (plist-get automation :expires)))
                   (status . ,status)
                   (kind . ,(symbol-name (plist-get action :type)))
                   (text . ,(drover-anvil--line (plist-get action :text) 300))
                   (run_count . ,(plist-get automation :runs))
                   (last_run . ,(drover-anvil--time (plist-get automation :last)))
                   (last_outcome . ,(and (plist-get automation :outcome)
                                         (symbol-name (plist-get automation :outcome))))
                   (last_output . ,(drover-anvil--line (plist-get automation :output) 300))
                   (created . ,(drover-anvil--time (plist-get automation :created))))))))

(defun drover-anvil--scheduled-kept (entries only statuses)
  "Return ENTRIES narrowed to the session ONLY and to STATUSES, the newest first.
ENTRIES are as `drover-anvil--local-scheduled' returns them; ONLY is a
session as `drover-anvil--scheduled-target' finds it, or nil, STATUSES
names of statuses, or nil for every one."
  (sort (seq-filter (lambda (entry)
                      (and (or (null statuses) (member (plist-get entry :status) statuses))
                           (or (null only)
                               (equal (plist-get entry :key) (plist-get only :key))
                               (and (plist-get only :conversation)
                                    (equal (plist-get entry :conversation)
                                           (plist-get only :conversation))))))
                    entries)
        :key (lambda (entry) (or (plist-get entry :created) 0)) :reverse t))

(defun drover-anvil--scheduled-answer (entries hosts only statuses limit &optional automations)
  "Return the list of ENTRIES, scheduled prompts, the newest first, as data.
ENTRIES are as `drover-anvil--local-scheduled' returns them; ONLY, a
session as `drover-anvil--scheduled-target' finds it, or nil, and
STATUSES, names, narrow them, LIMIT bounds them.  AUTOMATIONS, as
`drover-anvil--scheduled-automation' returns them, are narrowed and
bounded alike, and told beside them.  HOSTS tells how each other host
answered, plists of :host, with :jobs or :failure for its prompts, and
:automations or :automations-failure for its automations."
  (let ((kept (drover-anvil--scheduled-kept entries only statuses))
        (run (drover-anvil--scheduled-kept automations only statuses)))
    `((count . ,(length kept))
      (scheduled . ,(vconcat (mapcar (lambda (entry) (plist-get entry :data)) (seq-take kept limit))))
      (truncated . ,(and (> (length kept) limit) t))
      (automations_count . ,(length run))
      (automations . ,(vconcat (mapcar (lambda (entry) (plist-get entry :data)) (seq-take run limit))))
      (automations_truncated . ,(and (> (length run) limit) t))
      (hosts . ,(and hosts
                     (vconcat (mapcar (lambda (host)
                                        (drover-anvil--compact
                                         `((host . ,(plist-get host :host))
                                           (count . ,(and (plist-member host :jobs) (length (plist-get host :jobs))))
                                           (message . ,(drover-anvil--line (plist-get host :failure) 300))
                                           (automations_count . ,(and (plist-member host :automations)
                                                                      (length (plist-get host :automations))))
                                           (automations_message
                                            . ,(drover-anvil--line (plist-get host :automations-failure) 300)))))
                                      hosts)))))))

(defun drover-anvil--tool-scheduled (&optional key status limit host)
  "List the prompts scheduled for later, of every host, the newest first.
Beside them, the automations agent services run by themselves, such as
OpenCode's.  KEY, STATUS, LIMIT and HOST narrow both, as the parameters
below tell.  Each host keeps the prompts of its own sessions and the
automations of its services, and tells them.

MCP Parameters:
  key - A session's key, whose prompts alone to list, live, archived
      or older, and the automations it created
  status - Statuses to keep, comma-separated, among pending, opening,
      waiting, sending, sent, failed, interrupted and cancelled for
      prompts, active, paused and done for automations
  limit - (integer) Prompts listed at most, and automations, 50 by
      default
  host - \"local\" for this host's, or a host's name; every host's by
      default"
  (drover-start)
  (require 'drover-schedule)
  (require 'drover-links)
  (drover-schedule-load)
  (let* ((caller (drover-anvil--caller))
         (only (and (stringp key) (not (string-empty-p key)) (drover-anvil--scheduled-target key)))
         (statuses (drover-anvil--split status))
         (limit (max 1 (min 200 (if (natnump limit) limit 50))))
         (host (and (stringp host) (not (string-blank-p host)) host))
         (here (drover-anvil--host-match-p nil host))
         (local (and here (mapcar #'drover-anvil--local-scheduled (drover-schedule--jobs))))
         (others (and (featurep 'drover-remote) (not (member host '("local" "here")))))
         (stops nil)
         (id (drover-anvil--job "drover-scheduled" caller nil :seconds 60
                                :finally (lambda (_id) (mapc #'funcall stops))))
         ;; This host's automations, the others' prompts, the others' automations.
         (pending (+ (if here 1 0) (if others 2 0)))
         (automations nil)
         (told nil))
    (cl-labels
        ((finish ()
           (let* ((hosts (seq-filter (lambda (entry)
                                       (let ((name (plist-get entry :host)))
                                         (drover-anvil--host-match-p (and (not (drover-host-local-p name)) name)
                                                                     host)))
                                     (reverse told)))
                  (remote (mapcan (lambda (entry) (mapcar #'drover-anvil--remote-scheduled (plist-get entry :jobs)))
                                  hosts))
                  (there (mapcan (lambda (entry)
                                   (mapcar #'drover-anvil--scheduled-automation (plist-get entry :automations)))
                                 hosts))
                  (answer (drover-anvil--scheduled-answer (append local remote) hosts only statuses limit
                                                          (append automations there))))
             (drover-anvil--done id (cons `(outcome . ,(format "%d listed, %d automations"
                                                               (alist-get 'count answer)
                                                               (alist-get 'automations_count answer)))
                                          answer))))
         (settle ()
           (when (zerop (cl-decf pending))
             (finish)))
         (tell (hosts key failure)
           ;; One entry a host, whatever told of it first.
           (dolist (entry hosts)
             (let ((known (seq-find (lambda (other) (equal (plist-get other :host) (plist-get entry :host)))
                                    told)))
               (unless known
                 (setq known (list :host (plist-get entry :host)))
                 (push known told))
               (nconc known (if (plist-member entry key)
                                (list key (plist-get entry key))
                              (list failure (plist-get entry :failure))))))))
      (if (zerop pending)
          (finish)
        (when here
          (require 'drover-automations)
          (drover-automations-read-fresh
           (lambda (read failure)
             (drover-with-reporting "Anvil scheduled"
               (setq automations (mapcar (lambda (automation)
                                           (drover-anvil--scheduled-automation
                                            (drover-automations-view automation)))
                                         read))
               (when failure
                 (tell (list (list :host drover-host :failure failure)) :automations :automations-failure))
               (settle)))))
        (when others
          (require 'drover-remote-schedule)
          (require 'drover-remote-automations)
          (push (drover-remote-schedule-jobs-later
                 (lambda (hosts)
                   (drover-with-reporting "Anvil scheduled"
                     (tell hosts :jobs :failure)
                     (settle))))
                stops)
          (push (drover-remote-automations-later
                 (lambda (hosts)
                   (drover-with-reporting "Anvil scheduled"
                     (tell hosts :automations :automations-failure)
                     (settle))))
                stops)))
      (drover-anvil--answer id))))

;;;; Permission prompts

(declare-function drover-permissions-gather "drover-permissions" (since until callback &optional seconds))
(defvar drover-permissions-limit)

(defun drover-anvil--titles ()
  "Return the titles of the sessions drover knows, by (HOST ENGINE ID).
HOST is nil for this host's, ENGINE a symbol, ID the conversation's."
  (let ((titles (make-hash-table :test #'equal)))
    (dolist (session (drover-index-sessions))
      (when-let* ((engine (drover-session-engine session))
                  (id (drover-session-engine-id session)))
        (puthash (list (drover-session-host session) engine id)
                 (drover-session-display-title session) titles)))
    titles))

(defun drover-anvil--permission-data (prompt titles)
  "Return PROMPT, as `drover-permissions-gather' tells it, as data.
TITLES are the sessions' titles, as `drover-anvil--titles' tells them."
  (let ((host (or (plist-get prompt :host) drover-host))
        (engine (symbol-name (plist-get prompt :engine))))
    (drover-anvil--compact
     `((host . ,(drover-anvil--line host 100))
       (engine . ,engine)
       (session . ,(plist-get prompt :id))
       (link . ,(format "agent-session://%s/%s/%s" host engine (plist-get prompt :id)))
       (title . ,(drover-anvil--line (gethash (list (plist-get prompt :host) (plist-get prompt :engine)
                                                    (plist-get prompt :id))
                                              titles)
                                     160))
       (directory . ,(and (plist-get prompt :directory)
                          (drover-anvil--line (abbreviate-file-name (plist-get prompt :directory)) 300)))
       (time . ,(drover-anvil--time (plist-get prompt :time)))
       (action . ,(plist-get prompt :action))
       (resources . ,(and (plist-get prompt :resources) (vconcat (plist-get prompt :resources))))
       (rules . ,(and (plist-get prompt :rules) (vconcat (plist-get prompt :rules))))
       (reply . ,(plist-get prompt :reply))
       (message . ,(plist-get prompt :message))
       (plugin . ,(plist-get prompt :plugin))))))

(defun drover-anvil--tool-permissions (&optional since until host offset limit)
  "Return the permission prompts agents gave from SINCE to UNTIL, on every host.
Each is what the agent asked, the rules that asked, and the user's
reply, read from the ledger each host's harnesses append to; HOST,
OFFSET and LIMIT narrow the answer, as the parameters below tell.

MCP Parameters:
  since - Start of the period, seconds since the epoch or ISO 8601;
      seven days before its end by default
  until - End of the period, seconds since the epoch or ISO 8601; now
      by default
  host - \"local\" for this host's prompts, or a host's name; every
      host's by default
  offset - (integer) Prompts to skip, oldest first, 0 by default
  limit - (integer) Prompts answered at most, 1000 by default"
  (drover-start)
  (require 'drover-permissions)
  (let* ((caller (drover-anvil--caller))
         (until (float (or (drover-anvil--read-time until) (float-time))))
         (since (float (or (drover-anvil--read-time since) (- until (* 7 86400)))))
         (offset (if (natnump offset) offset 0))
         (limit (max 1 (min drover-permissions-limit (if (natnump limit) limit 1000))))
         (stop nil))
    (unless (< since until)
      (drover-anvil--refuse "The period ends before it starts"))
    (let ((id (drover-anvil--job
               "drover-permissions" caller nil :seconds (+ drover-prompts-timeout 30)
               :finally (lambda (_id) (when stop (funcall stop))))))
      (condition-case err
          (setq stop
                (drover-permissions-gather
                 since until
                 (lambda (result)
                   (let* ((prompts (seq-filter (lambda (prompt)
                                                 (drover-anvil--host-match-p (plist-get prompt :host) host))
                                               (plist-get result :permissions)))
                          (page (seq-take (nthcdr offset prompts) limit))
                          (titles (drover-anvil--titles)))
                     (drover-anvil--done
                      id `((outcome . ,(format "%d permission prompts" (length prompts)))
                           (since . ,(drover-anvil--time since))
                           (until . ,(drover-anvil--time until))
                           (count . ,(length prompts))
                           (offset . ,offset)
                           (truncated . ,(and (> (length prompts) (+ offset limit)) t))
                           (hosts . ,(drover-anvil--hosts-data
                                      (seq-filter (lambda (entry)
                                                    (drover-anvil--host-match-p (plist-get entry :host) host))
                                                  (plist-get result :hosts))))
                           (permissions . ,(vconcat (mapcar (lambda (prompt) (drover-anvil--permission-data prompt titles))
                                                            page)))))))))
        (error (drover-anvil--fail id (drover-error-message err))))
      (drover-anvil--answer id))))

;;;; Routines

(declare-function drover-routines-gather "drover-routines" (since until callback &optional seconds))
(defvar drover-routines-reply-limit)

(defun drover-anvil--flag (value)
  "Return VALUE, t, `:false' or nil, as JSON reads it: true, false or absent."
  (pcase value
    ('t t)
    (:false :json-false)))

(defun drover-anvil--routine-link (link host)
  "Return LINK, an agent-session link of HOST's, as a link of any host.
HOST is nil for this one, whose links name no host."
  (if-let* ((host)
            (conversation (drover-anvil--link-conversation link host)))
      (format "agent-session://%s/%s/%s" host (nth 1 conversation) (nthcdr 2 conversation))
    link))

(defun drover-anvil--routine-run (run host text-limit)
  "Return RUN, of a routine of HOST, as data, its texts cut to TEXT-LIMIT."
  (let ((turn (plist-get run :turn)))
    (drover-anvil--compact
     `((time . ,(drover-anvil--time (plist-get run :time)))
       (due . ,(drover-anvil--time (plist-get run :due)))
       (outcome . ,(plist-get run :outcome))
       (run . ,(plist-get run :run))
       (manual . ,(and (eq (plist-get run :manual) t) t))
       (woke . ,(drover-anvil--routine-link (plist-get run :woke) host))
       (output . ,(drover-anvil--text (plist-get run :output) 20 text-limit))
       (state_changed . ,(drover-anvil--flag (plist-get run :state-changed)))
       (turn . ,(and turn
                     (drover-anvil--compact
                      `((found . ,(drover-anvil--flag (plist-get turn :found)))
                        (failure . ,(plist-get turn :failure))
                        (cost . ,(plist-get turn :cost))
                        (included . ,(plist-get turn :included))
                        (unpriced . ,(drover-anvil--flag (plist-get turn :unpriced)))
                        (input . ,(plist-get turn :input))
                        (output . ,(plist-get turn :output))
                        (cache_read . ,(plist-get turn :read))
                        (cache_write . ,(plist-get turn :write))
                        (steps . ,(plist-get turn :steps))
                        (model . ,(plist-get turn :model))
                        (seconds . ,(and (plist-get turn :seconds) (round (plist-get turn :seconds))))
                        (joined . ,(drover-anvil--flag (plist-get turn :joined)))
                        (open . ,(drover-anvil--flag (plist-get turn :open)))
                        (files_changed . ,(plist-get turn :files))
                        (tools . ,(and (plist-get turn :tools)
                                       (vconcat (mapcar (lambda (tool)
                                                          `((name . ,(plist-get tool :name))
                                                            (count . ,(plist-get tool :count))))
                                                        (plist-get turn :tools)))))
                        (subagents . ,(plist-get turn :subagents))
                        (subagents_cost . ,(plist-get turn :work-cost))
                        (subagents_included . ,(plist-get turn :work-included))
                        (reply . ,(and (stringp (plist-get turn :reply))
                                       (substring-no-properties
                                        (drover-bound-text (plist-get turn :reply) 200 text-limit t))))))))))))

(defun drover-anvil--routine-period (routine)
  "Return the totals of the runs ROUTINE made in the period, as data."
  (let ((runs (plist-get routine :runs))
        (sums (make-vector 12 0))
        (unpriced nil))
    (dolist (run runs)
      (let ((turn (plist-get run :turn)))
        (when (plist-get run :woke) (cl-incf (aref sums 0)))
        (when (member (plist-get run :outcome) '("failed" "interrupted")) (cl-incf (aref sums 1)))
        (when (equal (plist-get run :outcome) "skipped") (cl-incf (aref sums 2)))
        (when (and (not (plist-get run :woke)) (eq (plist-get run :state-changed) :false))
          (cl-incf (aref sums 3)))
        (when (plist-get run :woke)
          (if (eq (plist-get turn :found) t) (cl-incf (aref sums 4)) (cl-incf (aref sums 5))))
        (when (eq (plist-get turn :unpriced) t) (setq unpriced t))
        (cl-loop for key in '(:cost :included :input :output :read :write :work-cost :work-included :steps)
                 for index from 6 below 12
                 do (cl-incf (aref sums index) (or (plist-get turn key) 0)))))
    (drover-anvil--compact
     `((runs . ,(length runs))
       (woke . ,(aref sums 0))
       (failed . ,(aref sums 1))
       (skipped . ,(+ (aref sums 2) (or (plist-get routine :skipped) 0)))
       (quiet . ,(aref sums 3))
       (turns_found . ,(aref sums 4))
       (turns_not_found . ,(aref sums 5))
       (cost . ,(aref sums 6))
       (included . ,(aref sums 7))
       (unpriced . ,(and unpriced t))
       (input . ,(aref sums 8))
       (output . ,(aref sums 9))
       (cache_read . ,(aref sums 10))
       (cache_write . ,(aref sums 11))
       (subagents_cost . ,(apply #'+ (mapcar (lambda (run) (or (plist-get (plist-get run :turn) :work-cost) 0))
                                            runs)))))))

(defun drover-anvil--routine-data (routine with-runs text-limit)
  "Return ROUTINE, as `drover-routines-gather' tells it, as data.
With WITH-RUNS, its runs of the period, their texts cut to TEXT-LIMIT."
  (let ((host (plist-get routine :host)))
    (drover-anvil--compact
     `((host . ,(drover-anvil--line (or host drover-host) 100))
       (source . ,(plist-get routine :source))
       (id . ,(plist-get routine :id))
       (name . ,(drover-anvil--line (plist-get routine :name) 200))
       (kind . ,(plist-get routine :kind))
       (wakes_model . ,(plist-get routine :wakes))
       (trigger . ,(plist-get routine :trigger))
       (status . ,(plist-get routine :status))
       (created . ,(drover-anvil--time (plist-get routine :created)))
       (next . ,(drover-anvil--time (plist-get routine :next)))
       (expires . ,(drover-anvil--time (plist-get routine :expires)))
       (ended . ,(drover-anvil--time (plist-get routine :ended)))
       (runs_ever . ,(plist-get routine :runs-ever))
       (session . ,(drover-anvil--routine-link (plist-get routine :link) host))
       (title . ,(drover-anvil--line (plist-get routine :title) 160))
       (scheduled_by . ,(drover-anvil--routine-link (plist-get routine :by-link) host))
       (by . ,(plist-get routine :by))
       (self_scheduled . ,(and (eq (plist-get routine :self) t) t))
       (subagent . ,(plist-get routine :subagent))
       (directory . ,(and (plist-get routine :directory)
                          (drover-anvil--line (if host (plist-get routine :directory)
                                                (abbreviate-file-name (plist-get routine :directory)))
                                              300)))
       (text . ,(drover-anvil--text (plist-get routine :text) 20 text-limit))
       (period . ,(drover-anvil--routine-period routine))
       (runs . ,(and with-runs
                     (vconcat (mapcar (lambda (run) (drover-anvil--routine-run run host text-limit))
                                      (plist-get routine :runs)))))))))

(defun drover-anvil--routine-cost (routine)
  "Return what the runs of ROUTINE cost in the period, paid and included."
  (apply #'+ (mapcar (lambda (run)
                       (let ((turn (plist-get run :turn)))
                         (+ (or (plist-get turn :cost) 0) (or (plist-get turn :included) 0))))
                     (plist-get routine :runs))))

(defun drover-anvil--tool-routines (&optional since until host offset limit text_limit runs)
  "Return the routines of every host's agents from SINCE to UNTIL, with runs.
A routine is work that comes back by itself: an automation of an agent
service, such as OpenCode's (a prompt, a Code Mode program or a
command, at times or on events), or a prompt drover's queue sends again
and again (recurring, on each event of a watch, or scheduled once,
maybe by its session for itself, again and again).  Each is told with
its runs in the period: how each went, the session it woke, and what
the turn it started there cost and replied, its subagents' cost apart.
The most costly first.  HOST, OFFSET, LIMIT, TEXT_LIMIT and RUNS narrow
the answer, as the parameters below tell.

MCP Parameters:
  since - Start of the period, seconds since the epoch or ISO 8601;
      seven days before its end by default
  until - End of the period, seconds since the epoch or ISO 8601; now
      by default
  host - \"local\" for this host's routines, or a host's name; every
      host's by default
  offset - (integer) Routines to skip, the most costly first, 0 by
      default
  limit - (integer) Routines answered at most, 100 by default
  text_limit - (integer) Characters of each reply, output and prompt at
      most, 300 by default, 1000 at most
  runs - (boolean) false for the totals of each routine alone, without
      its runs; true by default"
  (drover-start)
  (require 'drover-routines)
  (let* ((caller (drover-anvil--caller))
         (until (float (or (drover-anvil--read-time until) (float-time))))
         (since (float (or (drover-anvil--read-time since) (- until (* 7 86400)))))
         (offset (if (natnump offset) offset 0))
         (limit (max 1 (min 500 (if (natnump limit) limit 100))))
         (text-limit (max 20 (min drover-routines-reply-limit (if (natnump text_limit) text_limit 300))))
         (with-runs (not (drover-anvil--false-p runs)))
         (stop nil))
    (unless (< since until)
      (drover-anvil--refuse "The period ends before it starts"))
    (let ((id (drover-anvil--job
               "drover-routines" caller nil :seconds (+ drover-prompts-timeout 30)
               :finally (lambda (_id) (when stop (funcall stop))))))
      (condition-case err
          (setq stop
                (drover-routines-gather
                 since until
                 (lambda (result)
                   (let* ((routines (sort (seq-filter (lambda (routine)
                                                        (drover-anvil--host-match-p (plist-get routine :host) host))
                                                      (plist-get result :routines))
                                          :key #'drover-anvil--routine-cost :reverse t))
                          (page (seq-take (nthcdr offset routines) limit)))
                     (drover-anvil--done
                      id `((outcome . ,(format "%d routines" (length routines)))
                           (since . ,(drover-anvil--time since))
                           (until . ,(drover-anvil--time until))
                           (count . ,(length routines))
                           (offset . ,offset)
                           (truncated . ,(and (> (length routines) (+ offset limit)) t))
                           (hosts . ,(drover-anvil--hosts-data
                                      (seq-filter (lambda (entry)
                                                    (drover-anvil--host-match-p (plist-get entry :host) host))
                                                  (plist-get result :hosts))))
                           (routines . ,(vconcat (mapcar (lambda (routine)
                                                           (drover-anvil--routine-data routine with-runs text-limit))
                                                         page)))))))))
        (error (drover-anvil--fail id (drover-error-message err))))
      (drover-anvil--answer id))))

;;;; Lists of items

(declare-function drover-items-list-of "drover-items" (session))
(declare-function drover-items-items "drover-items" (list))
(declare-function drover-items-check "drover-items" (session given callback))
(declare-function drover-items-set "drover-items" (session items &optional call))
(declare-function drover-items-find-headings "drover-items" (list callback))
(declare-function drover-items-want-archived "drover-items" (list))
(declare-function drover-items--serving-table "drover-items" ())
(declare-function drover-items-heading-told "drover-items" (item))
(declare-function drover-remote-items-read "drover-remote-items" (session &optional callback wait))
(declare-function drover-remote-items-give "drover-remote-items" (session given callback))
(declare-function drover-remote-items-refusal "drover-remote-items" (session &optional action))
(declare-function drover-remote-handoff-refusal "drover-remote-handoff" (session))
(declare-function drover-items-sessions-cut "drover-items" (item limit to))
(defvar drover-items-sessions-told)
(declare-function drover-items-session-link "drover-items" (session))
(declare-function drover-items--session-given "drover-items" (text))
(declare-function drover-items-item-status "drover-items" (item))
(declare-function drover-items-goes "drover-items" (item))
(declare-function drover-items-chosen-by "drover-items" (item))
(declare-function drover-items-taker "drover-items" (item))
(declare-function drover-items-link-text "drover-items" (item))
(declare-function drover-items-table "drover-items" (items &optional faces))
(declare-function drover-items-table-parts "drover-items" (items &optional faces))
(defvar drover-items--serving)

(defconst drover-anvil--item-fields
  '((title . :title) (status . :status) (link . :link) (next . :next) (note . :note)
    (heading . :heading) (session . :session) (id . :id))
  "The fields of an item an agent gives, by their names, and as drover takes them.")

(defun drover-anvil--items-given (value)
  "Return the items VALUE gives, as `drover-items-check' takes them, or refuse.
VALUE is an array of objects, or a string holding one in JSON, as some
clients send arrays: each object becomes a plist of its fields, :index
its place from 1, :unknown the names of fields an item has not, and
:malformed for a value that is no object."
  (let ((items (cond ((vectorp value) (append value nil))
                     ((null value) nil)
                     ((and (stringp value) (length< value 1000000) (string-match-p "\\`[ \t\r\n]*\\[" value))
                      (condition-case nil
                          (append (json-parse-string value :object-type 'alist :array-type 'array
                                                     :null-object nil :false-object :json-false)
                                  nil)
                        (error (drover-anvil--refuse "items holds no JSON array of objects"))))
                     (t (drover-anvil--refuse "items must be an array of objects, each with a title and a status"))))
        (index 0))
    (mapcar (lambda (object)
              (cl-incf index)
              (if (not (and (listp object) (seq-every-p (lambda (entry) (and (consp entry) (symbolp (car entry))))
                                                        object)))
                  (list :index index :malformed t)
                (let ((given (list :index index))
                      (unknown nil))
                  (pcase-dolist (`(,name . ,field) object)
                    (if-let* ((key (alist-get name drover-anvil--item-fields)))
                        (setq given (plist-put given key field))
                      (push (symbol-name name) unknown)))
                  (if unknown (plist-put given :unknown (nreverse unknown)) given))))
            items)))

(defun drover-anvil--items-session (key caller &optional action)
  "Return the session whose list the tools act on: KEY's, else CALLER's; or refuse.
The list of a session of another host is kept by its host, which the
tools go through: one whose host cannot be asked is refused, the host
named and why, as one running a drover that keeps no list for other
hosts.  ACTION, \"give\" for a tool giving items, has its host's access
checked too (see `drover-remote-items-refusal')."
  (let ((session (if (drover-anvil--given key)
                     (drover-anvil--session key)
                   (or (and caller (drover-index-session caller))
                       (drover-anvil--refuse "Name the session whose list it is (key): the caller is unknown, its client naming no session drover knows")))))
    (when (drover-session-host session)
      (unless (and (featurep 'drover-remote) (require 'drover-remote-items nil t))
        (drover-anvil--refuse "%s runs on %s, which keeps its list, and drover-remote-mode is off"
                              (drover-anvil-key-string session) (drover-host-label (drover-session-host session))))
      (when-let* ((why (drover-remote-items-refusal session action)))
        (drover-anvil--refuse "%s runs on %s, which keeps its list: %s"
                              (drover-anvil-key-string session) (drover-host-label (drover-session-host session))
                              why)))
    session))

(defun drover-anvil--item-data (item)
  "Return ITEM, of a list of `drover-items', as data the tools answer with.
Its sessions, the one it records and those serving its heading, are
told with their status, one archived as such: it took the item, and is
where its work was done.  `drover-items-sessions-told' at most:
sessions_left_out tells how many more."
  (let ((told (drover-items-heading-told item))
        (sent (plist-get item :sent))
        (place (plist-get item :place))
        (cut (drover-items-sessions-cut item drover-items-sessions-told "in a tool's answer")))
    (drover-anvil--compact
     `((id . ,(plist-get item :id))
       (title . ,(plist-get item :title))
       (status . ,(symbol-name (drover-items-item-status item)))
       (link . ,(drover-items-link-text item))
       (next . ,(plist-get item :next))
       (note . ,(plist-get item :note))
       (heading . ,(when-let* ((id (plist-get item :heading)))
                     (drover-anvil--compact
                      `((id . ,id)
                        (title . ,(drover-anvil--line (car told) 300))
                        (found . ,(if (cdr told) t :json-false))))))
       ;; The session that took it: the one it records, or the one its host told so.
       (session . ,(if-let* ((session (plist-get item :session)))
                       (drover-anvil--line (drover-items-session-link session) 300)
                     (when-let* ((taker (drover-items-taker item))
                                 ((drover-session-backend taker)))
                       (drover-anvil--link taker))))
       (sessions . ,(when-let* ((sessions (car cut)))
                      (vconcat (mapcar (lambda (session)
                                         (drover-anvil--compact
                                          ;; One another host told, which this host cannot name, has no key.
                                          `((key . ,(and (drover-session-backend session)
                                                         (drover-anvil-key-string session)))
                                            (link . ,(and (drover-session-backend session)
                                                          (drover-anvil--link session)))
                                            (title . ,(drover-anvil--line (drover-session-display-title session) 160))
                                            (status . ,(symbol-name (drover-session-status session)))
                                            (archived . ,(and (drover-session-archived session) t)))))
                                       sessions))))
       (sessions_left_out . ,(and (> (cdr cut) 0) (cdr cut)))
       (goes . ,(symbol-name (or (drover-items-goes item) 'none)))
       (chosen_by . ,(symbol-name (drover-items-chosen-by item)))
       (place . ,(and place (drover-anvil--compact `((uri . ,(plist-get place :uri)) (name . ,(plist-get place :name))))))
       (sent . ,(and sent `((goes . ,(symbol-name (car sent))) (at . ,(drover-anvil--time (cdr sent))))))))))

(declare-function drover-items-given-whole-p "drover-items" (list ids))
(declare-function drover-items-listing-turn "drover-items" (session callback))

(defconst drover-anvil--items-turn-wait 10
  "Seconds at most drover-session-items-set waits to learn its caller's turn.
Whether that turn is one of a command listing the items, which the
session's backend tells, as `drover-recap' fetches it: a backend that
never answers leaves the call shown by what it gave alone.")

(defun drover-anvil--items-show (id session caller key list given then)
  "Call THEN with `shown' or `hidden', whether drover shows LIST in its view.
LIST is SESSION's, as kept after a call of drover-session-items-set by
the session CALLER, naming KEY, that gave the items GIVEN, plists, for
the job ID.  It shows when the call gave the caller's own list, and
gave it as a whole (see `drover-items-given-whole-p'), or in a turn of
a command listing the items (see `drover-items-listing-turn'), as its
backend tells within `drover-anvil--items-turn-wait' seconds.  What the
tool answers as show, which a front end reading the answer follows, as
Claude Code's hook does.  THEN is called once, possibly before this
returns."
  (cond
   ((not (or (not (drover-anvil--given key))
             (equal (drover-session-key session) caller)))
    (funcall then 'hidden))
   ((drover-items-given-whole-p list (mapcar (lambda (item) (plist-get item :id)) given))
    (funcall then 'shown))
   (t
    (let ((answered nil)
          (timer nil))
      (cl-flet ((answer (listing)
                  (unless answered
                    (setq answered t)
                    (when (timerp timer)
                      (cancel-timer timer))
                    (drover-anvil--call id then (if listing 'shown 'hidden)))))
        (setq timer (run-at-time drover-anvil--items-turn-wait nil
                                 (lambda ()
                                   (drover-with-reporting "Anvil items"
                                     (answer nil)))))
        (drover-items-listing-turn session (lambda (listing)
                                             (drover-with-reporting "Anvil items"
                                               (answer listing)))))))))

(defun drover-anvil--items-answer (session list &optional outcome show)
  "Return what the tools answer of SESSION's LIST, as data, with OUTCOME.
Every item of LIST, however many, and the list as the table drover
shows the user (see `drover-items-table'), which holds a bounded number
of characters: table_left_out tells how many items it leaves out, when
it leaves some out.  SHOW, for the answer of a call that gave items,
is `shown' or `hidden': whether drover shows the user that table in the
session's view after the call."
  (let* ((items (and list (drover-items-items list)))
         ;; The sessions serving the headings of another host's list are those it told.
         (drover-items--serving (and items (not (drover-session-host session))
                                     (drover-items--serving-table)))
         (table (drover-items-table-parts items)))
    `((outcome . ,(or outcome "read"))
      (key . ,(drover-anvil-key-string session))
      (link . ,(drover-anvil--link session))
      (title . ,(drover-anvil--line (drover-session-display-title session) 160))
      (count . ,(length items))
      (items . ,(vconcat (mapcar #'drover-anvil--item-data items)))
      ,@(and show `((show . ,(if (eq show 'shown) t :json-false))))
      (table . ,(car table))
      (table_left_out . ,(and table (> (cdr table) 0) (cdr table)))
      (note . ,(and (null list) "This session has no list")))))

(defun drover-anvil--items-for-host (given)
  "Return GIVEN, items an agent gives, as the host keeping their list reads them.
A session an item names is named by its link, its host told, this
host's included: a key names a session of this host's lists alone,
which another host cannot read.  One this host does not know is left as
given, for that host to refuse."
  (mapcar (lambda (item)
            (let ((session (plist-get item :session)))
              (if-let* (((stringp session))
                        ((not (string-blank-p session)))
                        (named (drover-items--session-given session))
                        ((plist-get named :engine)))
                  (plist-put (copy-sequence item) :session
                             (drover-links-link (list :engine (plist-get named :engine) :id (plist-get named :id)
                                                      :host (or (plist-get named :host) drover-host))))
                item)))
          given))

(defun drover-anvil--items-refusal (problems)
  "Return the refusal of a list whose items PROBLEMS tell, each a string."
  (format "Nothing kept: %s.  Items are named by their place in items, from 1.  A link is an Org link to what it names: https://…, [[id:ID][title]] of a heading that exists, agent-session:… of a session drover-sessions lists, file:… of a file that exists; or give none"
          (string-join problems "; ")))

(defun drover-anvil--tool-items-set (items &optional key review)
  "Keep ITEMS as the list of the session KEY, the caller's by default.
Drover keeps the list of a session's items across a compaction of the
conversation and restarts of Emacs.  An item given without id is added,
numbered; one with the id of an item the list holds updates it, the
fields it gives replacing those it had; the items not given stay.
REVIEW is ignored: it asked the user to review the list once, and text
written then still passes it.  A call naming a link that cannot be what
it says, or a session drover
does not know, is refused, each such item named, and nothing is kept.
A list holds as many items as it is given.  It answers with the list as
kept, every item of it, with table, the list as a Markdown table (see
`drover-items-table'), with table_left_out, how many items that table
leaves out when it leaves some out, and with show, true when drover shows
the user that table in the session's view: after a call that gave the
caller's own list as a whole, adding an item or giving every item it
holds, and after any call giving it in a turn of a command that lists
the items, such as /threads (see `drover-anvil--items-show').  The list
of a session of another host is kept by its host, which is given the
items, checks them and answers.

MCP Parameters:
  items - (array) The items, each an object with title and status, one
      of open, blocked, scheduled, done and decided; and optionally link,
      an Org link to what it names, such as [[id:ID][title]],
      [[https://…][title]] or agent-session:…; next, its next step; note;
      heading, the Org ID of its heading; session, the key or the link
      of the session working on it, as drover-sessions tells them; id,
      the number of an item the list holds, to update it
  key - The session whose list it is, as drover-sessions tells it; the
      caller's own by default
  review - (boolean) accepted and ignored: no list waits for a review"
  ;; Lists waited for a review once: text written then still passes it.
  (ignore review)
  (drover-start)
  (require 'drover-items)
  (let* ((caller (drover-anvil--caller))
         (session (drover-anvil--items-session key caller "give"))
         (source (drover-session-key session))
         (given (drover-anvil--items-given items))
         (there (drover-session-host session)))
    ;; Another host tells whether its session has a list.
    (when (and (null given) (not there) (null (drover-items-list-of session)))
      (drover-anvil--refuse "%s has no list yet: give its items" (drover-anvil-key-string session)))
    ;; An older drover would keep the item, and drop its session unsaid.
    (when-let* ((there)
                ((seq-some (lambda (item) (plist-get item :session)) given))
                ((require 'drover-remote-handoff nil t))
                (why (drover-remote-handoff-refusal session)))
      (drover-anvil--refuse "%s runs on %s, which keeps its list: %s"
                            (drover-anvil-key-string session) (drover-host-label there) why))
    (drover-anvil--log "drover-session-items-set" caller source "acting"
                       (format "%d item%s%s" (length given) (if (length= given 1) "" "s")
                               (if there (concat ", on " there) "")))
    (let ((id (drover-anvil--job "drover-session-items-set" caller source :seconds 90)))
      (if there
          (drover-anvil--call
           id #'drover-remote-items-give session (drover-anvil--items-for-host given)
           (lambda (result)
             (drover-with-reporting "Anvil items"
               (cond
                ((plist-get result :problems)
                 (drover-anvil--fail id (drover-anvil--items-refusal (plist-get result :problems))))
                ((plist-get result :failure)
                 (drover-anvil--fail id (format "%s keeps nothing: %s" (drover-host-label there)
                                                (plist-get result :failure))))
                (t (drover-anvil--call
                    id #'drover-anvil--items-show id session caller key (plist-get result :list) given
                    (lambda (show)
                      (drover-anvil--done
                       id (drover-anvil--items-answer
                           (or (drover-index-session source) session)
                           (plist-get result :list) "kept" show)))))))))
        (drover-anvil--call
         id #'drover-items-check session given
         (lambda (result)
           (drover-anvil--call
            id (lambda ()
                 (if (cdr result)
                     (drover-anvil--fail id (drover-anvil--items-refusal (cdr result)))
                   (let ((list (drover-items-set session (car result) t)))
                     (drover-anvil--items-show
                      id session caller key list (car result)
                      (lambda (show)
                        (drover-anvil--done id (drover-anvil--items-answer session list "kept" show)))))))))))
      (drover-anvil--answer id))))

(defconst drover-anvil--items-archived-wait 10
  "Seconds at most drover-session-items waits for the archived sessions fetched.
A session that took an item is often archived since: its backend tells
of it once the archived sessions are fetched, which may never answer.")

(defun drover-anvil--items-poll (id)
  "Settle the job ID, of drover-session-items, once its sessions are known.
That is once its headings were looked for, and the archived sessions
fetched for them arrived, or `drover-anvil--items-archived-wait' seconds
passed."
  (when-let* ((ready (drover-anvil--job-get id :ready)))
    (let ((session (drover-index-session (drover-anvil--job-get id :key))))
      (cond ((null session) (drover-anvil--fail id "Its session is gone"))
            ((and (< (- (float-time) ready) drover-anvil--items-archived-wait)
                  (drover-fetch-pending-p drover-anvil--items-archived-wait))
             nil)
            (t (drover-anvil--done id (drover-anvil--items-answer session (drover-items-list-of session))))))))

(defun drover-anvil--tool-items (&optional key)
  "Return the list of items of the session KEY, the caller's by default.
Each item with its number, title, status, link, next step, note, its
heading, the session it records and those serving its heading, those
archived since too, where it goes, the user's choice or `taken' for one
another session took (see `drover-items-goes'), and the place of its
heading once the user chose one.  An item with a heading takes the
heading's status.  Every item is told, however many.  With table,
the list as the Markdown table drover shows the user (see
`drover-items-table'), and table_left_out, how many items that table
leaves out when it leaves some out.  The list of a session of another
host is read from its host, which keeps it.

MCP Parameters:
  key - The session whose list it is, as drover-sessions tells it; the
      caller's own by default"
  (drover-start)
  (require 'drover-items)
  (let* ((caller (drover-anvil--caller))
         (session (drover-anvil--items-session key caller))
         (source (drover-session-key session)))
    (if (drover-session-host session)
        (drover-anvil--items-there session caller)
      (let* ((list (drover-items-list-of session))
             (id (drover-anvil--job "drover-session-items" caller source :seconds 60
                                    :poll #'drover-anvil--items-poll)))
        (drover-anvil--log "drover-session-items" caller source "done"
                           (format "%d items" (length (and list (drover-items-items list)))))
        (if (null list)
            (drover-anvil--done id (drover-anvil--items-answer session nil))
          ;; The sessions archived since, which serve its headings, are fetched meanwhile.
          (drover-items-want-archived list)
          ;; Headings in no file visited are looked for first.
          (drover-anvil--call id #'drover-items-find-headings list
                              (lambda ()
                                (drover-anvil--call id (lambda ()
                                                         (drover-anvil--job-put id :ready (float-time))
                                                         (drover-anvil--advance id))))))
        (drover-anvil--answer id)))))

(defun drover-anvil--items-there (session caller)
  "Return the list of SESSION, another host's, read from its host, for CALLER.
Its host looks for its headings and waits for the archived sessions
serving them, as this host does for a list of its own; nothing is
waited for in Emacs."
  (let* ((source (drover-session-key session))
         (host (drover-host-label (drover-session-host session)))
         (id (drover-anvil--job "drover-session-items" caller source :seconds 60)))
    (drover-anvil--log "drover-session-items" caller source "acting" (concat "read on " host))
    (drover-anvil--call
     id #'drover-remote-items-read session
     (lambda (result)
       (drover-with-reporting "Anvil items"
         (if-let* ((why (plist-get result :failure)))
             (drover-anvil--fail id (format "%s did not tell its list: %s" host why))
           (drover-anvil--call
            id (lambda ()
                 (drover-anvil--done id (drover-anvil--items-answer
                                         (or (drover-index-session source) session)
                                         (plist-get result :list))))))))
     t)
    (drover-anvil--answer id)))

;;;; Drafts of messages

(declare-function drover-drafts--key "drover-drafts" (session))
(declare-function drover-drafts--list "drover-drafts" (key))
(declare-function drover-drafts-get "drover-drafts" (key number))
(declare-function drover-drafts-check-to "drover-drafts" (kind given))
(declare-function drover-drafts-check-text "drover-drafts" (kind text))
(declare-function drover-drafts-check-files "drover-drafts" (kind paths &optional directory host))
(declare-function drover-drafts--sending-host "drover-drafts" (kind))
(declare-function drover-drafts-create "drover-drafts" (session kind to text &optional files))
(declare-function drover-drafts-revise "drover-drafts" (key number to text &optional files))
(declare-function drover-drafts-seen "drover-drafts" (key numbers))
(declare-function drover-drafts-discard "drover-drafts" (key number by))
(declare-function drover-drafts-send "drover-drafts" (key number by callback))
(declare-function drover-drafts-take-prompts "drover-drafts" (session))
(declare-function drover-drafts-kind-label "drover-drafts" (kind))
(declare-function drover-drafts-plan-p "drover-drafts" (draft))
(declare-function drover-drafts--put "drover-drafts" (key number &rest properties))
(autoload 'drover-drafts-terraform-check-to "drover-drafts-terraform")
(autoload 'drover-drafts-terraform-origin "drover-drafts-terraform")
(autoload 'drover-drafts-terraform-plan "drover-drafts-terraform")
(defvar drover-drafts-terraform-plan-seconds)

(defun drover-anvil--drafts-session ()
  "Return the session calling a tool of drafts, which keeps its drafts, or refuse.
The approvals its user typed where drover was not told yet are read
first (see `drover-drafts-take-prompts')."
  (drover-start)
  (require 'drover-drafts)
  (let* ((caller (drover-anvil--caller))
         (session (or (and caller (drover-index-session caller))
                      (drover-anvil--refuse "Drafts belong to the session that writes them, and your client names no session drover knows"))))
    (when (drover-session-host session)
      (drover-anvil--refuse "%s runs on %s, which keeps its drafts" (drover-anvil-key-string session)
                            (drover-host-label (drover-session-host session))))
    (drover-drafts-take-prompts session)
    session))

(defun drover-anvil--draft-number (value)
  "Return the number of a draft VALUE names, or refuse."
  (let ((number (cond ((natnump value) value)
                      ((and (stringp value) (string-match "\\`[ \t]*#?\\([0-9]+\\)[ \t]*\\'" value))
                       (string-to-number (match-string 1 value))))))
    (unless (and number (> number 0))
      (drover-anvil--refuse "number must be the number of a draft, such as 3"))
    number))

(defun drover-anvil--draft-kind (value)
  "Return the kind of draft VALUE names, or refuse."
  (pcase value
    ((or "slack" 'slack) 'slack)
    ((or "email" 'email "mail") 'email)
    ((or "terraform" 'terraform) (drover-anvil--refuse "drover-plan-create makes a plan of Terraform"))
    (_ (drover-anvil--refuse "kind must be slack or email"))))

(defun drover-anvil--draft-to (kind fields)
  "Return where a draft of KIND goes, as FIELDS tell, or refuse.
FIELDS are the tool's arguments, as a plist."
  (condition-case err
      (drover-drafts-check-to kind fields)
    (error (drover-anvil--refuse "%s" (drover-error-message err)))))

(defun drover-anvil--draft-text (kind text)
  "Return TEXT, the text of a draft of KIND, or refuse."
  (condition-case err
      (drover-drafts-check-text kind text)
    (error (drover-anvil--refuse "%s" (drover-error-message err)))))

(defun drover-anvil--draft-paths (value)
  "Return the paths VALUE, the tool's argument files, names, as a list."
  (drover-anvil--strings value "files" "the paths of files"))

(defun drover-anvil--strings (value name what)
  "Return VALUE, the tool's argument NAME, an array of WHAT, as a list, or refuse.
VALUE is an array of strings, a string holding one in JSON, as some
clients send arrays, or one string; nil when not given."
  (let ((strings (cond
                  ((null value) nil)
                  ((vectorp value) (append value nil))
                  ((proper-list-p value) value)
                  ((and (stringp value) (string-match-p "\\`[ \t\r\n]*\\[" value))
                   (condition-case nil
                       (append (json-parse-string value :array-type 'array) nil)
                     (error (drover-anvil--refuse "%s holds no JSON array of %s" name what))))
                  ((stringp value) (if (string-blank-p value) nil (list value)))
                  (t (drover-anvil--refuse "%s must be an array of %s" name what)))))
    (unless (seq-every-p #'stringp strings)
      (drover-anvil--refuse "%s must be an array of %s" name what))
    strings))

(defun drover-anvil--draft-files (session kind value host)
  "Return the files VALUE, the tool's argument files, names, or refuse.
For a draft of KIND of SESSION going from HOST, nil for this one; see
`drover-drafts-check-files'."
  (condition-case err
      (drover-drafts-check-files kind (drover-anvil--draft-paths value)
                                 (drover-session-directory session) host)
    (error (drover-anvil--refuse "%s" (drover-error-message err)))))

(defun drover-anvil--draft-files-data (files)
  "Return FILES, those a draft carries, as data the tools answer with."
  (and files
       (vconcat (mapcar (lambda (file)
                          `((path . ,(plist-get file :path)) (name . ,(plist-get file :name))
                            (size . ,(plist-get file :size))))
                        files))))

(defconst drover-anvil--plan-length 60000
  "Characters at most of a plan's text the tools answer with: its start.")

(defun drover-anvil--draft-text-data (draft)
  "Return the text of DRAFT as data the tools answer with.
Of a plan longer than `drover-anvil--plan-length', the start, saying so."
  (let ((text (plist-get draft :text)))
    (if (and (drover-drafts-plan-p draft) (length> text drover-anvil--plan-length))
        `((text . ,(substring text 0 drover-anvil--plan-length))
          (text_cut . ,(format "the first %d characters of %d, which the user is shown whole"
                               drover-anvil--plan-length (length text))))
      `((text . ,text)))))

(defun drover-anvil--draft-data (draft)
  "Return DRAFT as data the tools answer with."
  (let ((to (plist-get draft :to))
        (outcome (plist-get draft :outcome)))
    (drover-anvil--compact
     `((number . ,(plist-get draft :id))
       (kind . ,(symbol-name (plist-get draft :kind)))
       (status . ,(symbol-name (plist-get draft :status)))
       (to . ,(drover-anvil--compact
               (pcase (plist-get draft :kind)
                 ('slack `((channel . ,(plist-get to :channel)) (thread_ts . ,(plist-get to :thread))
                           (link . ,(plist-get to :link))))
                 ('terraform (cl-flet ((pairs (field)
                                         (and (plist-get to field)
                                              (vconcat (mapcar (lambda (pair) (concat (car pair) "=" (cdr pair)))
                                                               (plist-get to field))))))
                               `((directory . ,(plist-get to :directory)) (host . ,(plist-get to :host))
                                 (arguments . ,(and (plist-get to :arguments) (vconcat (plist-get to :arguments))))
                                 (environment . ,(pairs :environment)) (secrets . ,(pairs :secrets))
                                 (terraform . ,(plist-get to :program)))))
                 (_ `((to . ,(plist-get to :to)) (cc . ,(plist-get to :cc)) (bcc . ,(plist-get to :bcc))
                      (subject . ,(plist-get to :subject)) (reply_to . ,(plist-get to :reply))
                      (from . ,(plist-get to :from)))))))
       ,@(drover-anvil--draft-text-data draft)
       (files . ,(drover-anvil--draft-files-data (plist-get draft :files)))
       (revision . ,(plist-get draft :revision))
       (edited_by_user . ,(if (eq (plist-get draft :by) 'user) t :json-false))
       (approved_by . ,(and (eq (plist-get draft :status) 'approved)
                            (if (eq (plist-get draft :approval) 'prompt) "prompt" "user")))
       (sent_from . ,(plist-get draft :host))
       (link . ,(plist-get outcome :link))
       (result . ,(and (drover-drafts-plan-p draft) (plist-get outcome :label)))
       (log . ,(plist-get draft :report))
       (sent . ,(and (plist-get draft :sent) (drover-anvil--time (plist-get draft :sent))))
       (error . ,(plist-get draft :error))))))

(defconst drover-anvil--draft-shown-note
  "Drover shows this draft to the user, who may edit it, approve it or send it: write nothing of its text in your reply.  Send it only once the user approved it, by drover-draft-send: it refuses a draft not approved."
  "What the tools creating or changing a draft tell the agent of it.")

(defun drover-anvil--draft-fields (link channel thread-ts to cc bcc subject reply-to from)
  "Return the tool's arguments of where a draft goes, as a plist.
LINK, CHANNEL and THREAD-TS for Slack, TO, CC, BCC, SUBJECT, REPLY-TO
and FROM for an email."
  (list :link link :channel channel :thread thread-ts :to to :cc cc :bcc bcc
        :subject subject :reply reply-to :from from))

(defun drover-anvil--draft-session-draft (session number)
  "Return SESSION's draft NUMBER, as (KEY NUMBER DRAFT), or refuse.
KEY is the key the drafts of SESSION are kept by."
  (let* ((key (drover-drafts--key session))
         (number (drover-anvil--draft-number number)))
    (list key number (or (drover-drafts-get key number)
                         (drover-anvil--refuse "No draft #%d in this session" number)))))

(defun drover-anvil--tool-draft-create (kind text &optional link channel thread_ts to cc bcc subject reply_to from files)
  "Write a draft of KIND, a message of TEXT, for the caller's session to send.
Drover keeps it for the session and numbers it; the user sees it,
edits it, and approves or sends it.  LINK, or CHANNEL and THREAD_TS,
tell where a Slack message goes; TO, CC, BCC, SUBJECT, REPLY_TO and
FROM where an email goes.  FILES go with it: Slack posts them with the
message, its text their comment; an email attaches them.

MCP Parameters:
  kind - slack or email
  text - The message, as it goes: Slack's mrkdwn, or an email's body
  link - Slack: the permalink of the message to reply to in its thread,
      or the link of the channel, direct message or person to write to
  channel - Slack, without link: the channel's name or ID, or a
      person's ID, or IDs joined by commas for a group message
  thread_ts - Slack, without link: the ts of the thread to reply in
  to - Email: the recipients, comma-separated; may be left out for a reply
  cc - Email: the copied recipients
  bcc - Email: the blind-copied recipients
  subject - Email: the subject; a reply keeps the original's
  reply_to - Email: the Message-ID of the message to reply to; the
      reply goes to all its recipients, in its thread
  from - Email: the address to send from, when not the one the
      original was sent to
  files - (array) Paths of files of this host to send with the message,
      absolute or relative to the session's directory: Slack posts them
      in the message, an email attaches them.  Drover keeps what they
      hold now: a file changed before the message goes stops it"
  (let* ((session (drover-anvil--drafts-session))
         (kind (drover-anvil--draft-kind kind))
         (to (drover-anvil--draft-to kind (drover-anvil--draft-fields link channel thread_ts to cc bcc
                                                                      subject reply_to from)))
         (text (drover-anvil--draft-text kind text))
         (files (drover-anvil--draft-files session kind files (drover-drafts--sending-host kind)))
         (draft (drover-drafts-create session kind to text files)))
    (drover-anvil--log "drover-draft-create" (drover-session-key session) (drover-session-key session) "done"
                       (format "#%d, %s%s" (plist-get draft :id) (drover-drafts-kind-label kind)
                               (if files (format ", %d file%s" (length files) (if (length= files 1) "" "s")) "")))
    (drover-anvil--json `((outcome . "created") ,@(drover-anvil--draft-data draft)
                          (note . ,drover-anvil--draft-shown-note)))))

(defun drover-anvil--draft-new-to (draft fields)
  "Return where DRAFT goes once FIELDS, the tool's arguments, change it, or nil.
Nil when FIELDS change nothing of it.  Of an email, what they do not
give stays as it was.  Of a Slack message, a link or a channel given
names a new place, with the thread given alone; a thread alone moves
the message to that thread of its channel."
  (cl-flet ((given (field) (drover-anvil--given (plist-get fields field))))
    (when (seq-some (lambda (value) (and (stringp value) (drover-anvil--given value))) fields)
      (let ((kind (plist-get draft :kind))
            (old (plist-get draft :to)))
        (drover-anvil--draft-to
         kind
         (if (eq kind 'slack)
             (if (or (given :link) (given :channel))
                 (list :link (given :link) :channel (given :channel) :thread (given :thread))
               (list :channel (plist-get old :channel) :thread (given :thread)))
           (let ((merged (copy-sequence fields)))
             (dolist (field '(:to :cc :bcc :subject :reply :from))
               (unless (given field)
                 (setq merged (plist-put merged field (plist-get old field)))))
             merged)))))))

(defun drover-anvil--tool-draft-update (number &optional text link channel thread_ts to cc bcc subject reply_to from files)
  "Change the caller's draft NUMBER: its TEXT, where it goes, its FILES.
Where it goes is LINK, CHANNEL and THREAD_TS for a Slack message, TO,
CC, BCC, SUBJECT, REPLY_TO and FROM for an email, as for
drover-draft-create.  FILES, given, replace the files it carries.
A draft the user approved, sent or discarded is locked; one the user is
editing, or changed since the caller last read it, is refused, the
refusal telling the text and files as they are.

MCP Parameters:
  number - The draft's number
  text - The new text, whole
  link - Slack: where it goes, as drover-draft-create takes it
  channel - Slack: where it goes, as drover-draft-create takes it
  thread_ts - Slack: where it goes, as drover-draft-create takes it
  to - Email: where it goes, as drover-draft-create takes it
  cc - Email: as drover-draft-create takes it
  bcc - Email: as drover-draft-create takes it
  subject - Email: as drover-draft-create takes it
  reply_to - Email: as drover-draft-create takes it
  from - Email: as drover-draft-create takes it
  files - (array) The files it carries, whole, as drover-draft-create
      takes them, replacing those it had: an empty array removes them;
      left out, they stay"
  (pcase-let* ((session (drover-anvil--drafts-session))
               (`(,key ,number ,draft) (drover-anvil--draft-session-draft session number))
               (new-to (drover-anvil--draft-new-to
                        draft (drover-anvil--draft-fields link channel thread_ts to cc bcc subject reply_to from)))
               (new-text (and (stringp text) (not (string-blank-p text))
                              (drover-anvil--draft-text (plist-get draft :kind) text)))
               (new-files (and files (not (and (stringp files) (string-blank-p files)))
                               (or (drover-anvil--draft-files session (plist-get draft :kind) files
                                                              (plist-get draft :host))
                                   'none))))
    (unless (or new-to new-text new-files)
      (drover-anvil--refuse "Give the new text, where it goes, or its files"))
    (let ((draft (condition-case err (drover-drafts-revise key number new-to new-text new-files)
                   (drover-drafts-changed-by-user
                    (drover-anvil--refuse "The user changed draft #%d since you read it.  Change it as it is now: its text, as JSON: %s%s"
                                          (nth 1 err) (json-serialize (nth 2 err))
                                          (if (nth 3 err)
                                              (format "; its files: %s"
                                                      (json-serialize (vconcat (mapcar (lambda (file) (plist-get file :path))
                                                                                       (nth 3 err)))))
                                            "; no file")))
                   (error (drover-anvil--refuse "%s" (drover-error-message err))))))
      (drover-anvil--log "drover-draft-update" (drover-session-key session) (drover-session-key session) "done"
                         (format "#%d" number))
      (drover-anvil--json `((outcome . "updated") ,@(drover-anvil--draft-data draft)
                            (note . ,drover-anvil--draft-shown-note))))))

(defun drover-anvil--tool-draft-get (number)
  "Return the caller's draft NUMBER as it stands, the user's edits included.

MCP Parameters:
  number - The draft's number"
  (pcase-let* ((session (drover-anvil--drafts-session))
               (`(,key ,number ,draft) (drover-anvil--draft-session-draft session number)))
    (drover-drafts-seen key (list number))
    (drover-anvil--json (drover-anvil--draft-data draft))))

(defun drover-anvil--tool-draft-list ()
  "Return the drafts of the caller's session, oldest first, as they stand."
  (let* ((session (drover-anvil--drafts-session))
         (key (drover-drafts--key session))
         (drafts (plist-get (drover-drafts--list key) :drafts)))
    (drover-drafts-seen key (mapcar (lambda (draft) (plist-get draft :id)) drafts))
    (drover-anvil--json `((count . ,(length drafts))
                          (drafts . ,(vconcat (mapcar #'drover-anvil--draft-data drafts)))))))

(defun drover-anvil--tool-draft-discard (number)
  "Discard the caller's draft NUMBER, which no longer goes.

MCP Parameters:
  number - The draft's number"
  (pcase-let* ((session (drover-anvil--drafts-session))
               (`(,key ,number ,_) (drover-anvil--draft-session-draft session number))
               (draft (condition-case err (drover-drafts-discard key number 'agent)
                        (error (drover-anvil--refuse "%s" (drover-error-message err))))))
    (drover-anvil--log "drover-draft-discard" (drover-session-key session) (drover-session-key session) "done"
                       (format "#%d" number))
    (drover-anvil--json `((outcome . "discarded") ,@(drover-anvil--draft-data draft)))))

(defconst drover-anvil--plan-shown-note
  "Drover shows this plan to the user, who may approve it, apply it or discard it: write nothing of its text in your reply.  Apply it only once the user approved it, by drover-draft-send, which applies this very plan: it refuses a plan not approved."
  "What drover-plan-create tells the agent of a plan.")

(defun drover-anvil--tool-plan-create (directory &optional host arguments environment secrets terraform)
  "Have Terraform plan the configuration of DIRECTORY, for the user to approve.
Drover runs terraform plan on HOST with ARGUMENTS, ENVIRONMENT and
SECRETS, keeps the plan it saves, numbers it and shows it to the user.
TERRAFORM is the program run.

MCP Parameters:
  directory - The directory of the configuration, initialized already
      (terraform init); absolute, of ~, or relative to the session's
      directory, on another host absolute or of ~
  host - The host to plan and apply on, as ssh takes it, such as
      citadel; this host by default
  arguments - (array) Arguments of the plan, such as
      -target=nomad_job.dns, -replace=ADDRESS, -var=NAME=VALUE,
      -var-file=PATH, -destroy or -refresh-only
  environment - (array) Variables Terraform runs with, each NAME=VALUE,
      such as TF_DATA_DIR=/tmp/data; no secret goes here, as the user is
      shown them
  secrets - (array) Variables Terraform runs with whose values are
      secret, each NAME=ENTRY, ENTRY the entry of pass whose first line
      is the value, such as TF_VAR_token=aiur/nomad/token: give every
      one the providers need, as the apply reads them again
  terraform - The program: terraform by default, tofu, or the absolute
      path of one on that host"
  (let* ((session (drover-anvil--drafts-session))
         (source (drover-session-key session))
         (to (condition-case err
                 (drover-drafts-terraform-check-to
                  (list :directory directory :host host :program terraform
                        :arguments (drover-anvil--strings arguments "arguments" "arguments of a plan")
                        :environment (drover-anvil--strings environment "environment" "NAME=VALUE")
                        :secrets (drover-anvil--strings secrets "secrets" "NAME=ENTRY"))
                  (drover-session-directory session))
               (error (drover-anvil--refuse "%s" (drover-error-message err)))))
         (id (drover-anvil--job "drover-plan-create" source source
                                :seconds (+ 60 drover-drafts-terraform-plan-seconds))))
    (drover-anvil--call
     id #'drover-drafts-terraform-plan session to (drover-drafts-terraform-origin directory host)
     (lambda (result)
       (drover-with-reporting "Anvil plan"
         (cond
          ((plist-get result :failure) (drover-anvil--fail-text id (plist-get result :failure)))
          ((plist-get result :unchanged)
           (drover-anvil--refuse-job id "No changes: what is there already matches the configuration, so there is no plan to approve"))
          (t (drover-anvil--done id `((outcome . "created")
                                      ,@(drover-anvil--draft-data (plist-get result :draft))
                                      (note . ,drover-anvil--plan-shown-note))))))))
    (drover-anvil--answer id)))

(defconst drover-anvil--apply-wait 900
  "Seconds drover-draft-send waits for a plan to be applied.")

(defun drover-anvil--apply-answer (session key number)
  "Apply the plan NUMBER of KEY for SESSION's agent, and answer once it ended.
One being applied already is waited for.  Past `drover-anvil--apply-wait'
the answer tells it still is, and the session is told how it went."
  (let* ((source (drover-session-key session))
         (applying-p (lambda () (eq (plist-get (drover-drafts-get key number) :status) 'sending)))
         (started (funcall applying-p))
         (id (drover-anvil--job
              "drover-draft-send" source source :seconds drover-anvil--apply-wait
              :poll (lambda (id)
                      (when (and started (not (funcall applying-p)))
                        (let ((draft (drover-drafts-get key number)))
                          (if (eq (plist-get draft :status) 'sent)
                              (drover-anvil--done id `((outcome . "applied") ,@(drover-anvil--applied-data draft)))
                            (drover-anvil--fail-text
                             id (format "Plan #%d did not apply: %s%s" number (plist-get draft :error)
                                        (if-let* ((report (plist-get draft :report)))
                                            (concat "\n\nThe end of the log:\n" report)
                                          "")))))))
              :timeout (lambda (_id)
                         `((outcome . "applying") (number . ,number)
                           (note . "It is still being applied.  Drover tells you as it ends; drover-draft-send waits for it again")))
              :finally (lambda (_id)
                         (when (funcall applying-p)
                           (drover-drafts--put key number :tell t))))))
    (if started
        (drover-drafts--put key number :tell nil)
      (drover-anvil--call
       id #'drover-drafts-send key number 'agent
       (lambda (result)
         (drover-with-reporting "Anvil plan"
           (if-let* ((why (plist-get result :failure)))
               (drover-anvil--refuse-job id why)
             (setq started t))))))
    (drover-anvil--answer id)))

(defun drover-anvil--applied-data (draft)
  "Return DRAFT, a plan applied, as data without its text, which the agent read."
  (seq-remove (lambda (field) (memq (car-safe field) '(text text_cut))) (drover-anvil--draft-data draft)))

(defun drover-anvil--tool-draft-send (number)
  "Send the caller's draft NUMBER, which the user approved, as it stands now.
The text and where it goes are the draft's at this moment, the user's
edits included.  A plan is applied, as the user read it, and answered
once Terraform ended.  A draft the user has not approved is refused.

MCP Parameters:
  number - The draft's number"
  (pcase-let* ((session (drover-anvil--drafts-session))
               (source (drover-session-key session))
               (`(,key ,number ,draft) (drover-anvil--draft-session-draft session number)))
    (if (drover-drafts-plan-p draft)
        (drover-anvil--apply-answer session key number)
      (let ((id (drover-anvil--job "drover-draft-send" source source :seconds 120)))
        (drover-anvil--call
         id #'drover-drafts-send key number 'agent
         (lambda (result)
           (drover-with-reporting "Anvil draft"
             (if-let* ((why (plist-get result :failure)))
                 (drover-anvil--refuse-job id why)
               (drover-anvil--done id `((outcome . "sent") ,@(drover-anvil--draft-data result)))))))
        (drover-anvil--answer id)))))

;;;; Jobs' answers

(defun drover-anvil--tool-job (job)
  "Return the answer of JOB, a job a tool answered with, once it is there.
While the client waits, it waits for the answer; otherwise it tells
the job is still pending.

MCP Parameters:
  job - The job's identifier"
  (unless (and (stringp job) (gethash job drover-anvil--jobs))
    (drover-anvil--refuse "No job %s: its answer was taken, or it was forgotten"
                          (drover-bound-line (format "%s" job) 64)))
  (drover-anvil--answer job))

;;;; Registering

(defconst drover-anvil--tools
  '((drover-anvil--tool-sessions
     :id "drover-sessions" :read-only t
     :description "List the agent sessions drover knows, across harnesses (OpenCode, Claude Code, agent-shell, Codex) and hosts, most urgent first: key, link (the target of its Org link), title, status, what it waits for, the work its ended turn left running in the background, harness, host, project, directory, model.  Filter by status, harness, project, host, attention.  The caller's own session is marked caller.")
    (drover-anvil--tool-session
     :id "drover-session" :read-only t
     :description "Read one session by key: its link, status, model, what it waits for, the work its ended turn left running in the background, and the recap of its last turn (the user's last prompt, the agent's reply, the files it changed) and the pending requests' identifiers, choices and fields.  A question's field tells its header (title), its question (description) and the Markdown that comes before the question (body), with the whole body's length in body_cut when body is cut.")
    (drover-anvil--tool-create
     :id "drover-session-create"
     :description "Start an agent session, unseen, on this host or another (host), in a directory (the caller's by default), on a harness (the user's preferred one by default), model, effort and agent, and send it a first prompt.  Start one only when the user asks for a new session, or chose a new session in drover's list of items.  For other work you delegate, use a subagent.  Returns its key, its link and what it runs (model, effort, provider); follow its turn with drover-session-wait.  A session that would serve a task another session owns (its first prompt links the heading, or it works in the task's worktree) is refused, the owner named, unless that session is of the same bot as you.  A session running a bot's agent (one the user lists as a bot) is started by that bot's own runs alone, others refused.  On a refusal, tell the user, or call again with override, the reason, which asks the user.")
    (drover-anvil--tool-fork
     :id "drover-session-fork"
     :description "Fork a session whole into a new session, unseen: the caller's own by default.  Fork only when the user asks for a fork, or chose a fork in drover's list of items.  For other work you delegate, use a subagent.  The fork holds the conversation so far.  Link it to an Org heading as its task (task), choose the agent it runs (agent, such as build or plan), and send it a prompt (prompt).  Returns its key and its link.  A harness that cannot fork is refused, and named; so is an agent it does not offer.  A fork of a task another session owns (the task given, else its original's) is refused, the owner named, unless that session is of the same bot as you.  A fork running a bot's agent (the agent given, else its original's) is made by that bot's own runs alone, others refused.  On a refusal, tell the user, or call again with override, the reason, which asks the user.")
    (drover-anvil--tool-task-start
     :id "drover-task-start"
     :description "Start the task of an Org heading, by its ID, as the user does on the heading: its place is made (a worktree of its repository, its main checkout or a folder), and a session starts there, unseen, whose first prompt links the heading and quotes its body.  Start a task only when the user asks for a new session, or chose a new session in drover's list of items.  For other work you delegate, use a subagent.  A task working somewhere already continues: another session starts in its place.  Returns the session's key, link, directory, branch and what it runs (model, effort, provider); its note tells how the repository of a new worktree works (how work finishes, setup, checks).  Its session runs the agent given (agent, such as build or plan), the harness's default otherwise.  Nothing is asked: a choice the heading leaves open (repo, directory) is refused, with the values that work, and so is an agent the harness does not offer.  A task another session owns (it served the task first, or took an open item of the heading) is refused, the owner named, unless that session is of the same bot as you.  A session running a bot's agent is started by that bot's own runs alone, others refused.  On a refusal, tell the user, or call again with override, the reason, which asks the user.")
    (drover-anvil--tool-send
     :id "drover-session-send"
     :description "Send a prompt to a session, as its front end delivers prompts (OpenCode queues or steers a running turn).  drover puts a line naming your session before it, so that its reader knows it comes from you, not the user; do not sign it yourself.  Then wait for its turn with drover-session-wait.  A session that owns open work (an item it took, a task it served first) takes prompts from itself alone, or from another session of the same bot: drover refuses, naming the owner; tell the user, or call again with override, the reason, which asks the user.")
    (drover-anvil--tool-wait
     :id "drover-session-wait" :read-only t
     :description "Wait until a session's turn ends or it needs the user (a permission or a question), with a timeout; answers the outcome, its status and the recap of the turn.  A turn that ended with work left running in the background (background, such as a subagent) ends once the session went on with that work's report.  Emacs never waits: the call does.  Never on the caller itself nor a session waiting on it.")
    (drover-anvil--tool-answer
     :id "drover-session-answer"
     :description "Answer a session's pending question (answers by field key) or permission (decision once, always or reject), or dismiss it.  A session that owns open work (an item it took, a task it served first) is answered by itself alone, or by another session of the same bot: drover refuses, naming the owner; tell the user, or call again with override, the reason, which asks the user.")
    (drover-anvil--tool-interrupt
     :id "drover-session-interrupt"
     :description "Stop a session's running turn.  A session that owns open work (an item it took, a task it served first) is interrupted by itself alone, or by another session of the same bot: drover refuses, naming the owner; tell the user, or call again with override, the reason, which asks the user.")
    (drover-anvil--tool-archive
     :id "drover-session-archive"
     :description "Archive a session, closing its buffer; its conversation stays.  A session that owns open work (an item it took, a task it served first) is archived by itself alone, or by another session of the same bot: drover refuses, naming the owner; tell the user, or call again with override, the reason, which asks the user.")
    (drover-anvil--tool-after
     :id "drover-session-after"
     :description "Have drover send a prompt to your own session after the next event it knows, such as opencode-restart or emacs-restart.  Use it when a step needs that event, such as tools that load only once the service restarts, then end your turn: the session carries on once it happened.  It asks for the event, as a prompt the user schedules does, and the user can cancel it.")
    (drover-anvil--tool-schedule
     :id "drover-schedule"
     :description "Have drover send a session a prompt later: once (in 90m, tomorrow 7:00, an ISO 8601 time), recurring (every weekday 9am Europe/Paris, every 30m), when its running turn ends, or after an event drover knows.  A session of another host is scheduled there, which reads the time with its own clock and events.  It survives restarts, and the user may cancel it.  A session that owns open work (an item it took, a task it served first) has prompts scheduled by itself alone, or by another session of the same bot: drover refuses, naming the owner; tell the user, or call again with override, the reason, which asks the user.")
    (drover-anvil--tool-fire
     :id "drover-schedule-fire"
     :description "Tell drover an event happened, by name, releasing the prompts waiting for it, with what happened; or that it will not happen, cancelling them.")
    (drover-anvil--tool-scheduled
     :id "drover-scheduled" :read-only t
     :description "List the prompts scheduled for later, of every host, the newest first: when each goes, recurring or not, its status, its host and session, who scheduled it.  Beside them, in automations, the automations agent services run by themselves, such as OpenCode's: each one's name, when it runs, what it runs (a prompt, code or a shell command), its status, its host, the session that created it, and how its last run went.")
    (drover-anvil--tool-prompts
     :id "drover-prompts" :read-only t
     :description "Return the prompts the user typed to agents over a period (seven days by default, 31 at most), of every harness and host, oldest first: host, engine, conversation, its link, title, directory, time and text.  Subagents' prompts, programs' and what engines add as the user are none.  Left out, and counted in left_out by reason, of all hosts and of each in hosts: automation (an automation of an agent service, such as OpenCode's, sent it), queue (drover's queue sent it: a run of a recurring prompt or a watch, a prompt an agent scheduled, a goal's), agent (another agent sent it through drover's tools), drover (drover sent it of its own accord) and configured (the user's configuration leaves it out).  A host on an older drover tells no left_out.  For reviews of how the user works with agents.")
    (drover-anvil--tool-permissions
     :id "drover-permissions" :read-only t
     :description "Return the permission prompts agents gave the user over a period, seven days by default and 31 at most, across harnesses and hosts, oldest first, each with its session, action, rules and reply.  The user's own answers are once, always and reject (OpenCode) and allowed and reject (Claude Code).  The others answer no prompt the user saw: batch, rejected with another request of its step that the user rejected; saved, allowed by an approval an always reply to another request saved; plugin, a plugin replied; cancelled, OpenCode cancelled the request before anyone answered, as it restarted or its session was deleted or moved; passed, a plugin let the call go unasked; unknown, nobody answered, or the reply is of a kind this drover does not know.")
    (drover-anvil--tool-routines
     :id "drover-routines" :read-only t
     :description "Return the routines of every host's agents over a period (seven days by default, 31 at most), the most costly first: OpenCode's automations (a prompt, a Code Mode program or a command, at times or on events) and drover's prompts that come back (recurring, on each event of a watch, or scheduled once, self_scheduled when the session scheduled it for itself).  Each with how often it runs (trigger), whether its runs wake a model (wakes_model), its status, when it ends (expires, ended), what it runs (text), the totals of the period (runs, woke, failed, skipped, quiet: runs that woke no model and changed nothing, cost paid and included, tokens, subagents_cost), and its runs: when, how each went, the session it woke, and the turn it started there (cost, tokens, steps, seconds, joined when it shared a turn already running, open while running, files_changed, tools, subagents and their cost, and its reply).  For reviews of how the user's routines spend.")
    (drover-anvil--tool-items-set
     :id "drover-session-items-set"
     :description "Keep the list of the items of a session, the caller's by default: actions, decisions, follow-ups, each with a title and a status (open, blocked, scheduled, done, decided), and optionally a link, a next step, a note, its Org heading's ID and the session working on it (its key or its link).  Drover keeps the list across compactions and restarts, and numbers each item.  A list holds as many items as you give it: give every item, and merge or drop none to make it shorter.  Give an item's id to update it; the items not given stay.  A link that cannot be what it says is refused, each such item named.  The list of a session of another host is kept there, which checks its links.  Returns the list as kept, every item of it; its table is cut past a number of characters, and table_left_out then tells how many items the table leaves out.  When the call gives the caller's list as a whole, adding an item or giving every item it holds, drover shows the user the list itself, as a table in the session's view, and the answer's show is true: write nothing of the list after the call.  The argument review is accepted and ignored.")
    (drover-anvil--tool-items
     :id "drover-session-items" :read-only t
     :description "Return the list of items drover keeps for a session, the caller's by default, of this host or another: each item's number, title, status (an item with an Org heading takes the heading's), link, next step, note, heading, its sessions (the one that took it first, then those serving its heading, ten at most: sessions_left_out then tells how many more), where it goes (goes: where the user said, or taken for an item another session took, session then naming that session), and the place of its heading.  Every item is returned, however many.  Also table, the list as the Markdown table drover shows the user, cut past a number of characters: table_left_out then tells how many items the table leaves out.")
    (drover-anvil--tool-draft-create
     :id "drover-draft-create"
     :description "Write a draft of a Slack message or an email, for the user to read, edit and approve: messages and the files they carry go through drafts alone, never sent or uploaded directly.  Drover numbers it (#1, #2, ...) and shows it to the user, who may edit it at any time: write nothing of its text in your reply.  Slack: give link (the permalink of the message to reply to in its thread, or the link of the channel, direct message or person), or channel and thread_ts.  Email: to, cc, bcc and subject, or reply_to (the Message-ID of the message to reply to all, in its thread).  files, paths of files of this host, go with it: Slack posts them in the message, under its text; an email attaches them.  The user sees each file named, with its size, and may remove one.  The user may change its text or where it goes, approves it in Emacs or on the phone, or by a prompt whose first line begins with send #3, or sends it, which tells you as a notice; send it yourself only once approved, by drover-draft-send.")
    (drover-anvil--tool-plan-create
     :id "drover-plan-create"
     :description "Plan a change of infrastructure with Terraform, for the user to approve: terraform apply and terraform destroy go through a plan the user approved alone, never run directly.  Drover runs terraform plan in directory, on this host or on another (host, over ssh), with arguments such as -target=nomad_job.dns, environment variables, and secrets read from pass by entry.  It keeps the saved plan, numbers it as a draft (#3) and shows it to the user whole, with what it destroys and the commands its provisioners run: write nothing of its text in your reply.  The user approves it in Emacs or on the phone, or by a prompt whose first line begins with apply #3, or applies it, which tells you as a notice; apply it yourself only once approved, by drover-draft-send, which applies that very plan.  Refused when nothing would change.  A plan never changes and is applied once: when it is stale, failed to apply, or the configuration changed since, make another; discard with drover-draft-discard one you replace.  To destroy, give -destroy.  Run terraform init, validate and a plan of your own to look at, as you like.")
    (drover-anvil--tool-draft-update
     :id "drover-draft-update"
     :description "Change a draft of the caller's session: its text, whole, where it goes, or its files, whole.  Drover shows it to the user again.  A draft the user approved, sent or discarded is locked; one the user is editing, or changed since you last read it, is refused, the refusal telling its text and files as they are: change those.")
    (drover-anvil--tool-draft-get
     :id "drover-draft-get" :read-only t
     :description "Return a draft of the caller's session as it stands, the user's edits included: its number, kind, status (draft, approved, sending, sent, failed, discarded), where it goes, text, files, who approved it, and once sent its link.  Of a plan of Terraform: where it is made and applied, its text, and once applied (sent) or failed, the result and the end of the log.")
    (drover-anvil--tool-draft-list
     :id "drover-draft-list" :read-only t
     :description "Return the drafts of the caller's session, oldest first, as they stand, the user's edits included.")
    (drover-anvil--tool-draft-send
     :id "drover-draft-send"
     :description "Send a draft of the caller's session that the user approved, as it stands now, the user's edits included, its files with it, and return its link (a Slack permalink, or an email's mu4e:msgid: link).  A draft the user has not approved is refused: the user approves it in Emacs or on the phone, or by a prompt whose first line begins with that, such as send #3 or send #3, and tell me once it went, or send or go ahead when one draft waits; a first line asking for a change or setting a condition, such as send #3, but shorter, approves nothing.  A file changed since it was attached stops it: tell the user, who removes it, or withdraws the approval for you to attach it again.  A plan made by drover-plan-create is applied: once, exactly as the user read it, approved by apply #3 rather than send #3.  The answer comes once Terraform ended, with the end of its log.")
    (drover-anvil--tool-draft-discard
     :id "drover-draft-discard"
     :description "Discard a draft of the caller's session that should not go, or a plan of Terraform that should not be applied.")
    (drover-anvil--tool-job
     :id "drover-job" :read-only t
     :description "Return the answer of a job another drover tool answered with, for clients that cannot wait for answers."))
  "The tools, as (HANDLER . PROPERTIES) for `anvil-server-register-tool'.")

(defun drover-anvil-tool-ids ()
  "Return the identifiers of the tools."
  (mapcar (lambda (spec) (plist-get (cdr spec) :id)) drover-anvil--tools))

(defun drover-anvil-disable ()
  "Remove the tools from Anvil's server."
  (interactive)
  (dolist (id (drover-anvil-tool-ids))
    (while (anvil-server-unregister-tool id drover-anvil-server-id))))

(defun drover-anvil-enable ()
  "Register the tools with Anvil's server, anew when they were already."
  (interactive)
  (require 'anvil-server)
  (drover-anvil-disable)
  (dolist (spec drover-anvil--tools)
    (apply #'anvil-server-register-tool (car spec)
           :server-id drover-anvil-server-id
           :intent '(agents sessions)
           :layer 'workflow
           (cdr spec))))

(provide 'drover-anvil)
;;; drover-anvil.el ends here
