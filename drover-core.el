;;; drover-core.el --- Sessions of every agent backend  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: internal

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

;; A backend is an agent front end, such as opencode.el, registered with
;; `drover-register-backend'.  It describes its sessions as
;; `drover-session' records and performs actions on them; drover keeps
;; no session state of its own beyond what the interface needs.  A
;; backend calls `drover-backend-changed' whenever its sessions change,
;; naming the session when it can, and drover runs `drover-changed-hook'
;; once the burst is over, telling which sessions changed
;; (`drover-changed-sessions').  Drover keeps the live sessions as
;; backends last reported them in an index (`drover-index'), so that a
;; change of one session costs that session alone.
;;
;; A session runs an engine, the agent program such as Claude Code,
;; which `drover-model' registers with its models and defaults; a
;; backend is the front end showing it.  Two backends may show one
;; conversation of an engine: drover lists it once.  A backend may list
;; the conversations an engine recorded instead (:recorded), which a
;; front end following one replaces, and which open by resuming them in
;; a front end (`drover-resume').
;;
;; Every session has one status.  `waiting' means a permission request
;; or question waits for the user; `failed' and `done' are turns that
;; ended while the user was not looking; `retrying' and `working' run;
;; `idle' needs nothing.  `drover-status-order' ranks them, and
;; `drover-sort' puts the most urgent first, the longest wait first
;; within a status.
;;
;; Views draw `drover-view-groups': the sessions as trees, filtered by
;; `drover-filter', grouped as `drover-group-by' says and sorted as
;; `drover-sort-by' says, by default ungrouped, the most recently
;; active first, a session running a turn placed by the start of its
;; turn rather than its every event (`drover-session-activity'), with
;; the subagents `drover-show-subagents' shows.  Those settings are
;; global, so every view shows the same sessions, and what drover points
;; the user to outside them follows them too (`drover-surfaced-sessions'):
;; the mode-line count and `drover-next' leave out what the filter
;; hides.  With
;; `drover-show-history', views also list the older sessions backends
;; keep, and with `drover-show-archived' the archived ones
;; (`drover-known-sessions').  Backends without an archive of their own
;; have their sessions archived by drover, which keeps them in a file
;; (`drover-archive-session').
;;
;; Commands act on the session at point, which every list of sessions
;; and every prompt buffer tells through
;; `drover-session-at-point-function'.  A prompt buffer, where the user
;; writes to an agent, also lists the prompt actions it implements in
;; `drover-prompt-actions'; `drover-prompt-target' finds the buffer a
;; prompt action applies to from wherever the user is.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'opencode-look)
(require 'drover-git)

(defconst drover-core-generation 54
  "The generation of drover-core, which grows as other files need more of it.
A file of drover loaded into an Emacs running an older drover-core, as
reloading drover's files does, loads drover-core anew first when its
generation is older than the one it needs, rather than fail on what that
one lacks.")

(defgroup drover nil
  "Manage the sessions of coding agents."
  :group 'tools
  :prefix "drover-")

(defun drover--adopt-option (old new)
  "Give NEW the value of OLD, an option drover had, when the user changed it.
OLD becomes an alias of NEW once this returns: a value it holds, set
before the alias was made, would be lost.  A value other than OLD's
standard one, or one set without a definition of OLD, is the user's,
and goes to NEW; OLD is then unbound."
  (when (and (boundp old) (not (eq (indirect-variable old) new)))
    (let ((standard (get old 'standard-value)))
      (unless (and standard
                   (equal (default-value old)
                          (ignore-errors (eval (car standard) t))))
        (set-default new (default-value old))))
    (makunbound old)))

(defcustom drover-status-order (copy-sequence opencode-session-statuses)
  "Session statuses, most urgent first.
By default, the order of `opencode-session-statuses', the statuses of
every display of sessions; this ranks them for drover's views."
  :type '(repeat symbol)
  :group 'drover)

(defcustom drover-attention-statuses '(waiting failed done)
  "Statuses of the sessions that need the user."
  :type '(repeat symbol)
  :group 'drover)

(defcustom drover-refresh-delay 0.1
  "Seconds of quiet after a backend change before `drover-changed-hook' runs."
  :type 'number
  :group 'drover)

(declare-function drover-remote-notice-give "drover-remote-notice" (session text callback))
(declare-function no-littering-expand-var-file-name "ext:no-littering" (file))
(declare-function drover-dispatch-keys "drover-keys" (command))

(defcustom drover-state-directory
  (if (fboundp 'no-littering-expand-var-file-name)
      (no-littering-expand-var-file-name "drover/")
    (locate-user-emacs-file "drover/"))
  "Directory where drover keeps what it remembers between Emacs sessions.
Such as the models live sessions offered (see `drover-remember-models').
It is \"drover/\" in `user-emacs-directory', or in no-littering's
\"var/\" directory when no-littering is loaded before drover."
  :type 'directory
  :group 'drover)

(defconst drover-active-statuses '(waiting retrying working)
  "Statuses of the sessions in the middle of a turn.
Such a session works, waits to retry, or waits for the user to answer
before it goes on.")

(defconst drover-subagent-modes '(all active none)
  "The values `drover-show-subagents' may take.
They come in the order `drover-toggle-subagents' cycles through them.")

(defcustom drover-show-subagents 'active
  "Which sessions of subagents session lists show, under their parent.
The value is one of `drover-subagent-modes':

 all     Every subagent.
 active  The subagents in the middle of a turn, those whose status is
         one of `drover-active-statuses': working, waiting to retry, or
         waiting for you.  A subagent whose turn ended, unseen or not,
         is hidden, and so is a quiet one, unless a subagent of its own
         is active.
 none    No subagent.

Whatever the value, a subagent matching `drover-filter' shows under its
parent when it explains why the parent is listed (see
`drover-view-trees').  A subagent whose parent is not listed, archived,
deleted or not loaded, shows as any subagent does, at the top of a tree
of its own, filter or not: it explains no parent.  A hidden
subagent never places its parent in a group; whether a parent has
active subagents, shown or not, its line tells.  Change it for every
view with `drover-toggle-subagents', =u in the menus' View group,
or with `drover-set-show-subagents'."
  :type '(choice (const :tag "All subagents" all)
                 (const :tag "Active subagents" active)
                 (const :tag "No subagent" none))
  :group 'drover)

;;;; Errors out of commands

;; Drover runs much of its code out of commands: from timers, process
;; sentinels and filters, and the hooks of Emacs and other packages.
;; Emacs reports an error there with its data printed whole, in the echo
;; area: an error carrying the index of thousands of sessions made a
;; message of two million characters, which every redisplay measured
;; again to size the echo area, for minutes.  Such code reports its
;; errors through `drover-with-reporting' instead: one short line, the
;; data printed briefly, and the same error at most once in
;; `drover-error-interval' seconds.

(defcustom drover-error-interval 60
  "Seconds during which an error drover reports out of a command is not repeated.
Code running from timers or hooks may fail again and again, as often as
it runs: the same error, out of the same code, is reported once in this
many seconds."
  :type 'number
  :group 'drover)

(defconst drover-error-length 200
  "Characters at most of the report of an error, after what it comes from.")

(defvar drover--errors-reported (make-hash-table :test #'equal)
  "When each error was last reported, a float time, by (CONTEXT . REPORT).")

(defun drover--brief (object depth)
  "Return OBJECT printed briefly, DEPTH levels of lists and vectors deep.
Strings are cut, records, hash tables and functions named by their type
alone, lists and vectors cut after a few elements: what an error carries
may be a structure holding thousands of sessions, or a whole transcript."
  (cond ((stringp object)
         (prin1-to-string (if (> (length object) 40)
                              (concat (substring-no-properties object 0 40) "…")
                            (substring-no-properties object))))
        ((recordp object) (format "#s(%s …)" (type-of object)))
        ((hash-table-p object) (format "#<hash-table %d>" (hash-table-count object)))
        ((or (byte-code-function-p object) (interpreted-function-p object)
             (subrp object) (bool-vector-p object) (char-table-p object))
         (format "#<%s>" (type-of object)))
        ((or (consp object) (vectorp object))
         (if (<= depth 0)
             (if (consp object) "(…)" "[…]")
           (let ((parts nil)
                 (count 0)
                 (tail (if (consp object) object (append (seq-take object 9) nil))))
             (while (and (consp tail) (< count 8))
               (push (drover--brief (car tail) (1- depth)) parts)
               (setq tail (cdr tail)
                     count (1+ count)))
             (cond ((or (consp tail) (and (vectorp object) (> (length object) 8)))
                    (push "…" parts))
                   (tail (push "." parts)
                         (push (drover--brief tail (1- depth)) parts)))
             (concat (if (consp object) "(" "[")
                     (string-join (nreverse parts) " ")
                     (if (consp object) ")" "]")))))
        (t (let ((print-length 8)
                 (print-level 2))
             (drover-bound-line (prin1-to-string object) 80)))))

(defun drover-error-message (err)
  "Return the message of ERR, an error as `condition-case' binds it, briefly.
As `error-message-string', but on one line of at most
`drover-error-length' characters, its data printed briefly (see
`drover--brief'): what an error carries may be of any size."
  (let* ((symbol (car-safe err))
         (data (cdr-safe err))
         (message (and (symbolp symbol) (get symbol 'error-message)))
         (text (cond
                ((and (memq symbol '(error user-error)) (stringp (car-safe data)))
                 (string-replace "\n" " " (or (drover-bound-line (car data) drover-error-length) "")))
                ;; As `error-message-string', a file error is told by its
                ;; data, its strings unquoted.
                ((and (symbolp symbol) (memq 'file-error (get symbol 'error-conditions))
                      (stringp (car-safe data)))
                 (mapconcat (lambda (object)
                              (if (stringp object)
                                  (or (drover-bound-line object 120) "")
                                (drover--brief object 2)))
                            (if (proper-list-p data) data (list data))
                            ": "))
                ;; Said so by `drover-quietly': nobody here to answer.
                ((eq symbol 'inhibited-interaction)
                 "it asked a question, which nobody is there to answer")
                (t
                 (concat (if (stringp message) message (format "%s" symbol))
                         (and data ": ")
                         (mapconcat (lambda (object) (drover--brief object 2))
                                    (if (proper-list-p data) data (list data))
                                    ", "))))))
    (or (drover-bound-line (string-replace "\n" " " text) drover-error-length) "")))

(defun drover-error-string (err)
  "Return ERR, an error as `condition-case' binds it, on one short line.
It names the error's symbol, then its message (see
`drover-error-message')."
  (drover-bound-line (format "%s: %s" (car-safe err) (drover-error-message err))
                     drover-error-length))

(defun drover-report-failure (context err &optional where)
  "Report ERR, signalled out of a command by the code CONTEXT names, briefly.
CONTEXT is a short string, such as \"list timer\"; WHERE, if any, tells
what it was at, such as a file.  The report is one line (see
`drover-error-string'), in the echo area and *Messages*; the same error
out of the same CONTEXT, wherever, is not reported again within
`drover-error-interval' seconds."
  (let ((report (drover-error-string err)))
    (when (drover--report-due-p (cons context report))
      (message "Drover %s: %s%s" context report
               (if where
                   ;; The end of a file name tells which file.
                   (let ((where (or (drover-bound-line where 1000) "")))
                     (concat " (" (if (> (length where) 120)
                                      (concat "…" (substring where -120))
                                    where)
                             ")"))
                 "")))))

(defun drover--report-due-p (key)
  "Return non-nil when what KEY stands for may be reported now, noting it.
Not when it was within `drover-error-interval' seconds."
  (let* ((now (float-time))
         (interval (or drover-error-interval 0))
         (last (gethash key drover--errors-reported)))
    (unless (and last (< (- now last) interval))
      (when (> (hash-table-count drover--errors-reported) 64)
        (let ((old nil))
          (maphash (lambda (key time) (when (>= (- now time) interval) (push key old)))
                   drover--errors-reported)
          (dolist (key old) (remhash key drover--errors-reported))))
      (puthash key now drover--errors-reported)
      t)))

(defmacro drover-with-reporting (context &rest body)
  "Run BODY, reporting an error it signals as `drover-report-failure' does.
CONTEXT, a string, tells what failed.  Return the value of BODY, or nil
when it signalled.  For code running out of commands, from timers,
processes and hooks, so that Emacs never prints an error's data whole;
with `debug-on-error', the debugger is entered first."
  (declare (indent 1) (debug t))
  (let ((err (make-symbol "err")))
    `(condition-case ,err
         (progn ,@body)
       ((debug error) (drover-report-failure ,context ,err) nil))))

(defun drover-run-hook-reporting (hook &rest arguments)
  "Run the functions of HOOK with ARGUMENTS, each reporting its own error.
One function failing stops neither the others nor the caller (see
`drover-with-reporting')."
  (run-hook-wrapped hook
                    (lambda (function)
                      (drover-with-reporting (if (symbolp function)
                                                 (symbol-name function)
                                               (format "%s" hook))
                        (apply function arguments))
                      nil)))

(defmacro drover-quietly (&rest body)
  "Run BODY showing no buffer and asking nothing, for a user not at this Emacs.
For what drover does for another host or an agent: buffers BODY shows
show in no window, and a question BODY asks signals
`inhibited-interaction' rather than wait for an answer nobody gives.
Nor is a dialog box used, which `inhibit-interaction' does not stop,
and which on Windows stops Emacs whole, timers and processes too, as
long as it shows."
  (declare (indent 0) (debug t))
  `(let ((display-buffer-overriding-action '(display-buffer-no-window (allow-no-window . t)))
         (inhibit-interaction t)
         (use-dialog-box nil))
     ,@body))

;;;; Text from outside

;; Titles, prompts, replies, descriptions and errors come from backends
;; and from files engines write, and may be of any length: a first
;; prompt pasting a log is a line of hundreds of kilobytes.  Drover
;; bounds them as it takes them in, a title to its first line, so that
;; nothing measures, draws or prints them whole: measuring a long line
;; in pixels costs as much as drawing it.

(defconst drover-line-limit 300
  "Characters at most of a line of text drover takes in, such as a title.")

(defconst drover-text-limit 4000
  "Characters at most of a text of several lines drover takes in, such as a reply.")

(defconst drover-text-lines 40
  "Lines at most of a text of several lines drover takes in.")

(defconst drover-reply-limit 20000
  "Characters at most of a session's last reply read whole.
What `drover-last-reply' tells of it, for what quotes the reply rather
than shows its first lines: a piece of a session quoted for another
host travels within the same bound (see
`drover-remote-handoff-piece-limit').")

(defconst drover-background-limit 20
  "Lines at most of the work a record tells its ended turn left running.
See `drover-session-background'.")

(defconst drover-question-body-limit 10000
  "Characters at most of the body of a question that drover takes in.
A body is the Markdown an agent gives a question with what the user
needs to answer it: several paragraphs, lists or a table.")

(defconst drover-question-body-lines 200
  "Lines at most of the body of a question that drover takes in.
See `drover-question-body-limit'.")

(defun drover--unbounded-line-p (string &optional limit)
  "Return non-nil when STRING is longer than LIMIT characters, or is not one line.
LIMIT defaults to `drover-line-limit'."
  (and (stringp string)
       (or (> (length string) (or limit drover-line-limit))
           (string-search "\n" string)
           (string-search "\r" string))))

(defun drover-bound-line (string &optional limit)
  "Return the first line of STRING that is not blank, trimmed, or nil.
It is cut to LIMIT characters, by default `drover-line-limit', ending
in an ellipsis when cut.  STRING is returned itself when it is such a
line already.  Text properties are kept.  Only what the result takes is
looked at, so that a line of megabytes costs no more than a short one."
  (cond
   ((not (stringp string)) nil)
   ((not (drover--unbounded-line-p string limit))
    (and (string-match-p "[^ \t\f\v]" string)
         (if (string-match-p "\\`[ \t\f\v]\\|[ \t\f\v]\\'" string) (string-trim string) string)))
   (t
    (let* ((limit (or limit drover-line-limit))
           (start (string-match "[^ \t\n\r\f\v]" string)))
      (when start
        (let* ((piece (substring string start (min (length string) (+ start limit 1))))
               (newline (string-match "[\n\r]" piece))
               (line (string-trim-right (if newline (substring piece 0 newline) piece))))
          (if (> (length line) limit)
              (concat (string-trim-right (substring line 0 limit)) "…")
            line)))))))

(defun drover--more-lines-p (string lines)
  "Return the position after the LINES first lines of STRING, if more follow."
  (let ((position 0)
        (count 0))
    (while (and position (< count lines))
      (setq position (string-search "\n" string position))
      (when position
        (setq position (1+ position)
              count (1+ count))))
    (and position (< position (length string)) position)))

(defun drover-bound-text (string &optional lines limit tail)
  "Return STRING cut to LINES lines and LIMIT characters, or nil.
LINES and LIMIT default to `drover-text-lines' and `drover-text-limit';
a text cut ends in an ellipsis, or with TAIL non-nil keeps its end and
begins with one.  STRING is returned itself when within both."
  (when (stringp string)
    (let* ((lines (or lines drover-text-lines))
           (limit (or limit drover-text-limit))
           (cut (> (length string) limit))
           (text (cond ((not cut) string)
                       (tail (substring string (- (length string) limit)))
                       (t (substring string 0 limit))))
           (end (if tail
                    (let ((reversed (reverse text)))
                      (when-let* ((end (drover--more-lines-p reversed lines)))
                        (- (length text) (1- end))))
                  (drover--more-lines-p text lines))))
      (when end
        (setq text (if tail (substring text end) (substring text 0 (1- end)))
              cut t))
      (cond ((not cut) text)
            (tail (concat "…" (string-trim-left text)))
            (t (concat (string-trim-right text) "…"))))))

(defun drover-bound-question-body (string)
  "Return STRING, the Markdown body of a question, bounded, as (BODY . WHOLE).
BODY is STRING trimmed, cut to `drover-question-body-lines' lines and
`drover-question-body-limit' characters, ending in an ellipsis when
cut; WHOLE is then the length of STRING, so that what shows it can say
how much was cut, and nil when BODY is STRING whole.  Nil when STRING
is not a string or is blank."
  (when (and (stringp string) (not (string-blank-p string)))
    (let ((body (drover-bound-text string drover-question-body-lines drover-question-body-limit)))
      (cons (string-trim body)
            ;; A body cut by its host already is cut to itself again.
            (and (not (string= body string)) (length string))))))

(defun drover-bound-lines (text &optional lines)
  "Return TEXT cut to LINES lines of at most `drover-line-limit' characters each.
LINES defaults to `drover-text-lines'.  For what Emacs shows in the
echo area or a tooltip, which it measures to size them."
  (when (stringp text)
    (let ((text (drover-bound-text text (or lines drover-text-lines)
                                   (* (or lines drover-text-lines) (1+ drover-line-limit)))))
      (if (drover--long-line-p text)
          (mapconcat (lambda (line)
                       (if (> (length line) drover-line-limit)
                           (concat (substring line 0 drover-line-limit) "…")
                         line))
                     (split-string text "\n")
                     "\n")
        text))))

(defun drover--long-line-p (text)
  "Return non-nil when a line of TEXT is longer than `drover-line-limit'.
Or holds a carriage return.  Nothing is allocated: tooltips are made by
the thousand."
  (or (string-search "\r" text)
      (let ((start 0)
            (long nil))
        (while (and start (not long))
          (let ((end (string-search "\n" text start)))
            (setq long (> (- (or end (length text)) start) drover-line-limit)
                  start (and end (1+ end)))))
        long)))

(defun drover-format-message (format-string &rest args)
  "Return FORMAT-STRING formatted with ARGS, as `format-message', bounded.
The message is cut to `drover-text-lines' lines and `drover-line-limit'
characters per line (see `drover-bound-lines'), for the echo area: what
a backend said may be of any length."
  (drover-bound-lines (apply #'format-message format-string args)))

(defun drover-message (format-string &rest args)
  "Show FORMAT-STRING formatted with ARGS in the echo area, bounded.
As `message', through `drover-format-message'."
  (message "%s" (apply #'drover-format-message format-string args)))

;;;; Work in slices

;; Never 0.  Waiting for input, Emacs runs the timers due, redisplays,
;; and runs those due again, as long as any ran, before it reads its
;; processes and sockets (`wait_reading_process_output').  A slice
;; scheduling the next at 0 is due at once: a reading so chained keeps
;; Emacs from reading for as long as it lasts, though its timers run.
;; Its peers then went unheard past their heartbeat's timeout, and its
;; server answered no client, as Core's Emacs did for a minute reading
;; a month of prompts.  A slice due a little later lets Emacs read.
(defconst drover-slice-delay 0.005
  "Seconds between two slices of a long work, from timers, more than 0.
So that Emacs reads its processes and sockets between them.")

;;;; Hosts

(defun drover--system-host ()
  "Return the name of this host as the system names it, short and downcased.
That is up to its first dot, as \"reaver\" of \"reaver.local\"."
  (let ((name (downcase (or (car (split-string (system-name) "\\." t)) ""))))
    (if (string-empty-p name) "localhost" name)))

(defcustom drover-host (drover--system-host)
  "The name of this host, as other hosts' drover know it.
A short name, such as \"reaver\", by default the system's name up to
its first dot, downcased.  Sessions of other hosts carry their host's
name (see `drover-session-host'), and links naming this host or one of
`drover-host-aliases' open sessions of this host (see `drover-links')."
  :type 'string
  :group 'drover)

(defcustom drover-host-aliases nil
  "Other names this host answers to in links, such as \"reaver.local\"."
  :type '(repeat string)
  :group 'drover)

(defcustom drover-host-labels nil
  "Display labels of hosts, an alist (NAME . LABEL).
NAME is a host's `drover-host', matched ignoring case, whether local
or remote.  LABEL is a nonempty string, such as \"Core\" for \"core\".
Without one, a peer's :label is used, else the host's name.
Labels affect display alone, never session identities or connections."
  :type '(alist :key-type (string :tag "Host")
                :value-type (string :tag "Label"))
  :group 'drover)

(defun drover-host-local-p (host)
  "Return non-nil when HOST, a name, names this host.
That is `drover-host' or one of `drover-host-aliases', ignoring case."
  (and (stringp host)
       (seq-some (lambda (name) (and (stringp name) (string-equal-ignore-case name host)))
                 (cons drover-host drover-host-aliases))
       t))

(defvar drover-hosts-function nil
  "Function of no argument returning the names of the other hosts, in order.
The remote layer (`drover-remote') sets it: groups of hosts come in
this order, after this host's.")

(defvar drover-host-label-function nil
  "Function of a host's name returning how views name it, or nil.
The remote layer (`drover-remote') sets it, to the label of each peer.
`drover-host-labels' takes precedence.")

(defvar drover-host-state-function nil
  "Function of a host's name telling how it stands when not connected, or nil.
It returns nil while the host is connected, else a line such as
\"reconnecting, attempt 3, last heard from 5m ago\".  The remote layer
\(`drover-remote') sets it.")

(defun drover-hosts ()
  "Return the names of the other hosts, in the order configured."
  (and drover-hosts-function
       (drover-with-reporting "hosts"
         (funcall drover-hosts-function))))

(defun drover-host-label (host &optional fallback)
  "Return how views name HOST, a name, or this host for nil.
This host's aliases use its canonical name's `drover-host-labels'
entry too.  FALLBACK, when non-nil, is a label already resolved by the
caller, used instead of `drover-host-label-function' when no entry
names HOST.  Peers use it for their :label or canonical name."
  (let* ((name (if (or (null host) (drover-host-local-p host)) drover-host host))
         (label (cdr (assoc-string name drover-host-labels t))))
    (or (and (stringp label) (not (string-empty-p label)) label)
        fallback
        (and drover-host-label-function
             (drover-with-reporting "host label"
               (funcall drover-host-label-function host)))
        name)))

(defun drover-host-state (host)
  "Return how HOST, a name, stands when it is not connected, a line, else nil.
Nil for this host, always connected."
  (and host drover-host-state-function
       (drover-bound-line (drover-with-reporting "host state"
                            (funcall drover-host-state-function host)))))

(defun drover-host-rank (host)
  "Return where the sessions of HOST, a name or nil for this one, go among hosts.
This host comes first, then the others in the order of `drover-hosts',
then those it does not name, by name."
  (if (null host)
      0
    (let ((position (seq-position (drover-hosts) host)))
      (if position (1+ position) (+ 1000 (length (drover-hosts)))))))

;;;; Layouts of long-lived structures

;; Drover keeps structures for as long as Emacs runs: the index of
;; sessions, what each list drew, the indexes of transcripts.  Loading
;; another version of drover into a running Emacs, as reloading its
;; files does, defines their types anew, but leaves the structures made
;; before, whose slots the new accessors read by position: one of fewer
;; slots signalled an error carrying it whole from a timer, again on
;; every change.  Each long-lived structure holds in its first slot,
;; `stamp', the layouts of the types it was made of (`drover-layout');
;; code finding a structure of other layouts drops it and makes it anew
;; (`drover-layout-current-p').

(defvar drover--layouts (make-hash-table :test #'eq)
  "The slots of drover's structures as defined last, as (SLOTS . STAMP), by type.
STAMP is a new object whenever the slots of the type change.")

(defvar drover--past-layouts (make-hash-table :test #'eq :weakness 'key)
  "The slots of drover's structures as defined before, by the STAMP they had.
Kept while a structure made then holds STAMP, so that it can be carried
over (see `drover-layout-carry').")

(defun drover-note-layout (&rest types)
  "Note the layouts of TYPES, drover's structures, as just defined.
Files call it after their definitions: a type whose slots differ from
those noted before, as after loading another version of drover, gets a
new stamp, so that structures made of it before are known as stale.
The slots it had are kept by its former stamp."
  (dolist (type types)
    (let ((slots (mapcar #'car (cl-struct-slot-info type)))
          (before (gethash type drover--layouts)))
      (unless (equal slots (car before))
        (when before
          (puthash (cdr before) (car before) drover--past-layouts))
        (puthash type (cons slots (list type)) drover--layouts)))))

(defun drover-layout (&rest types)
  "Return the layout of a structure made of TYPES, for its `stamp' slot.
TYPES are the structure's own type and those of the structures it
holds, each noted by `drover-note-layout'."
  (mapcar (lambda (type) (cons type (cdr (gethash type drover--layouts)))) types))

(defun drover-layout-matches-p (layout)
  "Return non-nil when LAYOUT, made by `drover-layout', is of the types now.
That is of the types as defined last."
  ;; A loop rather than `seq-every-p': views check thousands of
  ;; structures a drawing.
  (and layout
       (proper-list-p layout)
       (let ((matches t))
         (while (and matches layout)
           (let ((entry (car layout)))
             (setq matches (and (consp entry)
                                (eq (cdr entry) (cdr (gethash (car entry) drover--layouts))))
                   layout (cdr layout))))
         matches)))

(defun drover-layout-current-p (object type)
  "Return non-nil when OBJECT is a structure of TYPE of the layouts defined now.
The first slot of such a structure is `stamp', its value made by
`drover-layout'; one made before its types were defined anew, or of a
version of drover without the slot, is not current."
  (and (recordp object)
       (eq (type-of object) type)
       (drover-layout-matches-p (condition-case nil (aref object 1) (error nil)))))

(defun drover-stale-layout (what)
  "Tell that WHAT, made by another version of drover, is made anew.
WHAT is a short description, such as \"the index of sessions\"; the
message is shown at most once per `drover-error-interval' seconds for
one WHAT."
  (when (drover--report-due-p (cons 'layout what))
    (message "Drover: %s made by another version of drover, made anew" what)))

;; What drover keeps that it cannot make again, connections to other
;; hosts and their timers, notifications shown, is carried over rather
;; than dropped: read by the names of its slots, which keep their
;; meaning for as long as they keep their name.

(defun drover-layout-slots (layout type)
  "Return the slots of TYPE in LAYOUT, as `drover-layout' made it, or nil.
They are the names of its slots in the order its structures hold them,
`cl-tag-slot' first, now or as defined before (see
`drover--past-layouts'); nil when LAYOUT does not tell TYPE, or tells a
layout no longer known."
  (when-let* (((proper-list-p layout))
              (entry (assq type layout))
              (stamp (cdr-safe entry)))
    (let ((now (gethash type drover--layouts)))
      (if (eq stamp (cdr now))
          (car now)
        (gethash stamp drover--past-layouts)))))

(defun drover-layout-carry (object type layout new)
  "Return NEW holding the values of OBJECT's slots of the same names, or nil.
OBJECT is a structure of TYPE made in LAYOUT, as `drover-layout' made it
then, by this version of drover or another; NEW one of TYPE as defined
now, made anew.  The slots OBJECT lacks keep NEW's values, those NEW
lacks are dropped, and NEW keeps its stamp.  Nil when LAYOUT does not
tell TYPE's slots then (see `drover-layout-slots'), or OBJECT is not a
structure of them.  Structures OBJECT holds are not carried: their
holder carries them, from the same LAYOUT."
  (when-let* ((slots (drover-layout-slots layout type))
              ((recordp object))
              ((eq (type-of object) type))
              ((length= object (length slots))))
    (let ((now (car (gethash type drover--layouts)))
          (index 0))
      (dolist (slot slots)
        (unless (memq slot '(cl-tag-slot stamp))
          (when-let* ((position (seq-position now slot)))
            (aset new position (aref object index))))
        (setq index (1+ index))))
    new))

(defun drover-layout-carried (object type make)
  "Return OBJECT, a structure of TYPE with a stamp, as TYPE is defined now.
OBJECT itself when current; made by another version of drover, the
structure MAKE returns, called with no argument, holding OBJECT's values
\(see `drover-layout-carry'); nil when that version's layout is not known,
or OBJECT is nil.  A structure carried over shares what OBJECT held:
timers whose functions lead to OBJECT, its caller cancels and arms anew."
  (cond
   ((null object) nil)
   ((drover-layout-current-p object type) object)
   ((and (recordp object) (length> object 1))
    (drover-layout-carry object type (aref object 1) (funcall make)))))

;;;; Links

;; Emacs prints a value whole wherever nothing bounds it: an error's
;; data in a command, what `format' and `prin1-to-string' are given, a
;; value evaluated.  Its printer, without `print-circle', prints a
;; structure again from every path reaching it, so that structures many
;; of which lead back to what holds them all, such as a list's rows to
;; their group and sections, or the requests and timers of a peer to the
;; peer and all its sessions, print with the square of what that holds:
;; a profile formatted so ran to gigabytes.  They are held through
;; links, uninterned symbols whose values are what they lead to, which
;; print as their names: each structure prints once, from where it is
;; held.

(defsubst drover-link (object)
  "Return a link to OBJECT, which prints as a name alone, or nil for nil.
`drover-linked' returns OBJECT from it.  Each link is new, so that a
copy of a structure holding one may be linked elsewhere."
  (when object
    (let ((link (make-symbol "link")))
      (set link object)
      link)))

(defsubst drover-linked (link)
  "Return what LINK, made by `drover-link', leads to, or nil."
  (and link (symbol-value link)))

;;;; Sessions

(cl-defstruct (drover-session (:constructor drover-session-create)
                              (:copier nil))
  "One agent session, as its backend describes it."
  (backend nil :documentation "Symbol of the backend that owns the session.")
  (id nil :documentation "Identifier of the session within its backend.")
  (title nil :documentation "Title, or nil.")
  (directory nil :documentation "Working directory, or nil.")
  (project nil :documentation "Project name, or nil.")
  (branch nil :documentation "Git branch of the directory, or nil.")
  (parent nil :documentation "Identifier of the parent session of a subagent, or nil.")
  (status 'idle :documentation "One of `drover-status-order': the status of the session's turn.
Work the turn left running in the background is no turn: once the turn
ended, the session is done, failed or idle, as any turn, and the work
is BACKGROUND, whatever front end runs it.")
  (requests nil :documentation "Pending requests, oldest first.
Each is a plist with :kind, `permission' or `question', and :summary.
A request whose backend tells an identifier has it as :id, which tells
it apart from a later request of the same summary.
A permission whose front end knows the call that asks tells it too, as
`drover-request-call' makes it: :action, the tool's name, :input, its
arguments, an alist of names and values, and :resources, what it acts
on, strings.")
  (since nil :documentation "Time, as a float, at which STATUS began, or nil.")
  (updated nil :documentation "Time, as a float, of the last activity, or nil.")
  (created nil :documentation "Time, as a float, at which the session was created, or nil.")
  (agent nil :documentation "Agent name, or nil.")
  (model nil :documentation "Compact display name of the model, such as \"Opus 5.5\", or nil.
Lists show it in a column of its own, followed by EFFORT, and group,
sort and filter sessions by it, so it names the model alone: not its
provider, which PROVIDER tells, nor its effort.")
  (effort nil :documentation "Display name of the reasoning effort or variant the model runs, or nil.
Such as \"high\": the one chosen, or else the one the model runs by
default, when the backend knows it.")
  (effort-default nil :documentation "Non-nil when EFFORT is the model's default rather than a choice.
Lists dim a default effort, as the prompt dims what a new session
would inherit.")
  (provider nil :documentation "Compact display of the provider serving the model, or nil.
It may be an icon, such as a Nerd Font glyph; lists show it as it is,
in a column of its own, and fall back to PROVIDER-NAME without it.")
  (provider-name nil :documentation "Display name of the provider serving the model, or nil.
Such as \"GitHub Copilot\"; tooltips name the provider with it.")
  (context-tokens nil :documentation "Tokens the next request of the session sends again, or nil.
That is the size of its context, as of its last step.")
  (context-limit nil :documentation "Context size of the model, in tokens, or nil.
See `drover-session-context-fraction'.")
  (context-tier nil :documentation "The long-context price tier CONTEXT-TOKENS nears or passes, or nil.
It is (STATE SIZE LABEL): STATE is `near' or `over', SIZE the tokens
past which requests cost more, and LABEL how much more, such as \"2×\".")
  (detail nil :documentation "One line on the status, such as an error, or nil.")
  (engine nil :documentation "Symbol of the engine running the session, such as `claude-code', or nil.
Engines are the agent programs, registered with `drover-register-engine';
a backend is the front end showing the session.")
  (engine-id nil :documentation "The engine's own identifier of the conversation, or nil while unknown.
Two records of different backends with the same ENGINE and ENGINE-ID
are one session (see `drover-sessions').")
  (cache-expires nil :documentation "Time, as a float, at which the prompt cache expires, or nil.
The prompt cache is the provider's: until it expires, the next turn
reuses the conversation already sent.  Nil when unknown.")
  (cache-ttl nil :documentation "Lifetime of the prompt cache, in seconds, or nil.
It is the time from the last cache write to CACHE-EXPIRES.")
  (cache-tokens nil :documentation "Prompt tokens the prompt cache holds, or nil.")
  (cache-prompt-tokens nil :documentation "Prompt tokens of the last request, cached or not, or nil.
CACHE-TOKENS of them are in the prompt cache: the share a next turn
reads from the cache rather than sends anew.")
  (agent-display nil :documentation "The agent as lists show it, a string in its faces, or nil.
Such as the name the agent's catalog gives it, in the agent's colour.
Without it, lists show AGENT in a face of `opencode-agent-faces'.  AGENT
stays what views group, sort and filter by.")
  ;; New slots go last, so that code compiled against the record before
  ;; them keeps reading the others at their place.
  (context-estimated nil :documentation "Non-nil when CONTEXT-TOKENS is the service's estimate after a compaction.
The next step measures it.")
  (archived nil :documentation "Time, as a float, at which the session was archived, t when unknown, or nil.
Archived sessions show only while `drover-show-archived' is set; see
`drover-session-archived-p'.")
  (host nil :documentation "Name of the host owning the session, or nil for this one.
A session of another host is its owner's record as last received, its
backend a proxy of that host (see `drover-remote').")
  (origin nil :documentation "The owner's backend of a session of another host, a symbol, or nil.
Such as `opencode' or `claude-code-ide': it tells how the session opens.")
  (stale nil :documentation "When the owner of a session of another host was last heard from, or nil.
A float time, set while that host is not connected: the record is as it
was then, its status perhaps past.")
  (default-branch nil :documentation "The default branch of the repository of a session of another host, or nil.
As its owner read it: the file system of this host is never looked at
for a session of another (see `drover-session-default-branch-p').")
  (brief nil :documentation "One line on where the session stands, written by a model, or nil.
Such as \"Waiting for approval to push the fix\": lists show it as the
summary while it describes the session's last turn as it stands (see
`drover-brief-function'); a session of another host carries its
owner's.")
  (brief-recap nil :documentation "A recap of the session's last turn in a few lines, or nil.
Written with BRIEF, which an expanded session shows above its last turn.")
  (changes nil :documentation "What the session changed in all its turns, or nil while unknown or nothing.
A list (ADDITIONS DELETIONS FILES): the lines added and removed, each
nil when its engine does not count them, and how many files, as its
engine recorded them (see `drover-changes-function'); a session of
another host carries its owner's.")
  (brief-session nil :documentation "A few sentences on where the whole session stands, or nil.
Written with BRIEF: what the session set out to do, what is done and
what comes next, which its buffer shows above its input, so that the
last turn reads in its context (see `drover-brief-of-buffer').")
  (notify nil :documentation "Non-nil when the user chose to be notified of the session's conversation.
As kept for it (see `drover-notify-chosen-p'); a session of another
host carries its owner's choice.")
  (background nil :documentation "The work the session's ended turn left running, or nil.
A list of one line each, such as the title of a subagent or a shell
run in the background, oldest first: its agent goes on with it once it
reports back, in a turn of its own.  The session's turn ended, so its
status is not one of `drover-active-statuses'; waiting for its result
waits for that work too (see `drover-session-busy-p').")
  (background-work nil :documentation "Non-nil when the user chose that work left running keeps it working.
As kept for its conversation (see `drover-toggle-background-work'): its
ended turn with BACKGROUND then shows as working until that work ends;
a session of another host carries its owner's choice.")
  (turn nil :documentation "The status of its turn, when STATUS shows another, or nil.
A choice of what a session shows, as that its work left running keeps
it working, changes STATUS alone: this keeps what its turn tells, for
what waits for the turn (see `drover-session-turn-status'); a session
of another host carries its owner's.")
  (task-id nil :documentation "The Org ID of the task a session of another host serves, or nil.
As its owner tells it (see `drover-task-id-of'), which reads the
session's worktree and first prompt there: a session of this host's
leaves it nil, its task found here.")
  (unwatched nil :documentation "Non-nil when the user turned the watch of stalls off for its conversation.
Drover then neither wakes its stalled turns nor flags its commands run
past their timeouts (see `drover-stall-mode'); a session of another
host carries its owner's choice.")
  (overdue nil :documentation "The shell command the session runs past its timeout, a line, or nil.
Set while the session needs the user for it (see `drover-stall-mode'):
STATUS then shows `failed', the status of its turn kept in TURN; a
session of another host carries its owner's."))

(drover-note-layout 'drover-session)

(defconst drover--session-length (length (drover-session-create))
  "How many slots a record of `drover-session' has, its type's first.")

(defconst drover-brief-recap-lines 6
  "Lines at most of the recap written with a session's brief.
See `drover-session-brief-recap'.")

(defconst drover-brief-session-limit 1200
  "Characters at most of what is written with a brief on the whole session.
See `drover-session-brief-session'.")

(defvar drover-brief-function nil
  "Function giving a record of this host its brief, or nil.
Called with each record drover takes in from a backend of this host,
it returns the record itself, or a copy with the slots `brief' and
`brief-recap' set to describe its last turn, and `brief-session' the
whole session, as `drover-summary-mode' writes them.  It is called for
every record listed, thousands at once: it must cost a lookup, and
return the same copy for the same record and brief, so that records
compare alike.")

(defun drover--briefed (record)
  "Return RECORD as `drover-brief-function' gives it its brief.
RECORD itself without the function, for a session of another host,
whose brief its owner wrote, or when the function fails."
  (or (and drover-brief-function
           (drover-session-p record)
           (null (drover-session-host record))
           (drover-with-reporting "session brief"
             (let ((briefed (funcall drover-brief-function record)))
               (and (drover-session-p briefed) briefed))))
      record))

(defvar drover-changes-function nil
  "Function giving a record of this host what its session changed, or nil.
Called with each record drover takes in from a backend of this host, it
returns the record itself, or a copy with the slot `changes' set, as
`drover-changes' reads them from the session's engine.  It is called
for every record listed, thousands at once: it must cost a lookup, and
return the same copy for the same record and changes, so that records
compare alike.")

(defun drover--with-changes (record)
  "Return RECORD as `drover-changes-function' gives it what it changed.
RECORD itself without the function, for a session of another host,
whose changes its owner read, or when the function fails."
  (or (and drover-changes-function
           (drover-session-p record)
           (null (drover-session-host record))
           (drover-with-reporting "session changes"
             (let ((changed (funcall drover-changes-function record)))
               (and (drover-session-p changed) changed))))
      record))

(defvar drover-stall-function nil
  "Function giving a record of this host what the watch of stalls tells, or nil.
Called with each record drover takes in from a backend of this host,
after the user's other choices, it returns the record itself, or a copy
with the slots `unwatched' and `overdue' set, as `drover-stall-mode'
keeps them.  It is called for every record listed, thousands at once:
it must cost a lookup, and return the same copy for the same record and
state, so that records compare alike.")

(defun drover--with-stall (record)
  "Return RECORD as `drover-stall-function' gives it the watch of stalls.
RECORD itself without the function, for a session of another host,
whose owner watches it, or when the function fails."
  (or (and drover-stall-function
           (drover-session-p record)
           (null (drover-session-host record))
           (drover-with-reporting "stall watch"
             (let ((watched (funcall drover-stall-function record)))
               (and (drover-session-p watched) watched))))
      record))

(defvar drover-wrap-up-function nil
  "Function showing a record working while its session is wrapped up, or nil.
Called with each record drover takes in, those of other hosts too, after
all else that changes what a record tells, it returns the record itself,
or a copy whose status is `working', the status of its turn kept beside
\(see `drover-session-turn-status'), as `drover-wrap-up' keeps them.  It
is called for every record listed, thousands at once: it must cost a
lookup, and return the same copy for the same record and state, so that
records compare alike.")

(defun drover--with-wrap-up (record)
  "Return RECORD as `drover-wrap-up-function' shows it.
RECORD itself without the function, or when the function fails."
  (or (and drover-wrap-up-function
           (drover-session-p record)
           (drover-with-reporting "wrap-up shown"
             (let ((shown (funcall drover-wrap-up-function record)))
               (and (drover-session-p shown) shown))))
      record))

(defun drover--whole-record (record)
  "Return RECORD, or a copy of it with the slots it lacks, nil.
A record a backend made with an older drover, still running as this one
was loaded, lacks the slots that came after: their accessors would
signal reading past its end."
  (if (>= (length record) drover--session-length)
      record
    (let ((whole (make-record 'drover-session (1- drover--session-length) nil)))
      (dotimes (index (length record))
        (aset whole index (aref record index)))
      whole)))

(defun drover-copy-record (record)
  "Return a copy of RECORD, a record `cl-defstruct' made, sharing its slots.
Copy records with it, never with `copy-sequence': Emacs's native
compiler takes what `copy-sequence' returns for a sequence, which a
record is not, and may compile code setting a slot of the copy so that
it returns nil instead.  The type declared here tells it nothing."
  (declare (ftype (function (t) t)))
  (copy-sequence record))

(defun drover-model-short-name (name)
  "Return model NAME without the family prefix every model of it shares.
It is \"Opus 5.5\" for \"Claude Opus 5.5\", as opencode.el shows models
in its mode line, so that session lists name a model alike whatever
front end shows the session: drover takes every record's model in so
\(see `drover--bound-record'), and pickers name models so."
  (and name (replace-regexp-in-string "\\`Claude " "" name)))

(defun drover--bound-record (record)
  "Return RECORD, or a copy of it whose texts are bounded, as drover takes it in.
Its title and the other fields shown on a line are cut to their first
line and `drover-line-limit' characters (see `drover-bound-line'), its
detail and the summaries of its requests to `drover-text-lines' lines
and `drover-text-limit' characters, the work its ended turn left
running to `drover-background-limit' lines, its brief to a line, its recap to
`drover-brief-recap-lines' lines and what it tells of the whole session
to as many lines and `drover-brief-session-limit' characters.  RECORD
itself when within those, and of all the slots of a `drover-session'
now (see `drover--whole-record'), its model named short (see
`drover-model-short-name'), unless `drover-brief-function' gives
it a brief (see `drover--briefed'), `drover-changes-function' what it
changed (see `drover--with-changes'), the user chose otherwise of its
notifications (see `drover--with-notify') or of its work left running
\(see `drover--with-background-work'), the watch of stalls tells of it
\(see `drover--with-stall'), or it is being wrapped up (see
`drover--with-wrap-up')."
  (if (not (drover-session-p record))
      record
    (let* ((whole (drover--whole-record record))
           (copy (unless (eq whole record) whole)))
      (cl-macrolet ((line (slot)
                      `(let ((value (,slot whole)))
                         (when (drover--unbounded-line-p value)
                           (unless copy (setq copy (drover-copy-record whole)))
                           (setf (,slot copy) (drover-bound-line value))))))
        (line drover-session-title)
        (line drover-session-agent)
        (line drover-session-agent-display)
        (line drover-session-model)
        (line drover-session-effort)
        (line drover-session-provider)
        (line drover-session-provider-name)
        (line drover-session-project)
        (line drover-session-branch)
        (line drover-session-host)
        (line drover-session-default-branch)
        (line drover-session-brief)
        (line drover-session-task-id))
      ;; Named alike, whatever its backend.
      (let ((model (drover-session-model (or copy whole))))
        (when (and (stringp model) (string-prefix-p "Claude " model))
          (unless copy (setq copy (drover-copy-record whole)))
          (setf (drover-session-model copy) (drover-model-short-name model))))
      (let ((detail (drover-session-detail whole)))
        (when (and (stringp detail) (not (eq (drover-bound-text detail) detail)))
          (unless copy (setq copy (drover-copy-record whole)))
          (setf (drover-session-detail copy) (drover-bound-text detail))))
      (let ((recap (drover-session-brief-recap whole)))
        (when (and (stringp recap)
                   (not (eq (drover-bound-text recap drover-brief-recap-lines) recap)))
          (unless copy (setq copy (drover-copy-record whole)))
          (setf (drover-session-brief-recap copy) (drover-bound-text recap drover-brief-recap-lines))))
      (let ((story (drover-session-brief-session whole)))
        (when (and (stringp story)
                   (not (eq (drover-bound-text story drover-brief-recap-lines drover-brief-session-limit) story)))
          (unless copy (setq copy (drover-copy-record whole)))
          (setf (drover-session-brief-session copy)
                (drover-bound-text story drover-brief-recap-lines drover-brief-session-limit))))
      (let ((background (drover-session-background whole)))
        (when (and background
                   (or (not (proper-list-p background))
                       (length> background drover-background-limit)
                       (seq-some (lambda (line) (or (not (stringp line)) (drover--unbounded-line-p line)))
                                 background)))
          (unless copy (setq copy (drover-copy-record whole)))
          (setf (drover-session-background copy)
                (and (proper-list-p background)
                     (mapcar #'drover-bound-line
                             (seq-take (seq-filter #'stringp background) drover-background-limit))))))
      (let ((requests (drover-session-requests whole)))
        (when (seq-some (lambda (request)
                          (let ((summary (and (listp request) (plist-get request :summary))))
                            (and (stringp summary) (not (eq (drover-bound-text summary) summary)))))
                        requests)
          (unless copy (setq copy (drover-copy-record whole)))
          (setf (drover-session-requests copy)
                (mapcar (lambda (request)
                          (let ((summary (and (listp request) (plist-get request :summary))))
                            (if (stringp summary)
                                (plist-put (copy-sequence request) :summary (drover-bound-text summary))
                              request)))
                        requests))))
      (drover--with-wrap-up
       (drover--with-stall
        (drover--with-crash
         (drover--with-background-work
          (drover--with-notify (drover--with-changes (drover--briefed (or copy record)))))))))))

(defun drover-session-key (session)
  "Return the key of SESSION, unique across backends."
  (cons (drover-session-backend session) (drover-session-id session)))

(defun drover-session-engine-key (session)
  "Return (ENGINE . ENGINE-ID) of SESSION, or nil unless both are known.
It names the conversation across backends: two front ends may show the
same conversation of one engine.  A session of another host is a
conversation of that host, never merged with one of this host, though
a copy of it keeps its identifier: its key is (HOST ENGINE . ENGINE-ID)."
  (let ((engine (drover-session-engine session))
        (id (drover-session-engine-id session)))
    (and engine id
         (if-let* ((host (drover-session-host session)))
             (cons host (cons engine id))
           (cons engine id)))))

(defvar drover-session-task-function nil
  "Function of a session returning the task it serves, or nil.
`drover-task-mode' sets it.  A task is a plist: :id, the identifier of
its Org heading; :title, the heading's; :project, the project views
show the session in, in place of its backend's (see
`drover-session-view-project'), or nil; :face, the face of that
project, or nil.  Views call it as they draw, for every session they
show: it answers at once, from what it holds.")

(defun drover-session-task (session)
  "Return the task SESSION serves, a plist, or nil.
See `drover-session-task-function'.  A function failing is reported
once in a while, and the session has no task."
  (and drover-session-task-function
       (drover-with-reporting "session task"
         (funcall drover-session-task-function session))))

(defun drover-session-view-project (session)
  "Return the project views show SESSION in, or nil.
That is the project of the task it serves (see `drover-session-task'),
else the one its backend tells (`drover-session-project')."
  (or (plist-get (drover-session-task session) :project)
      (drover-session-project session)))

(defun drover-session-stale-p (session)
  "Return non-nil when SESSION is of a host not connected now.
Its record is as that host last told it; see `drover-session-stale'."
  (and (drover-session-stale session) t))

(defun drover-session-ended-subagent-p (session)
  "Return non-nil when SESSION is a subagent whose turn ended, done or failed.
Its reply, or its failure, went to its parent, whose turn goes on with
it, whatever front end runs it: it needs nothing of the user, and its
tree ranks as its parent's turn does.  A subagent shown failed for a
command it runs past its timeout did not end (see
`drover-session-overdue'): it needs the user."
  (and (drover-session-parent session)
       (memq (drover-session-status session) '(done failed))
       (not (drover-session-overdue session))
       t))

(defun drover-session-attention-p (session)
  "Return non-nil when SESSION needs the user.
A subagent whose turn ended does not (see
`drover-session-ended-subagent-p')."
  (and (memq (drover-session-status session) drover-attention-statuses)
       (not (drover-session-ended-subagent-p session))))

(defun drover-session-need-signature (session)
  "Return what tells how SESSION needs the user, a short string.
Its status, the kinds and summaries of its first requests, and the
command it runs past its timeout: a notification of it is told again
when this changes, and only then."
  (string-limit
   (string-join (cons (symbol-name (drover-session-status session))
                      (append
                       (mapcar (lambda (request)
                                 (format "%s:%s" (plist-get request :kind)
                                         (drover-bound-line (or (plist-get request :summary) "") 80)))
                               (seq-take (drover-session-requests session) 4))
                       (and (drover-session-overdue session)
                            (list (concat "overdue:" (drover-bound-line (drover-session-overdue session) 80))))))
                "|")
   400))

(defun drover-notify-told-p (session)
  "Return non-nil when SESSION, needing the user, is told on desktops and phones.
That is when the user chose to be notified of it (see
`drover-notify-p'), or when it needs the user for a command run past
its timeout (see `drover-session-overdue'), which the watch of stalls
tells whatever the choice."
  (or (and (drover-session-overdue session) t)
      (drover-notify-p session)))

(defun drover-own-session-p (session)
  "Return non-nil when SESSION is of a backend of this host's own.
Not of another host, nor of a proxy of one: this host tells of those
alone, to its peers, its phones and its desktop."
  (and (null (drover-session-host session))
       (not (drover-backend-property (drover-session-backend session) :remote))))

(defun drover-session-active-p (session)
  "Return non-nil when SESSION shows in the middle of a turn.
See `drover-active-statuses'.  What waits for its turn reads
`drover-session-turn-active-p': work an ended turn left running shows
as working when the user chose so."
  (memq (drover-session-status session) drover-active-statuses))

(defun drover-session-turn-active-p (session)
  "Return non-nil when the turn of SESSION has not ended, whatever it shows.
Its turn's status is one of `drover-active-statuses' (see
`drover-session-turn-status'): what waits for a turn to end, or acts on
a turn running, reads this."
  (memq (drover-session-turn-status session) drover-active-statuses))

(defun drover-retry-detail (attempt at message)
  "Return the line telling that a session waits to retry a failed request.
ATTEMPT is the number of the retry, AT when it goes, a float time, and
MESSAGE what failed, each nil when not known: \"retry 2 at 14:05: Rate
limited\".  Backends give it as their record's detail while retrying."
  (concat "retry"
          (and attempt (format " %d" attempt))
          (and at (concat " at " (format-time-string "%H:%M" at)))
          (and message (concat ": " message))))

(defun drover-background-detail (background)
  "Return the line telling that a session waits for BACKGROUND, or nil.
BACKGROUND is the work its ended turn left running, one line each (see
`drover-session-background'): backends give it as their record's detail
when nothing else tells more."
  (when background
    (format "Waiting for %s in the background: %s"
            (if (cdr background) (format "%d tasks" (length background)) "a task")
            (string-join background ", "))))

(defun drover-session-turn-status (session)
  "Return the status of the turn of SESSION, whatever its status shows.
Its status, unless a choice of what it shows made that another: work
its ended turn left running keeps it shown as working when the user
chose so (see `drover-toggle-background-work'), while its turn is done
or idle, which this tells (see `drover-session-turn').  What waits for
a turn reads this, never the status shown."
  (or (drover-session-turn session) (drover-session-status session)))

(defun drover-session-working-p (session)
  "Return non-nil while SESSION works, waits to retry, or holds prompts not taken.
Its agent is then at a turn the user need not answer: what is sent
waits for it, and what judges a turn waits for its end.  A session
waiting for the user is not: what waits for its turn's end decides of
that itself (see `drover-session-turn-open-p').  Its turn tells, not
the status shown (see `drover-session-turn-status'): work an ended turn
left running is no turn, though the user chose it shows as working."
  (or (memq (drover-session-turn-status session) '(working retrying))
      (> (drover-pending-prompts session) 0)))

(defun drover-session-turn-open-p (session)
  "Return non-nil until the turn of SESSION ended, the prompts it holds taken.
That is while its turn works, waits to retry or waits for the user (see
`drover-session-turn-status' and `drover-active-statuses'), or while it
holds prompts not taken yet: a prompt for after its turn goes once it
is closed."
  (or (memq (drover-session-turn-status session) drover-active-statuses)
      (> (drover-pending-prompts session) 0)))

(defun drover-session-busy-p (session)
  "Return non-nil while the result of SESSION is not in yet.
That is while it works or waits to retry, holds prompts not taken yet,
or while its ended turn left work running, whose report its agent goes
on with, in a turn of its own (see `drover-session-background').  A
session waiting for the user is not busy: it waits for the user."
  (or (drover-session-working-p session)
      (and (drover-session-background session) t)))

(defun drover-session-display-title (session)
  "Return the title of SESSION, or its identifier."
  (or (drover-session-title session) (drover-session-id session)))

(defun drover-session-summary (session)
  "Return one line on why SESSION has its status, or nil.
Its brief, written by a model, while it tells where the session stands
\(see `drover-session-brief'); else a waiting session shows its oldest
request, another its detail."
  (or (drover-session-brief session)
      (if-let* ((request (car (drover-session-requests session))))
          (concat (if (eq (plist-get request :kind) 'question) "asks: " "permit: ")
                  (plist-get request :summary))
        (drover-session-detail session))))

;;;; Harnesses

;; The harness of a session is what runs it for the user: the front end
;; showing it, OpenCode's service, a Claude Code terminal, a shell over
;; ACP, or the CLI that recorded a conversation drover lists.  It is the
;; backend, but for a session of another host, whose harness is its
;; owner's backend.

(defconst drover--former-harnesses
  '((opencode :name "OpenCode" :icon "\U000F0C8C"
              :description "OpenCode's service, through opencode.el")
    (claude-code-ide :name "Claude IDE" :icon "\U000F018D"
                     :description "Claude Code in a terminal, through claude-code-ide")
    (agent-shell :name "agent-shell" :icon "\U000F07B7"
                 :description "a shell of agent-shell, over ACP")
    (claude-code :name "Claude Code" :icon "\U000F0BC3"
                 :description "Claude Code's transcript, of a conversation no front end shows")
    (codex :name "Codex" :icon "\U000F1174"
           :description "Codex's rollout, of a conversation no front end shows"))
  "The standard value of `drover-harnesses' before the vendors' logos.")

;; Loaded over a drover of the former standard value, which `defcustom'
;; would keep, views take the new one.
(when (and (boundp 'drover-harnesses) (equal drover-harnesses drover--former-harnesses))
  (makunbound 'drover-harnesses))

(defcustom drover-harnesses
  '((opencode :name "OpenCode" :icon "\U000F0C8C" ; nf-md-application_brackets_outline
              :description "OpenCode's service, through opencode.el")
    (claude-code-ide :name "Claude IDE" :provider "anthropic"
                     :description "Claude Code in a terminal, through claude-code-ide")
    (agent-shell :name "agent-shell" :icon "\U000F07B7" ; nf-md-console_line
                 :description "a shell of agent-shell, over ACP")
    (claude-code :name "Claude Code" :provider "anthropic"
                 :description "Claude Code's transcript, of a conversation no front end shows")
    (codex :name "Codex" :provider "openai"
           :description "Codex's rollout, of a conversation no front end shows"))
  "How views show the harness of a session, by backend.
The harness is what runs the session for you: the front end showing
it, or the CLI that recorded a conversation drover lists from its
files (see `drover-session-harness').  Each entry is (BACKEND . PLIST):
:name names it, short; :icon is a compact display, such as a Nerd Font
icon, which lists show before the name, or alone where room is short;
:provider, without :icon, takes the icon `opencode-provider-icons'
gives a provider of that identifier, such as \"anthropic\", the
vendor's logo, so that a harness of a vendor's CLI shows the logo its
models do; :description, what tooltips tell of it.  A backend without
an icon is named by its label, after `drover-harness-default-icon'.
Nerd Font icons by default, Claude's logo for Claude Code, in a
terminal or as its transcripts, and OpenAI's for Codex."
  :type '(alist :key-type symbol
                :value-type (plist :options ((:name string) (:icon string) (:provider string)
                                             (:description string))))
  :group 'drover)

(defcustom drover-harness-default-icon "\U000F0614" ; nf-md-application_outline
  "Icon of a harness `drover-harnesses' gives none."
  :type 'string
  :group 'drover)

(defun drover-session-harness (session)
  "Return the harness of SESSION, a backend name.
That is its backend, but for a session of another host, whose harness
is its owner's backend (see `drover-session-origin'), the proxy of that
host standing for none."
  (or (drover-session-origin session) (drover-session-backend session)))

(defun drover-harness-name (harness)
  "Return the name of HARNESS, a backend name, as `drover-harnesses' gives it.
A harness without one is named by its backend's label, if registered,
else by its own name."
  (or (plist-get (alist-get harness drover-harnesses) :name)
      (drover-backend-property harness :label)
      (symbol-name harness)))

(defun drover-harness-icon (harness)
  "Return the icon of HARNESS, a backend name, without faces.
See `drover-harnesses': its :icon, else the icon of its :provider in
`opencode-provider-icons', else `drover-harness-default-icon'."
  (let ((entry (alist-get harness drover-harnesses)))
    (or (plist-get entry :icon)
        (when-let* ((provider (plist-get entry :provider)))
          (cdr (seq-find (lambda (icon) (string-match-p (car icon) provider)) opencode-provider-icons)))
        drover-harness-default-icon)))

(declare-function drover-engine-label "drover-model" (engine))

(defun drover-session-harness-description (session)
  "Return what runs SESSION, for tooltips and details.
Such as \"agent-shell: a shell of agent-shell, over ACP, running Codex\":
the name of its harness, its description, the engine of a harness
running several, and the host of a session of another."
  (let* ((harness (drover-session-harness session))
         (description (plist-get (alist-get harness drover-harnesses) :description))
         (engine (drover-session-engine session))
         (engine-name (and engine (if (fboundp 'drover-engine-label)
                                      (drover-engine-label engine)
                                    (symbol-name engine))))
         (host (drover-session-host session)))
    (concat (drover-harness-name harness)
            (and description (concat ": " description))
            (and engine-name
                 (not (string-search (downcase engine-name)
                                     (downcase (concat description " " (drover-harness-name harness)))))
                 (concat ", running " engine-name))
            (and host (concat ", on " (drover-host-label host))))))

(defun drover-session-cache-remaining (session &optional now)
  "Return the seconds left before the prompt cache of SESSION expires, or nil.
It is nil when the expiry is unknown or past at NOW, the current time
by default."
  (when-let* ((expires (drover-session-cache-expires session))
              ((numberp expires))
              (remaining (- expires (or now (float-time))))
              ((> remaining 0)))
    remaining))

(defun drover-session-cache-fraction (session &optional now)
  "Return the fraction of its lifetime the prompt cache of SESSION has left.
The value is in (0, 1] at NOW, the current time by default, or nil when
the cache is expired or its expiry or lifetime is unknown."
  (when-let* ((remaining (drover-session-cache-remaining session now))
              (ttl (drover-session-cache-ttl session))
              ((and (numberp ttl) (> ttl 0))))
    (min 1.0 (/ remaining (float ttl)))))

(defun drover-session-shown-cache-fraction (session &optional now)
  "Return what the prompt cache of SESSION shows of its lifetime left at NOW.
It is `drover-session-cache-fraction', but nil for a subagent: the user
sends to its parent, never to it, so its cache tells nothing they can
act on.  Lists draw a cache's bar from it, and `drover-attention-cache'
tells from it which sessions `drover-attention-order' visits first."
  (and (not (drover-session-parent session))
       (drover-session-cache-fraction session now)))

(defun drover-session-context-fraction (session)
  "Return how much of its model's context the context of SESSION fills.
The value is CONTEXT-TOKENS over CONTEXT-LIMIT, a float beyond 1 past
the limit, or nil when either is unknown."
  (let ((tokens (drover-session-context-tokens session))
        (limit (drover-session-context-limit session)))
    (and (numberp tokens) (numberp limit) (> limit 0)
         (/ tokens (float limit)))))

(defun drover-status-rank (status)
  "Return the rank of STATUS in `drover-status-order', lowest most urgent."
  ;; Sorting thousands of sessions ranks statuses tens of thousands of
  ;; times: `memq' rather than the generic `seq-position'.
  (let ((tail (memq status drover-status-order))
        (count (length drover-status-order)))
    (if tail (- count (length tail)) count)))

(defun drover--time (time)
  "Return TIME, or a time later than any for nil."
  (or time most-positive-fixnum))

;;;; Activity

;; A running session's last activity changes with every event of its
;; turn, many times a second: sorted by it, sessions running together
;; took the first place in turn.  Views sort a running session by when
;; its turn started instead, and every session by a time that moves
;; only once its activity moved further than a tolerance from it.

(defcustom drover-sort-activity-tolerance 60
  "Seconds a session's activity may move without moving the session in views.
Views ordering sessions by activity, the sort by last activity and the
order of urgency among sessions of one status, keep the time each
session sorts by while its activity stays within this many seconds of
it, and take the new time once it moves further: a session whose
activity moves a little, such as one going from done to idle, keeps its
place among sessions whose activity is close to it.  What changes then
is the session's own time, compared exactly with the others' times, so
that the order stays one order, the same for every view, drawn whole
or in place.  Nil or 0 sorts by the exact times.  See
`drover-session-activity'."
  :type '(choice (const :tag "Exact times" nil) (number :tag "Seconds"))
  :group 'drover)

(defun drover-session-running-p (session)
  "Return non-nil when SESSION runs a turn and does not wait for the user.
That is a status of `drover-active-statuses' that is not one of
`drover-attention-statuses': working, or waiting to retry."
  (and (drover-session-active-p session) (not (drover-session-attention-p session))))

(defun drover-session-last-activity (session)
  "Return the time of the last activity of SESSION, a float, or nil.
A session needing the user counts from when its status began, as it
has done nothing since; the others from their last activity.  Lists
show its age."
  (if (drover-session-attention-p session)
      (or (drover-session-since session) (drover-session-updated session))
    (or (drover-session-updated session) (drover-session-since session))))

(defvar drover--activity-times (make-hash-table :test #'equal)
  "The time each session of the index sorts by, by key.
The index notes it as it takes a record in (`drover--note-activity'),
and keeps it when made anew, so that every view sorts a session by the
same time, whether drawn whole or in place.")

(defun drover--activity-time (session)
  "Return the time the activity of SESSION places it at, or nil.
A running session is placed at the start of its turn, which its events
do not move; another at its last activity (see
`drover-session-last-activity')."
  (if (drover-session-running-p session)
      (or (drover-session-since session) (drover-session-updated session))
    (drover-session-last-activity session)))

(defun drover--tolerated-time (time kept)
  "Return KEPT while TIME is near it, else TIME.
Near is within `drover-sort-activity-tolerance' seconds."
  (if (and kept time
           (numberp drover-sort-activity-tolerance)
           (<= (abs (- time kept)) drover-sort-activity-tolerance))
      kept
    time))

(defun drover--sort-time (session)
  "Return the time SESSION sorts by, a float, or nil when unknown.
It is the time the index keeps for SESSION while the activity of
SESSION stays within `drover-sort-activity-tolerance' of it, else the
time of that activity (see `drover--activity-time')."
  (drover--tolerated-time (drover--activity-time session)
                          (gethash (drover-session-key session) drover--activity-times)))

(defun drover--note-activity (key record &optional times)
  "Note in TIMES the time RECORD, the record of session KEY, sorts by.
TIMES defaults to `drover--activity-times'.  RECORD nil forgets KEY."
  (let ((times (or times drover--activity-times))
        (time (and record (drover--sort-time record))))
    (if time (puthash key time times) (remhash key times))))

(defun drover-session-activity (session)
  "Return where the activity of SESSION places it, as (RUNNING . TIME).
RUNNING is non-nil when SESSION runs a turn (see
`drover-session-running-p'): its activity is now, whatever event came
last, so it is newer than any session not running.  TIME is when its
turn started for a running session, its last activity for another,
held while it moves within `drover-sort-activity-tolerance', or nil
when unknown."
  (cons (and (drover-session-running-p session) t) (drover--sort-time session)))

(defun drover--before-p (status-a since-a time-a status-b since-b time-b)
  "Return non-nil when a session or tree A comes before another, B.
STATUS-A, SINCE-A and TIME-A describe A: its status, the time it began
and the time A sorts by (see `drover-session-activity'); STATUS-B,
SINCE-B and TIME-B describe B.  The more urgent status comes first;
within a status needing the user, the longest wait; within another, the
latest activity, the newest turn among running ones."
  (let ((rank-a (drover-status-rank status-a))
        (rank-b (drover-status-rank status-b)))
    (cond
     ((/= rank-a rank-b) (< rank-a rank-b))
     ((memq status-a drover-attention-statuses)
      (< (drover--time since-a) (drover--time since-b)))
     (t (> (or time-a 0) (or time-b 0))))))

(defun drover-sort (sessions)
  "Return SESSIONS, most urgent first.
Within a status, sessions that need the user come longest wait first;
the others latest activity first, newest turn first for running ones,
see `drover-session-activity'."
  (mapcar #'car
          (sort (mapcar (lambda (session) (cons session (drover--sort-time session))) sessions)
                (lambda (a b)
                  (let ((session-a (car a))
                        (session-b (car b)))
                    (drover--before-p (drover-session-status session-a) (drover-session-since session-a) (cdr a)
                                      (drover-session-status session-b) (drover-session-since session-b) (cdr b)))))))

;;;; Trees

(cl-defstruct (drover-node (:constructor drover-node--create)
                           (:copier nil))
  "A session with the sessions of its subagents, nested."
  (session nil :documentation "The `drover-session' at the root of the tree.")
  (children nil :documentation "Trees of the session's subagents, most urgent first.")
  (status nil :documentation "The most urgent status in the tree.")
  (since nil :documentation "When the oldest wait of that status began, or nil.")
  (updated nil :documentation "The latest activity in the tree, or nil.")
  (activity nil :documentation "Where the activity of the tree places it, as (RUNNING . TIME), or nil.
RUNNING is non-nil when a session of the tree runs a turn: TIME is then
the earliest time its running sessions sort by, which the turns of
subagents starting under a running parent do not move; otherwise the
latest time a session of the tree sorts by.  See
`drover-session-activity'.  Nil when neither is known."))

(drover-note-layout 'drover-node)

(defun drover--node-before-p (a b)
  "Return non-nil when tree A comes before tree B."
  (drover--before-p (drover-node-status a) (drover-node-since a) (cdr (drover-node-activity a))
                    (drover-node-status b) (drover-node-since b) (cdr (drover-node-activity b))))

(defun drover--activity-join (a b)
  "Return where activities A and B place a tree holding both, as (RUNNING . TIME).
Each is a value of `drover-session-activity', or nil when unknown."
  (cond ((or (null a) (and (not (car a)) (null (cdr a)) b)) b)
        ((or (null b) (and (not (car b)) (null (cdr b)))) a)
        ((not (eq (car a) (car b))) (if (car a) a b))
        ((null (cdr a)) b)
        ((null (cdr b)) a)
        ((car a) (if (<= (cdr a) (cdr b)) a b))
        (t (if (>= (cdr a) (cdr b)) a b))))

(defun drover--node (session children)
  "Return the tree of SESSION with CHILDREN, trees of its subagents.
A subagent whose turn ended ranks its tree as idle: it needs nothing of
the user (see `drover-session-ended-subagent-p')."
  (let* ((children (sort children #'drover--node-before-p))
         (ended (drover-session-ended-subagent-p session))
         (status (if ended 'idle (drover-session-status session)))
         (since (unless ended (drover-session-since session)))
         (updated (drover-session-updated session))
         (activity (drover-session-activity session)))
    (dolist (child children)
      (let ((rank (drover-status-rank (drover-node-status child))))
        (cond ((< rank (drover-status-rank status))
               (setq status (drover-node-status child)
                     since (drover-node-since child)))
              ((and (= rank (drover-status-rank status)) (drover-node-since child))
               (setq since (min (drover--time since) (drover-node-since child))))))
      (when (drover-node-updated child)
        (setq updated (max (or updated 0) (drover-node-updated child))))
      (setq activity (drover--activity-join activity (drover-node-activity child))))
    (drover-node--create :session session :children children :status status
                         :since (unless (eql since most-positive-fixnum) since)
                         :updated updated
                         :activity (and (or (car activity) (cdr activity)) activity))))

(defun drover--parent-key (session by-key by-engine)
  "Return the key of the parent of SESSION among the sessions listed, or nil.
BY-KEY maps the keys of the sessions listed to them, BY-ENGINE their
engine keys.  A parent another backend shows, its own record merged
away (see `drover-sessions'), is found through the engine of SESSION,
when SESSION's backend names sessions by their engine identifiers, as
the OpenCode backend does; otherwise the parent is that of SESSION's
backend, listed or not."
  (when-let* ((parent (drover-session-parent session)))
    (let ((own (cons (drover-session-backend session) parent)))
      (if (gethash own by-key)
          own
        (let ((shown (and (drover-session-engine session)
                          (gethash (cons (drover-session-engine session) parent) by-engine))))
          (if shown (drover-session-key shown) own))))))

(defun drover-tree (sessions)
  "Return SESSIONS as trees, each subagent under its parent, most urgent first.
A tree ranks by the most urgent status within it, so a parent whose
subagent waits for the user comes with the sessions that need the user.
A subagent whose parent is not among SESSIONS is a tree of its own,
which views show as they show any subagent (see `drover-tree-visible').
Trees and siblings that rank alike keep the order of SESSIONS."
  (let* ((size (length sessions))
         (by-key (make-hash-table :test #'equal :size size))
         (by-engine (make-hash-table :test #'equal :size size))
         (children (make-hash-table :test #'equal))
         (roots nil))
    (dolist (session sessions)
      (puthash (drover-session-key session) session by-key)
      (when-let* ((engine-key (drover-session-engine-key session)))
        (puthash engine-key session by-engine)))
    (dolist (session sessions)
      (let ((parent (drover--parent-key session by-key by-engine)))
        (if (and parent (gethash parent by-key)
                 (not (equal parent (drover-session-key session))))
            (push session (gethash parent children))
          (push session roots))))
    (setq roots (nreverse roots))
    (let ((visiting (make-hash-table :test #'equal :size size))
          (nodes nil))
      (cl-labels ((build (session)
                    (let ((key (drover-session-key session)))
                      ;; A cycle of parents would otherwise recurse forever.
                      (puthash key t visiting)
                      (drover--node session
                                    (delq nil (mapcar (lambda (child)
                                                        (unless (gethash (drover-session-key child) visiting)
                                                          (build child)))
                                                      (reverse (gethash key children))))))))
        (setq nodes (mapcar #'build roots))
        ;; Sessions whose parents form a cycle reach no root: each cycle
        ;; becomes a tree of its own rather than disappearing.
        (dolist (session sessions)
          (unless (gethash (drover-session-key session) visiting)
            (setq nodes (append nodes (list (build session))))))
        (sort nodes #'drover--node-before-p)))))

(defun drover-tree-sessions (nodes)
  "Return the sessions of the trees NODES, each before its subagents."
  (mapcan (lambda (node)
            (cons (drover-node-session node) (drover-tree-sessions (drover-node-children node))))
          nodes))

(defun drover-tree-active-p (node)
  "Return non-nil when a session of tree NODE is in the middle of a turn.
See `drover-session-active-p'."
  (or (drover-session-active-p (drover-node-session node))
      (seq-some #'drover-tree-active-p (drover-node-children node))))

(defun drover--subagent-shown-p (node)
  "Return non-nil when subagent tree NODE shows.
It does as `drover-show-subagents' says."
  (pcase drover-show-subagents
    ('all t)
    ('none nil)
    (_ (drover-tree-active-p node))))

(defun drover-tree-visible (nodes &optional shown)
  "Return trees NODES without the subtrees of subagents to hide.
A subagent tree is kept as `drover-show-subagents' says: always, when a
session in it is in the middle of a turn, or never; or when SHOWN, a
function of a tree, returns non-nil for it.  A subagent whose parent is
not among the sessions, at the top of a tree of its own (see
`drover-tree'), is no exception: its parent archived, deleted or not
loaded, it is a subagent still.  SHOWN keeps such a tree too, which
views ask only to place sessions (see `drover--view-positions'): a
filter's matches keep none (see `drover--filter-trees').  Each tree
ranks by what remains
visible, so a hidden subagent never places its parent in a group its
own status does not explain.  NODES are ranked, as `drover-tree'
returns them."
  (if (and (eq drover-show-subagents 'all) (not shown))
      ;; Every subagent shows: the trees as they are, ranked alike.
      nodes
    ;; A tree keeping every subagent is the tree itself: trees are
    ;; never changed once made, and thousands are drawn at once.
    (cl-labels ((kept-p (node)
                  (or (drover--subagent-shown-p node)
                      (and shown (funcall shown node))))
                (visible (nodes)
                  (sort (mapcar (lambda (node)
                                  (let* ((children (drover-node-children node))
                                         (kept (and children
                                                    (visible (cl-remove-if-not #'kept-p children)))))
                                    (if (drover--same-nodes-p kept children)
                                        node
                                      (drover--node (drover-node-session node) kept))))
                                nodes)
                        #'drover--node-before-p)))
      (visible (cl-remove-if-not (lambda (node)
                                   (or (null (drover-session-parent (drover-node-session node)))
                                       (kept-p node)))
                                 nodes)))))

(defun drover--same-nodes-p (a b)
  "Return non-nil when the lists of trees A and B hold the same trees, in order."
  (while (and a b (eq (car a) (car b)))
    (setq a (cdr a)
          b (cdr b)))
  (and (null a) (null b)))

(defun drover-tree-hidden-count (nodes)
  "Return how many subagent sessions of trees NODES are hidden.
They are those `drover-tree-visible' leaves out."
  (- (length (drover-tree-sessions nodes))
     (length (drover-tree-sessions (drover-tree-visible nodes)))))

(defun drover-tree-active-subagents (nodes)
  "Return the active subagents under each session of trees NODES.
The value is a hash table mapping the key of each session with
subagents in the middle of a turn (see `drover-session-active-p'), at
any depth below it, to those subagents, most urgent first.  Pass the
whole trees, as `drover-tree' returns them, for a session to tell its
active subagents whether or not they are shown."
  (let ((table (make-hash-table :test #'equal)))
    (cl-labels ((walk (node)
                  ;; The active sessions of the tree, NODE's own included.
                  (let* ((session (drover-node-session node))
                         (below (mapcan #'walk (drover-node-children node))))
                    (when below
                      (puthash (drover-session-key session) (drover-sort below) table))
                    (if (drover-session-active-p session) (cons session below) below))))
      (mapc #'walk nodes))
    table))

(defun drover-group-trees-by-status (nodes)
  "Return trees NODES grouped as an alist (STATUS . NODES).
A tree goes in the group of its most urgent status; statuses come in
`drover-status-order', and empty groups are left out.  Statuses missing
from `drover-status-order' come last, in the order they first appear,
so that no tree goes unlisted.  A tree whose root session is archived
goes in the group `archived', after every other (see
`drover-show-archived')."
  (let (groups)
    (dolist (node nodes)
      (let* ((status (if (drover-session-archived (drover-node-session node))
                         'archived
                       (drover-node-status node)))
             (group (assq status groups)))
        (if group
            (setcdr group (cons node (cdr group)))
          (push (list status node) groups))))
    (setq groups (mapcar (lambda (group) (cons (car group) (nreverse (cdr group))))
                         (nreverse groups)))
    (append (delq nil (mapcar (lambda (status) (assq status groups)) drover-status-order))
            (seq-remove (lambda (group) (memq (car group) (cons 'archived drover-status-order)))
                        groups)
            (and (assq 'archived groups) (list (assq 'archived groups))))))

(defun drover--group-trees-by (nodes key)
  "Return trees NODES grouped as an alist (VALUE . NODES).
VALUE is what KEY, a function of a tree, returns for the trees of the
group.  Groups come in the order their first tree has in NODES."
  (let (groups)
    (dolist (node nodes)
      (let* ((value (funcall key node))
             (group (assoc value groups)))
        (if group
            (setcdr group (cons node (cdr group)))
          (push (list value node) groups))))
    (mapcar (lambda (group) (cons (car group) (nreverse (cdr group))))
            (nreverse groups))))

(defun drover-group-trees-by-project (nodes)
  "Return trees NODES grouped as an alist (PROJECT . NODES).
A tree goes with the project of its root session, as views show it
\(see `drover-session-view-project'); PROJECT is nil for sessions
without one.  A project comes before another when its most urgent tree
does."
  (drover--group-trees-by nodes (lambda (node) (drover-session-view-project (drover-node-session node)))))

(defun drover-group-trees-by-task (nodes)
  "Return trees NODES grouped as an alist (TASK . NODES).
A tree goes with the task its root session serves (see
`drover-session-task'), TASK being (ID . TITLE), nil for sessions
serving none.  A task comes before another when its most urgent tree
does."
  (drover--group-trees-by nodes (lambda (node)
                                  (when-let* ((task (drover-session-task (drover-node-session node))))
                                    (cons (plist-get task :id) (plist-get task :title))))))

(defun drover--start-of-day (&optional time)
  "Return the float time at which the day of TIME began, today by default."
  (pcase-let ((`(,_ ,_ ,_ ,day ,month ,year) (decode-time time)))
    ;; Midnight may fall on the other side of a daylight saving change.
    (float-time (encode-time (list 0 0 0 day month year nil -1 nil)))))

(defconst drover-activity-buckets '(today yesterday week older nil)
  "Buckets of last activity, newest first; nil holds unknown activity.")

(defun drover-activity-bucket (time &optional now)
  "Return the bucket of `drover-activity-buckets' TIME, a float time, falls in.
It is `today' or `yesterday' for those days of NOW, the current time
by default; `week' for the five days before yesterday, completing a
week; `older' before; nil when TIME is nil."
  (when time
    (let ((today (drover--start-of-day now)))
      (cond ((>= time today) 'today)
            ((>= time (drover--start-of-day (- today 1))) 'yesterday)
            ;; Six days back from the start of today: a week with today.
            ((>= time (drover--start-of-day (- today (* 5.5 86400)))) 'week)
            (t 'older)))))

(defun drover-tree-activity-bucket (node &optional now)
  "Return the bucket of `drover-activity-buckets' tree NODE falls in at NOW.
A tree running a turn is active today, whenever its turn started; another
falls where the time it sorts by does (see `drover-node-activity'), so
that groups of last activity follow the order of that sort."
  (let ((activity (drover-node-activity node)))
    (if (car activity)
        'today
      (drover-activity-bucket (cdr activity) now))))

(defconst drover-groupings '(status project task branch agent model provider harness host updated nil)
  "The values `drover-group-by' may take.")

(defun drover-group-trees (nodes grouping &optional now)
  "Return trees NODES grouped by GROUPING, as an alist (VALUE . NODES).
GROUPING is one of `drover-groupings':

 status   VALUE is the most urgent status of the tree, or `archived'
          for a tree whose root is archived, in the order of
          `drover-group-trees-by-status'.
 project  VALUE is the project of the root session as views show
          it (see `drover-session-view-project'), or nil; a group
          comes before another when its most urgent tree does.
 task     VALUE is the task of the root session, (ID . TITLE), or
          nil (see `drover-session-task'), likewise.
 branch, agent, model
          VALUE is that of the root session, or nil, likewise.
 provider VALUE is the provider name of the root session (see
          `drover-session-provider-name'), or nil, likewise.
 harness  VALUE is the harness of the root session (see
          `drover-session-harness'), likewise.
 host     VALUE is the host of the root session, nil for this host,
          whose group comes first, then the other hosts in the order
          of `drover-hosts' (see `drover-host-rank').
 updated  VALUE is the bucket of the tree's last activity at NOW (see
          `drover-tree-activity-bucket'), newest first.
 nil      One group, of VALUE nil, holding every tree; none without
          trees.

Within a group, trees keep their order in NODES."
  (pcase grouping
    ('status (drover-group-trees-by-status nodes))
    ('project (drover-group-trees-by-project nodes))
    ('task (drover-group-trees-by-task nodes))
    ((or 'branch 'agent 'model 'provider 'harness)
     (let ((field (pcase grouping
                    ('branch #'drover-session-branch)
                    ('agent #'drover-session-agent)
                    ('model #'drover-session-model)
                    ('harness #'drover-session-harness)
                    (_ #'drover-session-provider-name))))
       (drover--group-trees-by nodes (lambda (node) (funcall field (drover-node-session node))))))
    ('host
     (sort (drover--group-trees-by nodes (lambda (node) (drover-session-host (drover-node-session node))))
           :key (lambda (group) (drover-host-rank (car group)))))
    ('updated
     (let ((groups (drover--group-trees-by
                    nodes (lambda (node) (drover-tree-activity-bucket node now)))))
       (delq nil (mapcar (lambda (bucket) (assq bucket groups)) drover-activity-buckets))))
    ('nil (and nodes (list (cons nil nodes))))
    (_ (error "Unknown grouping %S" grouping))))

;;;; Sorting trees

(defconst drover-sort-fields '(urgency title project branch agent model provider harness updated created)
  "The values `drover-sort-by' may take.")

(defcustom drover-sort-by 'updated
  "What session views sort sessions by, within each group.
The value is one of `drover-sort-fields': `urgency', the most urgent
first; `title', `project', `branch', `agent', `model', `provider',
the provider's name, or `harness', the harness's name (see
`drover-harness-name'), in alphabetical order; `updated', the last
activity, or `created', the time of creation, oldest first.
`drover-sort-descending' reverses the order.  Subagents stay under
their parent whatever the order.

By last activity, a session running a turn is active now, whatever
event of its turn came last: running sessions come after the others,
among themselves in the order their turns started, so that the events
of a turn do not move its session.  The others come in the order of
their last activity, a session moving only once its activity moved
further than `drover-sort-activity-tolerance' from where it was placed
\(see `drover-session-activity').  Newest first, the default, lists the
running sessions first, the turn started last on top, then the others,
the most recently active first."
  :type '(choice (const :tag "Urgency" urgency)
                 (const :tag "Title" title)
                 (const :tag "Project" project)
                 (const :tag "Branch" branch)
                 (const :tag "Agent" agent)
                 (const :tag "Model" model)
                 (const :tag "Provider" provider)
                 (const :tag "Harness" harness)
                 (const :tag "Last activity" updated)
                 (const :tag "Creation" created))
  :group 'drover)

(defcustom drover-sort-descending t
  "Whether session views sort sessions in descending order of `drover-sort-by'."
  :type 'boolean
  :group 'drover)

(defun drover--sort-key (field node index)
  "Return the value tree NODE sorts by on FIELD, or nil when it has none.
INDEX is the position of NODE in the order of urgency.  Strings are
compared ignoring case; times are those of the root session, but for
`updated', where the activity of the tree places it (see
`drover-node-activity')."
  (let ((session (drover-node-session node)))
    (pcase field
      ('urgency index)
      ('updated (drover-node-activity node))
      ('created (drover-session-created session))
      (_ (when-let* ((value (pcase field
                              ('title (drover-session-display-title session))
                              ('project (drover-session-view-project session))
                              ('branch (drover-session-branch session))
                              ('agent (drover-session-agent session))
                              ('model (drover-session-model session))
                              ('provider (drover-session-provider-name session))
                              ('harness (drover-harness-name (drover-session-harness session)))
                              (_ (error "Unknown sort field %S" field))))
                     (text (format "%s" value))
                     ((not (string-empty-p text))))
           (downcase text))))))

(defun drover--sort-key-less-p (a b descending)
  "Return non-nil when sort key A comes before B, DESCENDING or not.
Keys are numbers, strings, activities (RUNNING . TIME) or nil; nil
comes last either way.  An activity running comes after one that does
not, and before it DESCENDING; activities alike compare their times,
an unknown time last either way."
  (cond ((null b) (and a t))
        ((null a) nil)
        ((consp a)
         (if (eq (not (car a)) (not (car b)))
             (drover--sort-key-less-p (cdr a) (cdr b) descending)
           (if descending (and (car a) t) (and (car b) t))))
        (descending (if (numberp a) (> a b) (string< b a)))
        (t (if (numberp a) (< a b) (string< a b)))))

(defun drover-sort-trees (nodes &optional field descending)
  "Return trees NODES sorted by FIELD, DESCENDING when non-nil.
FIELD is one of `drover-sort-fields'; it defaults to `drover-sort-by',
and DESCENDING to `drover-sort-descending' when FIELD is nil too.
NODES must come most urgent first, as `drover-tree' returns them.  A
subagent never leaves its parent: the roots are sorted, then the
subagents of each session among themselves.  Sessions without a value
for FIELD come last, and ties keep the order of urgency."
  (let ((descending (if field descending drover-sort-descending))
        (field (or field drover-sort-by)))
    (if (and (eq field 'urgency) (not descending))
        nodes
      ;; A tree whose subagents keep their order is the tree itself:
      ;; trees are never changed once made, and thousands are sorted at
      ;; once.  NODES, in the same order, are returned themselves.
      (cl-labels ((arrange (nodes)
                    (let ((keyed nil)
                          (index 0))
                      (dolist (node nodes)
                        (let* ((children (drover-node-children node))
                               (sorted (and children (arrange children)))
                               (node (if (eq sorted children)
                                         node
                                       (drover-node--create
                                        :session (drover-node-session node)
                                        :children sorted
                                        :status (drover-node-status node)
                                        :since (drover-node-since node)
                                        :updated (drover-node-updated node)
                                        :activity (drover-node-activity node)))))
                          (push (cons (drover--sort-key field node index) node) keyed)
                          (setq index (1+ index))))
                      ;; `sort' is stable: ties keep the order of urgency.
                      (let ((sorted (mapcar #'cdr (sort (nreverse keyed)
                                                        (lambda (a b)
                                                          (drover--sort-key-less-p (car a) (car b)
                                                                                   descending))))))
                        (if (drover--same-nodes-p sorted nodes) nodes sorted)))))
        (copy-sequence (arrange nodes))))))

;;;; Backends

(defvar drover--backends nil
  "Registered backends, as an alist (NAME . PROPERTIES).")

(defvar drover--started nil
  "Names of the backends whose :start function ran.")

(defvar drover--running nil
  "Non-nil once `drover-start' ran; later backends start as they register.")

(defvar drover--history nil
  "Older sessions of the backends, as an alist (BACKEND . SESSIONS).
Filled by `drover-history-fetch' while they are wanted (see
`drover-fetch-wanted-p').")

(defvar drover--archived nil
  "Archived sessions of the backends, as an alist (BACKEND . SESSIONS).
Filled by `drover-archived-fetch' while they are wanted (see
`drover-fetch-wanted-p'), from the backends' :archived.")

(defvar drover--fetched-serial 0
  "A number that grows whenever the older or archived sessions fetched change.")

(defun drover-fetched-serial ()
  "Return a number that grows as the older and archived sessions fetched change.
What keeps sessions taken from `drover-known-sessions' compares it with
the one it saw to learn that they changed, which `drover-changed-hook'
does not tell: they are not in the index."
  drover--fetched-serial)

(defun drover--fetched-changed ()
  "Note that the older or archived sessions fetched changed."
  (cl-incf drover--fetched-serial))

(defun drover-register-backend (name &rest properties)
  "Register backend NAME, a symbol, with PROPERTIES.
PROPERTIES is a plist of:

 :label      Display name.
 :start      Function of no argument preparing the backend, such as
             opening its connection; run once by `drover-start'.
 :sessions   Function of no argument returning the backend's sessions
             as `drover-session' records, from what it already knows:
             those it follows, but archived ones (see :archived).
             A record's status is its turn's; work its ended turn left
             running in the background, a subagent or a shell, is its
             background, never work (see `drover-session-background').
 :session    Function of an ID returning the record :sessions would
             return for session ID, or nil when :sessions would not
             list it.  It is called for each session the backend
             reports changed (see `drover-backend-changed'), so it must
             be cheap; without it, drover lists all the backend's
             sessions on every change.
 :reports-changes
             Non-nil when the backend reports every change of its
             sessions with `drover-backend-changed', but for their Git
             branches, which its records take from `drover-git-branch'
             of their directories.  A refresh (`drover-index-refresh')
             then asks :session again only for the sessions whose
             directory's branch changed, rather than list them all;
             never for a session of another host, whose owner reports
             its branch too, its directory being on that host.
 :open       Function of a session and OTHER-WINDOW displaying it, in
             the selected window, or in another window when
             OTHER-WINDOW is non-nil.  `drover-open' chooses the window
             and selects it first, giving no OTHER-WINDOW, so that the
             sessions of every backend show in the same windows.
 :respond    Function of a session answering its oldest request.
 :pending-prompts
             Function of a session returning how many of its prompts,
             sent but not delivered yet, :edit-pending can withdraw, 0
             when none.  Menus call it to tell whether it applies, so
             it must be cheap.
 :edit-pending
             Function of a session withdrawing one of its pending
             prompts, read when several, for it to be edited and sent
             again, as `drover-prompt-edit-for' does with its text.
 :withdraw-pending
             Function of a session, THEN and ELSE withdrawing all its
             pending prompts without asking nor showing anything, as
             another host asks it to: THEN is called with their texts,
             a list of strings oldest first, maybe empty, ELSE with a
             message, at most one of them once.
 :interrupt  Function of a session stopping its running turn.
 :archive    Function of a session archiving it.  Sessions of a
             backend without it drover archives itself (see
             `drover-archive-session').
 :archive-confirms
             Non-nil when :archive is told later whether the archive
             took, as by a service answering: it is then called with a
             session, THEN and ELSE, and calls THEN with no argument
             once the archive took, or ELSE with a message once it was
             refused, at most one of them once.  The session's buffer
             closes only after THEN, and stays after ELSE.
 :unarchive  Function of a session, archived, restoring it from the
             archive.
 :unarchive-confirms
             Non-nil when :unarchive is told later whether the restore
             took, as :archive-confirms tells of :archive: it is then
             called with a session, THEN and ELSE, and calls THEN with
             no argument once the session left the archive, or ELSE
             with a message once the restore was refused, at most one
             of them once.  The record of the session fetched among
             the archived ones is forgotten after THEN.
 :interrupt-confirms, :mark-seen-confirms, :delete-confirms
             Likewise for :interrupt, :mark-seen and :delete: the
             operation is then called with a session, THEN and ELSE.
             Acting on several sessions, drover keeps
             `drover-bulk-requests' operations awaiting their answers
             at most, the next sent as answers come; an operation not
             confirmed, as many sent per hundredth of a second.
 :archived   Function of a CALLBACK fetching the backend's archived
             sessions, and calling CALLBACK with them as
             `drover-session' records, their ARCHIVED set, as soon as
             they arrive; like :history, it must never wait, and may
             never call CALLBACK.  See `drover-show-archived'.
 :archived-session
             Function of an ID returning the record of session ID from
             what the backend holds already, archived or not, or nil:
             a backend whose :session leaves out its archived sessions
             tells this way how one goes on, as a session whose turn
             runs once archived (see `drover-find-archived').  It must
             be cheap.
 :wrap-up    Function of a session, THEN and ELSE having another host
             wrap it up (see `drover-wrap-up'), for a backend of other
             hosts' sessions: THEN with no argument once that host
             took it, ELSE with a message once it refused.  It comes
             with :wrap-up-confirms set.  Other backends' sessions are
             wrapped up by drover.
 :mark-seen  Function of a session marking its ended turn seen.
 :preview    Function of a session and a CALLBACK, which it calls with
             a string showing where the session stands, or nil.
 :new        Function of a directory starting a session there.
 :buffer     Function of a session returning the live buffer showing
             it, or nil.  Lists call it for every session they draw,
             as the windows show other buffers, so it must be cheap:
             looking through `buffer-list', read a buffer's mode
             before its variables, as reading a variable not local
             to a buffer searches every variable local there.
 :buffers    Function of no argument returning the live buffers
             showing the backend's sessions, as :buffer tells each,
             an alist (ID . BUFFER), for a backend whose :buffer looks
             through `buffer-list': what looks at the buffers of all
             sessions asks it once (see `drover-backends-buffers').
 :close      Function of a session closing its buffer, if it has one,
             without asking: archiving closes the buffer of the session
             archived (see `drover-archive-session').  What the buffer
             holds that the agent never got, such as input typed at its
             prompt, it first puts in the kill ring (see
             `drover-keep-unsent'), and returns non-nil when it did.
             Without it, archiving leaves the buffer open.
 :runs-in-buffer
             Non-nil when a session's buffer runs its agent, as a
             terminal or a shell does, rather than show a session that
             runs elsewhere: closing it would end a turn in progress, so
             archiving closes it only once no turn runs.
 :rename     Function of a session and a TITLE, a string, renaming it.
 :delete     Function of a session deleting it for good, without asking:
             drover asks the user first.
 :fork       Function of a session copying it whole into a new session,
             and displaying the copy.
 :fork-hidden
             Function of a session, THEN and ELSE copying it whole into
             a new session shown in no window, as an agent forks one
             (see `drover-anvil'): THEN is called with the copy's
             `drover-session' once it exists, ELSE with a message, at
             most one of them once.  It must not wait.
 :compact    Function of a session compacting its conversation.
 :summarize  Function of a session having it summarized now, anew, for
             a backend whose sessions are summarized elsewhere, as
             another host's: see `drover-summarize'.
 :history    Function of a CALLBACK fetching the backend's older
             sessions, those :sessions does not report, and calling
             CALLBACK with them as `drover-session' records, as soon
             as they arrive; it may never call it, when they cannot be
             fetched.  Their statuses are what the backend reports of
             them, idle as a rule.  See `drover-show-history'.
 :prefetch   Function of a list of SESSIONS a view shows, starting in
             the background the fetches of what their records lack
             and cost a request to know, such as the size of their
             context, and reporting what arrives with
             `drover-backend-changed'.  Views call it whenever they
             draw, so it must cost nothing for sessions whose details
             are known, being fetched, or cannot be fetched.  See
             `drover-prefetch'.
 :prefetch-changes
             Function of a list of SESSIONS a view shows, for a backend
             whose sessions run elsewhere, as another host's: it asks
             where they run to read what they changed, which their
             records then tell (the slot `changes').  Drover reads
             those of the others itself (see `drover-prefetch').
 :caches     Non-nil when the backend may report the prompt caches of
             its sessions (the `cache-expires' of their records), or a
             function of no argument telling whether it may now: lists
             then keep the room of the prompt cache while no cache of
             theirs is live, as a cache comes and goes with turns.
 :recap      Function of a session and a CALLBACK fetching a recap of
             its last turn, and calling CALLBACK once with it, possibly
             before returning; it must never wait.  See `drover-recap'
             for the recap.  Its reply is the agent's, whole.
 :last-reply Function of a session, a LIMIT and a CALLBACK fetching the
             session's last reply whole, for a backend whose :recap
             tells a reply cut short, as another host's proxy, whose
             recaps travel bounded: it calls CALLBACK once, as :recap
             does, with a plist of :reply, LIMIT characters of it at
             most, and :length, its whole length when that is more, or
             of :failure.  See `drover-last-reply'.
 :review     Function of a session, a SCOPE and a CALLBACK fetching the
             changes the session made, for a backend whose sessions
             run elsewhere, as another host's: drover finds those of
             the others itself, from their engines and Git.  See
             `drover-review-fetch' for SCOPE and the changes.
 :read-file  Function of a session, a SCOPE and a FILE named as its
             review in SCOPE names it, returning the text of FILE as
             it is now where the session runs, (:text TEXT), or
             (:failure MESSAGE), for a backend whose sessions run
             elsewhere: `drover-review-visit' shows it, read only.  It
             is called in a command, which waits for it, briefly.
 :file-name  Function of a session and a FILE name where it runs,
             returning the name of that file here, as TRAMP names a
             remote file, or nil when nothing reaches it, for a
             backend whose sessions run elsewhere: Magit opens its
             working tree there (see `drover-review-magit').
 :supports  Function of a session and an OPERATION, a keyword the
             backend implements, returning nil when OPERATION does not
             apply to that session, such as :fork for a session whose
             agent cannot fork.  Without it, every operation the
             backend implements applies to all its sessions.  See
             `drover-supports-p'.  A backend not supporting :archive
             for a session has it archived by drover.
 :unsupported
             Function of a session and an OPERATION :supports refused,
             returning why, a line, or nil: a command acting on that
             session alone says it.
 :batches    Non-nil when the backend gathers the operations it is
             given at once into few requests, as the proxy of another
             host does: acting on several sessions, drover then keeps
             many more of its operations awaiting answers than
             `drover-bulk-requests' (see `drover--bulk-start').  Its
             operations confirm (:archive-confirms and the others).
 :requests   Function of a session and a CALLBACK fetching, without
             asking the user, what the session's pending requests ask,
             and calling CALLBACK once with a list of plists, or with
             (:failure MESSAGE): each has :id and :kind, `permission'
             or `question', :title, a line, and :detail, a text; a
             permission its :choices, among \"once\", \"always\" and
             \"reject\"; a question its :fields, plists of :key,
             :type (\"string\", \"multiselect\", \"boolean\",
             \"number\" or \"integer\"), :title, a line, the field's
             header, else its question; :description, the question it
             asks when :title is not it, a text, or nil; :body, the
             Markdown that comes before the question, as
             `drover-bound-question-body' bounds it, or nil, and
             :body-cut, the length of the whole body when :body is cut;
             :options, the labels offered, and :custom, non-nil when
             another answer may be typed.  For the hosts acting on this
             one's sessions.
 :answer     Function of a session, the :id of one of its requests, an
             ANSWER, THEN and ELSE, answering it without asking the
             user: ANSWER is a plist (:decision CHOICE) for a
             permission, (:answer PAIRS) for a question, PAIRS a list
             of (KEY . VALUE), KEY a field's key, a string, VALUE a
             string, a vector of strings for a multiselect, a number,
             or t or :false, or (:dismiss t) to dismiss it.  THEN is
             called with no argument once the answer went, ELSE with a
             message, at most one of them once.
 :dismiss    Function of a session, THEN and ELSE dismissing every
             request the session waits on, so that a prompt goes now:
             the agents asking are told the user dismissed them, and go
             on.  THEN is called with no argument once the session
             takes a prompt, ELSE with a message, at most one of them
             once; :dismiss-confirms is set.  It is the choice `send'
             of a prompt for a session waiting on its user (see
             `drover-pending-check'), and `drover-dismiss'.
 :recorded   The engines whose conversations the backend lists from
             what they record themselves, such as transcripts on disk,
             rather than sessions a front end shows: a list of symbols.
             Such a backend's record of a conversation another backend
             follows, with the same `drover-session-engine-key', is not
             listed, the other backend's session standing for it.  Its
             session identifiers are the engine's identifiers, and its
             :session, and its :history if any, answer at once.
 :recorded-times
             Function of an engine identifier returning (CREATED .
             UPDATED), float times or nil, of that conversation as a
             backend with :recorded read it, or nil when it knows none:
             when it began, and its newest message, not what its engine
             records of its own as the conversation is opened again.
             It must answer at once.  A front end showing the
             conversation again counts its activity from there until a
             turn of its own (see `drover-recorded-times'); a change of
             the conversation reported for such a backend is reported
             for the front ends following it too.
 :recorded-run
             Function of an engine identifier returning what the
             conversation runs, as recorded, as keyword arguments of
             `drover-session-create': its provider, the size of its
             context and its model's, and its prompt cache, those known;
             nil when it knows none.  It must answer at once.  A front
             end following the conversation takes them from there (see
             `drover-recorded-run').
 :recorded-turn
             Function of an engine identifier and a time SINCE, or nil,
             returning how the conversation's newest turn stands, as
             recorded, a plist, or nil when it knows nothing: :ended,
             the turn's end, a plist of :outcome (`done' or `failed'),
             :ended (its time) and :error, or nil while it runs;
             :current, nil while what was recorded since is not read
             yet; :background, the work it started in the background
             at SINCE or after and not known to have ended, one line
             each; :retry, while the turn waits to retry a failed
             request, a plist of :attempt, :at and :message.  It must
             answer at once.  A front end that cannot
             tell a turn left work running asks it (see
             `drover-recorded-turn').
 :pending-call
             Function of an engine identifier returning the tool's
             call the conversation's newest turn made and that has no
             result yet, as recorded, as `drover-request-call' makes
             it, or nil.  It must answer at once.  A front end showing
             a permission asks it what the permission is for (see
             `drover-pending-call').
 :recorded-shell-calls
             Function of an engine identifier and a time SINCE, or nil,
             returning the shell commands the conversation runs that
             were called with a timeout at SINCE or after, as
             recorded (see `drover-recorded-shell-calls'): those still
             running, in the
             foreground or moved to the background as their timeout
             passed, each a plist of :id, the command's or call's
             identifier, :command, a line, :started, when the call
             began, a float time, and :timeout, the seconds its call
             gave or its harness's default.  Commands run in the
             background from the start, and calls without a timeout of
             their own, as subagents', are left out.  It must answer
             at once.  The watch of stalls flags those run past their
             timeouts (see `drover-stall-mode').
 :shell-calls
             Function of a session returning its shell commands as
             :recorded-shell-calls returns a conversation's: from what
             the front end knows itself, or from the engine's records
             since its process started (see
             `drover-recorded-shell-calls'): the records alone would
             tell as running a command its process ended as it exited.
 :buffer-name
             Function of a title returning the name the backend gives
             a buffer of that title, as it names one (see
             `drover-follow-title').
 :name-buffer
             Function of a buffer and a name naming the buffer so, as
             its front end names its buffers (see
             `drover-follow-title').
 :default-buffer-name-p
             Function of a buffer returning non-nil while it has the
             name its front end gives its buffers, which drover may
             name after their sessions' titles; a name the user gave
             stays (see `drover-follow-title').
 :recorded-title
             Function of an engine identifier returning the title of
             that conversation as recorded, a string, or nil when it
             knows none.  It must answer at once.  A front end
             following the conversation lists it under that title
             rather than one of its own (see `drover-recorded-title').
 :recorded-seen
             Function of an engine identifier noting that the user saw
             the conversation as of now: a front end following it
             reported it idle, its turn seen (see
             `drover--note-followed').  It must answer at once, and
             report no change: no record of its own is listed while a
             front end follows the conversation.
 :recorded-deleted
             Function of an engine identifier and a title, called once
             a session of this host deleted that conversation, whatever
             its front end, to delete what its engine leaves of it,
             such as the conversations of its subagents (see
             `drover-recorded-deleted').  It must not wait.

The search of sessions (`drover-search') matches what records tell,
and asks backends for more through the following operations, both
optional.

 :first-prompt
             Function of a session returning the first prompt of its
             conversation, what started it, a string, or nil when it
             knows none; the backend's own sessions and those of the
             engines it records (see :recorded).  It must answer at
             once (see `drover-session-first-prompt').
 :first-reply
             Function of a session returning the agent's reply to the
             first prompt of its conversation, the last text of its
             first turn: a string, once the conversation has a second
             prompt; `none' when it has one but no such reply, nor
             will (as when its first turn is longer than what is
             read); nil while it has a single prompt, or when unknown.
             The backend's own sessions and those of the engines it
             records.  It must answer at once, reading little (see
             `drover-session-first-reply').
 :search-text
             Function of a session returning more texts the search
             matches it by, strings, such as its first and last
             prompts; it is called for every session as a search
             starts, the backend's own and those of the engines it
             records (see :recorded), so it must answer at once.
 :search     Function of a QUERY, a SCOPE and a CALLBACK searching
             what was said in the backend's sessions for QUERY, in the
             background: it must never wait.  QUERY is a string read
             by `drover-query-parse', without fields, which the
             backend evaluates over each of its sessions as a whole: a
             term holds when any prompt or reply holds it.  SCOPE is a
             plist of :filter, `drover-filter', :history and
             :archived, whether older and archived sessions show,
             :limit, the most matches taken, :wanted, a function of a
             match returning non-nil when its session is among those
             the search offers, and :sessions, a function of a backend
             returning the sessions of that backend the search offers,
             in the list's order, as a peer's backend sends them to
             the peer searching for it.  CALLBACK takes a list of
             matches, any number of times, then the symbol `done', or
             (:failure MESSAGE); each match a plist naming its session
             by :key, its `drover-session-key', or by :engine and :id,
             the engine's identifier, with :host for a session of
             another host, and telling the :snippet of text around the
             match of a term held, bounded by drover, and its
             :position, if known, neither for a session matching only
             by what it lacks.  It returns a function of no argument
             stopping the search, after which CALLBACK need not be
             called, or nil when it searches nothing and never calls
             CALLBACK.

The prompt (`drover-prompt') sends to sessions and starts them through
the following operations, all optional.  Callbacks are called at most
once, possibly before the operation returns; THEN receives the value,
ELSE a string describing the failure; nothing signals from a process
filter or a timer, but reports with `drover-warn'.  Options are plists
as `drover-model' describes them: explicit choices (:agent :model
:variant), the model a `drover-model' record, the variant a symbol.

 :engines    The engines whose sessions :create starts, as a list of
             symbols or a function of no argument returning one.  See
             `drover-backend-engines'.
 :create     Function of DIRECTORY, ENGINE, OPTIONS, THEN and ELSE
             starting and displaying a session of ENGINE in DIRECTORY.
             OPTIONS is a start-options plist: the explicit :agent,
             :model and :variant, unfiltered, the session's :title or
             nil, the :defaults the prompt holds for ENGINE (see
             `drover-register-engine'), or nil, :picked, non-nil when
             the user made these choices, as in the prompt, and nil
             for an agent, a task or a fan-out: only the user's become
             what later sessions start on, and :hidden, non-nil to
             start it without displaying it, as for another host,
             which binds `display-buffer-overriding-action' to show no
             window meanwhile.  It calls THEN with the new
             `drover-session' as soon as :send may be given it, :send
             waiting for the session to be ready, or ELSE.
 :check      Function of a SESSION, the TEXT about to be sent and the
             explicit OPTIONS about to be applied to it, already
             filtered for SESSION, running the checks that may ask the
             user before anything is sent.  It runs synchronously, from
             the command.  It returns the symbol `cancel' to send
             nothing, keeping the prompt, `discard' to send nothing and
             delete the prompt, else a token handed to :send.  A
             session waiting on its user asks what to do with the
             prompt: `drover-pending-check' asks it, for a front end
             that does not ask itself.
 :waits      Function of a SESSION and the TOKEN :check returned, non-nil
             when the prompt sent with TOKEN is to wait, unread, on a
             request SESSION awaits, a permission or a question, as the
             user chose it should: SESSION then does not have its turn
             (see `drover-handed-off-functions').  Without it, a prompt
             sent hands SESSION its turn.
 :apply-options
             Function of a SESSION, explicit OPTIONS filtered for it and
              THEN and optional ELSE, applying OPTIONS to the running
              SESSION.  Call THEN once on success, or ELSE with a
              failure string.  A failed explicit choice prevents send.
 :send       Function of a SESSION, a TEXT and the TOKEN :check returned
             (nil without :check, or for a new session), submitting TEXT
             as a prompt once SESSION is ready.  A failure is reported
             with `drover-warn', saying the prompt is in the kill ring.
             When the prompt carries attachments of this backend (see
             `drover-prompt-attachment-label'), it is given a fourth
             argument, the list of their data, in order; only then.
             A backend of :any-attachments is given all of them, each
             (BACKEND . DATA), as the labels carry them.
             A session drover archived is restored before (see
             `drover-unarchive-to-send'); one its backend archived, the
             backend restores as it sends, telling a refusal so, and
             opens it when archiving closed its buffer: the prompt's
             picker offers such a session without a buffer (see
             `drover-archived-takes-prompt-p').
 :any-attachments
             Non-nil when :send takes the attachments of every backend
             and carries them where they can go, as a proxy of another
             host's sessions sends their files there.
 :attachment-file
             Function of DATA, an attachment of this backend, returning
             the file of this host it attaches, (:name NAME :file FILE),
             or its contents, (:name NAME :data BYTES), a unibyte
             string; nil for an attachment of no such file: it then
             goes to another host as its label alone.
 :attach-file
             Function of a SESSION, a FILE of this host and its NAME,
             returning the data of an attachment of FILE, as
             `drover-prompt-attachment-label' carries it, for :send and
             :submit: the files a prompt of another host carries go to
             SESSION so; without it, they go as their names in the
             text, which agents read.  Nil when FILE cannot go so.
 :commands   Function of a SESSION and a CALLBACK, calling CALLBACK
             once, now or later, with the names of the slash commands
             SESSION offers, strings without their slash; with nil when
             it offers none or cannot tell.  For a front end that does
             not run a command when given, as a prompt, a text that
             begins with its name, such as a service running commands
             through a request of their own: with :command, a prompt
             that begins with /NAME, NAME one of those, runs the command
             instead of going as text, whatever sends it (see
             `drover-prompt-command').  A front end where the text typed
             runs the command, a terminal or a shell, needs neither.
 :command    Function of a SESSION, a NAME among those :commands told,
             the ARGUMENTS following it, a string, perhaps empty, and
             OPTIONS, a plist, running the command NAME of SESSION as
             its front end runs it for its user.  OPTIONS holds :token
             and :attachments, as :send gets them, for a prompt sent,
             whose failure it reports as :send does; or :then and
             :else, as :submit gets them, for a prompt submitted, one
             of which it calls once.
 :options    Function of a SESSION returning what it runs now, as a
             plist (:model MODEL :variant VARIANT), or nil.  It is
             called for every session a picker offers, so it must be
             cheap.
 :settable   Function of a SESSION returning which of :agent, :model
             and :variant the running SESSION can change; without it,
             all three.

Scheduled prompts (`drover-schedule') are delivered through the
following operations, all optional; a backend without :submit takes
no scheduled prompt.

 :blocker    Function of a SESSION whose buffer is live, returning why
             that buffer cannot take a prompt now without touching
             what the user typed there, a short string, or nil once it
             can: a draft, a session still loading.  Never a turn
             running: every front end queues or steers a prompt given
             during a turn, as its user's would be, and what must wait
             for a turn's end asks drover (see
             `drover-session-turn-open-p').
 :submit     Function of a SESSION, a TEXT, THEN and ELSE, submitting
             TEXT as a prompt now, :blocker having allowed it: THEN with
             no argument once the front end took it, or with a line
             telling why it waits when it was queued instead, to go once
             the session can take it, as another host's session may,
             ELSE with a message otherwise, at most one of them once.
             ELSE gets a second argument, non-nil, when nothing was sent
             for sure, as when the session could not be restored from
             its archive: the prompt then failed rather than was
             interrupted.  With attachments, as :attach-file
             makes them, it is given a fifth argument, the list of
             their data; only then.
 :ready      Function of no argument returning non-nil once :sessions
             lists every session the backend runs, as a service's
             registry does once loaded: a session it then no longer
             lists ran its last turn.  A backend whose sessions run in
             their buffers (:runs-in-buffer) needs none.

Goals with a criterion (`drover-goal') run through the harness's own
goal, where it has one, by the following operations, both optional.

 :goal-command
             Function of a SESSION, an ACTION, `set', `pause', `resume'
             or `clear', a TEXT, the objective of `set', THEN and ELSE:
             running the harness's goal command in SESSION without
             touching a draft, THEN with no argument once it took, ELSE
             with a message, at most one of them once.
 :goal-state
             Function of a SESSION and a CALLBACK fetching where its
             harness's goal stands, and calling CALLBACK once with a
             plist: :status, `active', `paused' or `complete', nil
             without a goal, :rounds and :max-rounds, the rounds run
             and their limit, :reason, a line; or (:failure MESSAGE).

A backend's service may run work of its own later, its automations,
which the list of scheduled prompts shows beside drover's prompts (see
`drover-automations'), by the following operations, both optional.
They belong to the service, not to a session, and must never wait.

 :automations
             Function of THEN and ELSE reading the automations the
             service keeps: THEN is called with them, a list, or ELSE
             with a message, at most one of them once.  Each is a plist
             of :id; :name; :status, `active', `paused' or `done'
             \(symbols or their names, as every choice below);
             :trigger, (:type TYPE :value LINE :zone ZONE), TYPE `at',
             `every', `cron' or `event', LINE the time, the interval,
             the expression, or the event and what sends it, ZONE the
             time zone it names, or nil; :zone, the zone its times are
             read in; :action, (:type TYPE :text TEXT :to LINE :args
             JSON), TYPE `prompt', `code' or `shell', TEXT the prompt,
             the program or the command, LINE whom a prompt goes to,
             JSON what a program is given, as text; :session, the
             identifier of the session that created it, with :engine
             and :conversation, the conversation's, when it tells them;
             :directory; :next, :expires, :last, :created and :updated,
             float times; :runs, a count; :outcome, how the last run
             went, `fired', `late', `skipped', `disabled', `failed' or
             `expired'; :output, what it told; :state, what a program
             kept, JSON as text.  What it does not know it leaves out.
             It is called on a timer while a list shows them, so it
             must not start a service that does not run.
 :automation-act
             Function of an automation's ID, an ACTION, ARGUMENTS, THEN
             and ELSE acting on it: ACTION is `pause', `resume', `run',
             which runs it once now, `delete', or `replace', which
             creates the automation ARGUMENTS change it to, then
             deletes it, for a service updating none.  ARGUMENTS is
             then a plist of :name, :trigger, as above, :text, and
             :expires when its end changes, a time as the service reads
             one, or nil for never.  THEN is called with the automation
             as it is then, a plist as above, nil once deleted, and a
             note, a line or nil, telling what did not follow, as a
             replacement created whose original stays; ELSE with a
             message; at most one of them once.

A notice tells a session a fact without starting a turn (see
`drover-notice').  Drover keeps one pending, and adds it to the next
prompt it sends the session: the :send and :submit registered here
carry the notices pending, for every caller alike.  A proxy of another
host's sessions (:remote) carries none, the notices being its owner's.
A front end delivering notices itself says so with the following
operation, optional.

 :notice     Function of a SESSION and NOTICES, those pending for its
             conversation, oldest first, each a plist of :id, :text,
             :at, when it was given, and :held, non-nil when the front
             end said before that it holds it.  It is called as a
             notice is given and before drover sends SESSION a prompt,
             and delivers them without starting a turn, now or later.
             It returns the identifiers of the notices it holds: drover
             adds those to no prompt, and any other to the next prompt
             it sends.  It tells the notices delivered with
             `drover-notices-delivered', and those it holds no longer
             with `drover-notices-release', at once or later.  It must
             never wait.

What drover does with the prompts the user sends, such as approving
drafts (see `drover-note-user-prompt'), it learns of from drover's
prompt and the front ends' buffers.  A backend whose sessions take
prompts from clients drover does not see, as a service's other
clients, tells them itself through the following operations, both
optional.

 :prompts-told
             Non-nil when the backend tells drover, through
             `drover-note-user-prompt', every prompt of the user's its
             sessions take, wherever typed, drover's own prompt and
             front end buffers included: those then tell nothing more,
             so that a prompt is told once.
 :user-prompts
             Function of a SESSION, a time SINCE and a CALLBACK reading
             the prompts of the user's SESSION took at SINCE or after,
             those drover submitted left out, and calling CALLBACK once
             with a list of plists of :id, :time and :text, or with nil
             when it cannot tell.  It must never wait.  Drover asks it
             before acting on what a prompt decides, as it may have
             missed one while not following the backend.

A session's parent and subagents need no operation: drover finds them
among the sessions through `drover-session-parent'.

Only :label and :sessions are required.  Registering NAME again
replaces its properties, those it no longer gives going, and keeps its
place, backends registered first winning over later ones showing the
same session (see `drover-sessions'), and what drover holds of it: it
is not started again, the older and archived sessions fetched stay, and
its sessions are listed anew with its new properties.  So a backend
whose file is loaded anew, as reloading drover does, registers again
with the properties of that file.  A backend registered after
`drover-start' ran is started at once."
  (unless (functionp (plist-get properties :sessions))
    (error "Backend %s has no :sessions function" name))
  (setf (alist-get name drover--backends) (drover--sending-prompts properties))
  (when drover--running
    (drover--start-backend name))
  (drover-backend-changed name))

(defun drover-session-buffer (session)
  "Return the live buffer showing SESSION, or nil.
Backends without a :buffer function never report one."
  (when-let* ((function (drover-backend-property session :buffer))
              ((functionp function))
              (buffer (drover-with-reporting "backend buffer"
                        (funcall function session))))
    (and (bufferp buffer) (buffer-live-p buffer) buffer)))

(defun drover-backends-buffers ()
  "Return the buffers showing the sessions of the backends telling them at once.
A hash table of live buffers by the keys of their sessions, of each
backend with a :buffers function (see `drover-register-backend'):
looking at the buffers of all their sessions then costs a look through
`buffer-list' a backend, not one a session."
  (let ((buffers (make-hash-table :test #'equal)))
    (dolist (backend (drover-backends))
      (when-let* ((function (drover-backend-property backend :buffers))
                  ((functionp function)))
        (pcase-dolist (`(,id . ,buffer) (drover-with-reporting "backend buffers"
                                          (funcall function)))
          (when (and (bufferp buffer) (buffer-live-p buffer))
            (puthash (cons backend id) buffer buffers)))))
    buffers))

(defun drover-session-buffer-among (session buffers)
  "Return the live buffer showing SESSION, as BUFFERS tells it, or nil.
BUFFERS is what `drover-backends-buffers' returned: the buffer of a
session of a backend telling them at once is found there, another's
asked of its backend (see `drover-session-buffer')."
  (if (functionp (drover-backend-property session :buffers))
      (gethash (drover-session-key session) buffers)
    (drover-session-buffer session)))

(defun drover-unregister-backend (name)
  "Forget backend NAME."
  (setq drover--backends (assq-delete-all name drover--backends)
        drover--started (delq name drover--started)
        drover--history (assq-delete-all name drover--history)
        drover--archived (assq-delete-all name drover--archived))
  (drover--fetched-changed)
  (drover-backend-changed name))

(defun drover-backends ()
  "Return the names of the registered backends."
  (mapcar #'car drover--backends))

(defun drover-backend-property (backend property)
  "Return PROPERTY of BACKEND, a name or a session."
  (let ((name (if (drover-session-p backend) (drover-session-backend backend) backend)))
    (plist-get (alist-get name drover--backends) property)))

(defun drover-backend-caches-p (backend)
  "Return non-nil when BACKEND, a name, may report prompt caches now.
See the property :caches of `drover-register-backend'."
  (let ((caches (drover-backend-property backend :caches)))
    (if (functionp caches)
        (drover-with-reporting "backend caches"
          (funcall caches))
      caches)))

(defun drover-backend-label (backend)
  "Return the display name of BACKEND, a name or a session."
  (or (drover-backend-property backend :label)
      (symbol-name (if (drover-session-p backend) (drover-session-backend backend) backend))))

(defun drover-backend-engines (backend)
  "Return the engines whose sessions BACKEND, a name or a session, starts.
They are its :engines, a list or what the function there returns; nil
when it has none, or when the function fails."
  (let ((engines (drover-backend-property backend :engines)))
    (if (functionp engines)
        (drover-with-reporting "backend engines"
          (funcall engines))
      engines)))

(defun drover-supports-p (session operation)
  "Return non-nil when the backend of SESSION performs OPERATION on it.
OPERATION is a keyword such as :respond.  The backend must implement
it, and its :supports function, if any, must allow it for SESSION."
  (and (functionp (drover-backend-property session operation))
       (let ((supports (drover-backend-property session :supports)))
         (or (not (functionp supports))
             (drover-with-reporting "backend supports"
               (funcall supports session operation))))
       t))

(defun drover-unsupported-reason (session operation)
  "Return why OPERATION does not apply to SESSION, a line, or nil.
What its backend's :unsupported tells, as for a session of another host
whose drover does not perform OPERATION; nil when it tells nothing."
  (when-let* ((unsupported (drover-backend-property session :unsupported))
              ((functionp unsupported))
              (why (drover-with-reporting "backend supports"
                     (funcall unsupported session operation)))
              ((stringp why)))
    (drover-bound-line why)))

(defun drover--operation-name (operation)
  "Return OPERATION, a keyword, as a verb for messages."
  (substring (symbol-name operation) 1))

(defun drover-unsupported-message (session operation)
  "Return why the backend of SESSION does not perform OPERATION on it, or nil.
Nil when it does (see `drover-supports-p'); otherwise a sentence naming
the backend that implements no OPERATION, or SESSION and why it does not
apply (see `drover-unsupported-reason')."
  (cond
   ((not (functionp (drover-backend-property session operation)))
    (format "%s sessions do not support %s"
            (drover-backend-label session) (drover--operation-name operation)))
   ((not (drover-supports-p session operation))
    (let ((why (drover-unsupported-reason session operation)))
      (format "%s cannot %s%s" (drover-session-display-title session)
              (drover--operation-name operation)
              (if why (concat ": " why) ""))))))

(defvar drover-mark-seen-functions nil
  "Functions called with a session about to be marked seen, of any host.
Whatever marks it: the user looking at it, a command, a peer's action
performed here for the session of this host it names.
What needed the user in it is seen with it, as the command the watch of
stalls flagged (see `drover-stall-mode').")

(defun drover-backend-call (session operation &rest arguments)
  "Call OPERATION of SESSION's backend with SESSION and ARGUMENTS.
Signal a `user-error' when the backend does not implement it, or when
its :supports function says it does not apply to SESSION (see
`drover-unsupported-message')."
  (when-let* ((why (drover-unsupported-message session operation)))
    (user-error "%s" why))
  ;; Seen, whatever asks: what crashed its agent is seen too.
  (when (eq operation :mark-seen)
    (drover--forget-crash session)
    (drover-run-hook-reporting 'drover-mark-seen-functions session))
  (apply (drover-backend-property session operation) session arguments))

(defun drover--start-backend (name)
  "Run the :start function of backend NAME unless it ran already.
The buffers of its sessions an earlier Emacs session was to close once
their turns ended are looked at then (see `drover--closing-resume')."
  (unless (memq name drover--started)
    (push name drover--started)
    (when-let* ((start (plist-get (alist-get name drover--backends) :start)))
      (drover-with-reporting "backend start"
        (funcall start)))
    (drover--closing-resume name)))

(defcustom drover-transcript-engines '(claude-code codex)
  "Engines whose recorded conversations drover lists from the time it starts.
Claude Code and Codex record their conversations in their homes
\(`drover-claude-code-home', `drover-codex-home'), whichever front end
ran them, in Emacs or not.  As drover starts (`drover-start', which
`drover-attention-mode' and the lists run), it lists those of these
engines, closed ones included, whether or not a front end resuming
them is loaded: opening one loads such a front end (see
`drover-resume').  An engine that recorded nothing yet is looked for
again at the next start; one removed from the list is no longer listed
from the next start, unless a front end loaded lists it."
  :type '(set (const :tag "Claude Code" claude-code) (const :tag "Codex" codex))
  :group 'drover)

(defconst drover--transcript-backends
  '((claude-code :engine drover-claude-code :recorded drover-claude-code-recorded-p
                 :file drover-claude-code-transcripts
                 :install drover-claude-code-transcripts-install
                 :uninstall drover-claude-code-transcripts-uninstall
                 :users drover-claude-code-transcripts--users)
    (codex :engine drover-codex :recorded drover-codex-recorded-p
           :file drover-codex-rollouts
           :install drover-codex-rollouts-install
           :uninstall drover-codex-rollouts-uninstall
           :users drover-codex-rollouts--users))
  "The backends listing what engines recorded, by engine, as plists.
:engine is the engine's file, :recorded its function telling whether it
recorded conversations, :file the backend's, which :install and
:uninstall for a user and keeps in :users.  Their backend is named
after the engine.")

(defun drover--transcript-user-p (spec)
  "Return non-nil when drover itself uses the backend SPEC describes."
  (let ((users (plist-get spec :users)))
    (and (boundp users) (memq 'drover (symbol-value users)) t)))

(defun drover--install-transcript-backends ()
  "List the conversations of `drover-transcript-engines', as drover starts.
The backend of each engine that recorded some is installed for drover,
a user beside the front ends, which install it too as they load; that
of an engine no longer listed is uninstalled for drover, and stays
while a front end uses it.  Only files are loaded, and directories
looked at: the backends read what was recorded later, in slices."
  (pcase-dolist (`(,engine . ,spec) drover--transcript-backends)
    (drover-with-reporting "listing recorded conversations"
      (if (memq engine drover-transcript-engines)
          (unless (and (drover--transcript-user-p spec)
                       (drover-backend-property engine :sessions))
            (require (plist-get spec :engine))
            (when (funcall (plist-get spec :recorded))
              (require (plist-get spec :file))
              (funcall (plist-get spec :install) 'drover)))
        (when (and (featurep (plist-get spec :file)) (drover--transcript-user-p spec))
          (funcall (plist-get spec :uninstall) 'drover))))))

(defconst drover--kept-modules
  '((drover-goal :file "goals.eld" :restore drover-goal-restore)
    (drover-fanout :file "fanouts.eld" :restore drover-fanout-restore)
    (drover-wrap-up :file "wrap-ups.eld" :restore drover-wrap-up-restore)
    (drover-items :file "items.eld" :restore drover-items-restore)
    (drover-drafts :file "drafts.eld" :restore drover-drafts-restore))
  "The modules keeping work across Emacs sessions, by feature, as plists.
:file is the file of `drover-state-directory' keeping it, and :restore
the module's function following it again when some is not over.")

(defun drover--restore-kept-modules ()
  "Load and restore the modules whose files keep work, as drover first starts.
A module without its file stays unloaded, so that a feature never used
costs nothing at startup (see `drover--kept-modules')."
  (pcase-dolist (`(,feature . ,spec) drover--kept-modules)
    (when (file-exists-p (expand-file-name (plist-get spec :file) drover-state-directory))
      (drover-with-reporting (format "restoring %s" feature)
        (require feature)
        (funcall (plist-get spec :restore))))))

(defvar drover-start-hook nil
  "Hook run once drover started, the first time in an Emacs session.
For what follows drover's sessions, such as `drover-summary-mode' and
`drover-task-mode', to come up with drover rather than with Emacs.
Each function runs on its own: one failing stops neither the others
nor drover (see `drover-run-hook-reporting').")

(defun drover-start ()
  "Prepare every registered backend, and those registered from now on.
The backends listing the conversations engines recorded are installed
first (see `drover-transcript-engines').  The buffers an earlier Emacs
session was to close once their turns ended are read first, then looked
at as their backends start (see `drover--closing-restore').  The first
time, the modules keeping work from an earlier Emacs session are
restored (see `drover--kept-modules'), then `drover-start-hook' runs."
  (let ((first (not drover--running)))
    (setq drover--running t)
    (drover--watch-looking)
    (drover--watch-aging)
    (drover--closing-restore)
    (drover--install-transcript-backends)
    (mapc #'drover--start-backend (drover-backends))
    (drover--closing-resume)
    (when first
      (drover--restore-kept-modules)
      (drover-run-hook-reporting 'drover-start-hook))))

(defun drover--backend-sessions (properties)
  "Return the sessions of the backend of PROPERTIES, or nil when they fail.
Their texts are bounded (see `drover--bound-record').  Those aged past
`drover-history-days' are left out, kept among the older sessions (see
`drover--age')."
  (drover-with-reporting "backend sessions"
    (drover--age (car (rassq properties drover--backends))
                 (mapcar #'drover--bound-record (funcall (plist-get properties :sessions))))))

(defun drover--backend-session (properties id)
  "Return session ID of the backend of PROPERTIES, through its :session, or nil.
Nil too when :session fails.  Its texts are bounded (see
`drover--bound-record').  Nil too when it aged past `drover-history-days',
kept among the older sessions (see `drover--age-one')."
  (drover-with-reporting "backend session"
    (drover--age-one (car (rassq properties drover--backends)) id
                     (drover--bound-record (funcall (plist-get properties :session) id)))))

(defun drover--registration-rank (backend)
  "Return how many of the registered backends were registered before BACKEND."
  (or (seq-position (reverse (drover-backends)) backend)
      (length drover--backends)))

(defvar drover--preference-log nil
  "While a cons, the choices `drover--preferred-backend' makes go on its cdr.
Each is (RECORDS . BACKEND).  The choice follows the buffers the user
selected, which no change reports, so what is made of merged sessions
holds only while the same records still give the same backend (see
`drover--preferences-hold-p').")

(defun drover--preferred-backend (records)
  "Return the backend that keeps the session RECORDS describe.
RECORDS are records of one conversation by several backends.  It is
the backend whose buffer for its record the user selected last, else,
without any buffer, the one registered first.  The choice is noted in
`drover--preference-log' while it is a cons."
  (let ((buffers (buffer-list))
        (best nil)
        (best-rank nil))
    (dolist (record records)
      (when-let* ((buffer (drover-session-buffer record))
                  (rank (seq-position buffers buffer)))
        (when (or (null best-rank) (< rank best-rank))
          (setq best (drover-session-backend record)
                best-rank rank))))
    (let ((chosen (or best
                      (car (sort (delete-dups (mapcar #'drover-session-backend records))
                                 (lambda (a b) (< (drover--registration-rank a)
                                                  (drover--registration-rank b))))))))
      (when (consp drover--preference-log)
        (push (cons records chosen) (cdr drover--preference-log)))
      chosen)))

(defun drover--preferences-hold-p (choices)
  "Return non-nil when each of CHOICES would be made again now.
CHOICES are entries of `drover--preference-log'."
  (let ((drover--preference-log nil))
    (seq-every-p (lambda (choice) (eq (drover--preferred-backend (car choice)) (cdr choice)))
                 choices)))

(defun drover--merge-duplicates (sessions)
  "Return SESSIONS with each conversation shown by one backend only.
Records of different backends with the same `drover-session-engine-key'
are one session: the records of the backend `drover--preferred-backend'
chooses stay, in their place, and the others go.  Records of one
backend are distinct sessions whatever their keys."
  (let ((groups (make-hash-table :test #'equal))
        (keepers (make-hash-table :test #'equal)))
    (dolist (session sessions)
      (when-let* ((key (drover-session-engine-key session)))
        (push session (gethash key groups))))
    (maphash (lambda (key records)
               (when (cdr (delete-dups (mapcar #'drover-session-backend records)))
                 (puthash key (drover--preferred-backend (reverse records)) keepers)))
             groups)
    (if (zerop (hash-table-count keepers))
        sessions
      (seq-filter (lambda (session)
                    (let ((keeper (gethash (drover-session-engine-key session) keepers)))
                      (or (null keeper) (eq keeper (drover-session-backend session)))))
                  sessions))))

(defun drover--recording-backends (engine)
  "Return the registered backends listing the conversations ENGINE records.
See :recorded in `drover-register-backend'."
  (let ((backends nil))
    (pcase-dolist (`(,name . ,properties) drover--backends)
      (when (memq engine (plist-get properties :recorded))
        (push name backends)))
    (nreverse backends)))

(defun drover--recorded-p (backend)
  "Return non-nil when BACKEND lists conversations as their engines record them.
BACKEND is a name."
  (and (plist-get (alist-get backend drover--backends) :recorded) t))

(defun drover--unshadowed (sessions)
  "Return SESSIONS but the records of conversations another backend follows.
A backend listing conversations as their engine records them (see
:recorded in `drover-register-backend') yields to a backend following
one, with the same engine key, among SESSIONS."
  (let ((engines (mapcan (lambda (entry) (copy-sequence (plist-get (cdr entry) :recorded)))
                         drover--backends))
        (followed nil))
    (when engines
      (dolist (session sessions)
        (when-let* (((memq (drover-session-engine session) engines))
                    ((not (drover--recorded-p (drover-session-backend session))))
                    (key (drover-session-engine-key session)))
          (unless followed
            (setq followed (make-hash-table :test #'equal)))
          (puthash key t followed))))
    (if (not followed)
        sessions
      (seq-remove (lambda (session)
                    (and (drover--recorded-p (drover-session-backend session))
                         (gethash (drover-session-engine-key session) followed)))
                  sessions))))

;; A front end opening a conversation again, such as a terminal running
;; "claude --resume", shows it as of now, and its engine appends records
;; of its own to it: the conversation did nothing for all that.  Until a
;; turn of the front end's own, its session counts its activity from
;; the conversation's newest message, as the backends recording it read
;; it, and its start from the conversation's.

(defun drover-recorded-times (engine engine-id)
  "Return (CREATED . UPDATED) of ENGINE's conversation ENGINE-ID, as recorded.
Nil when not recorded.  The backends recording the conversations of
ENGINE tell them (see :recorded-times in `drover-register-backend'):
when it began, the earliest they know, and its newest message, the
latest; either may be nil."
  (when (and engine engine-id)
    (let ((created nil)
          (updated nil))
      (dolist (backend (drover--recording-backends engine))
        (when-let* ((function (plist-get (alist-get backend drover--backends) :recorded-times))
                    (times (drover-with-reporting "recorded times"
                             (funcall function engine-id)))
                    ((consp times)))
          (when (numberp (car times))
            (setq created (if created (min created (car times)) (car times))))
          (when (numberp (cdr times))
            (setq updated (if updated (max updated (cdr times)) (cdr times))))))
      (and (or created updated) (cons created updated)))))

(defun drover-followed-times (engine engine-id created activity)
  "Return (CREATED . UPDATED) of a front end's session of ENGINE-ID of ENGINE.
CREATED is when the front end's session began, and ACTIVITY the last
activity of the turns it ran, or nil before one.  A conversation opened
again began when it began, and was last active at its newest message
as recorded (see `drover-recorded-times'), or at the front end's turn,
when later; one recorded nowhere yet, as of now, at CREATED."
  (let* ((recorded (drover-recorded-times engine engine-id))
         (began (car recorded))
         (last (cdr recorded)))
    (cons (if (and began created) (min began created) (or began created))
          (cond ((and activity last) (max activity last))
                ((or activity last))
                (t created)))))

;; A front end tells what a turn does, not always what it ran on: a
;; terminal of claude-code-ide tells no context nor cache.  What the
;; conversation records does, and the backends recording it read it.

(defun drover-recorded-run (engine engine-id)
  "Return what ENGINE's conversation ENGINE-ID runs, as recorded, or nil.
A plist of keyword arguments of `drover-session-create', its provider,
context and prompt cache, from the first backend recording ENGINE that
tells (see :recorded-run in `drover-register-backend'), for a front
end's record of the conversation: appended to its own arguments, which
come first and win."
  (when (and engine engine-id)
    (seq-some (lambda (backend)
                (when-let* ((function (drover-backend-property backend :recorded-run))
                            (run (drover-with-reporting "recorded run"
                                   (funcall function engine-id))))
                  (and (plistp run) run)))
              (drover--recording-backends engine))))

(defun drover-session-first-prompt (session)
  "Return the first prompt of SESSION's conversation, what started it, or nil.
As its own backend tells it, else the backends recording its engine's
conversations (see :first-prompt in `drover-register-backend').  A
session of another host tells none here."
  (unless (drover-session-host session)
    (let ((engine (drover-session-engine session)))
      (seq-some (lambda (backend)
                  (when-let* ((function (drover-backend-property backend :first-prompt))
                              ((functionp function))
                              (text (drover-with-reporting "first prompt"
                                      (funcall function session))))
                    (and (stringp text) text)))
                (delete-dups (cons (drover-session-backend session)
                                   (and engine (drover--recording-backends engine))))))))

(defun drover-session-first-reply (session)
  "Return the agent's reply to the first prompt of SESSION's conversation, or nil.
As its own backend tells it, else the backends recording its engine's
conversations (see :first-reply in `drover-register-backend'): a
string, once the conversation has a second prompt, `none' when it has
one but no such reply will be told, nil while it has a single prompt or
when no backend knows.  A session of another host tells none here."
  (unless (drover-session-host session)
    (let ((engine (drover-session-engine session)))
      (seq-some (lambda (backend)
                  (when-let* ((function (drover-backend-property backend :first-reply))
                              ((functionp function))
                              (reply (drover-with-reporting "first reply"
                                       (funcall function session))))
                    (cond ((stringp reply) (drover-bound-text reply))
                          ((eq reply 'none) 'none))))
                (delete-dups (cons (drover-session-backend session)
                                   (and engine (drover--recording-backends engine))))))))

(defconst drover-call-arguments 20
  "Arguments at most of the call a request tells.")

(defconst drover-call-argument-limit 2000
  "Characters at most of an argument of the call a request tells.")

(defun drover--json-ready (value)
  "Return VALUE, read from JSON as alists and lists, as `json-serialize' takes it.
An object is an alist keyed by symbols or strings, an array a list or a
vector, and nil is null."
  (cond ((null value) :null)
        ((and (consp value) (consp (car value)) (or (symbolp (caar value)) (stringp (caar value))))
         (mapcar (lambda (pair)
                   (cons (if (stringp (car-safe pair)) (intern (car pair)) (car-safe pair))
                         (drover--json-ready (cdr-safe pair))))
                 value))
        ((proper-list-p value) (vconcat (mapcar #'drover--json-ready value)))
        ((vectorp value) (vconcat (mapcar #'drover--json-ready value)))
        (t value)))

(defun drover-call-argument (value)
  "Return VALUE, an argument of a tool's call read from JSON, bounded.
A string of `drover-call-argument-limit' characters and 20 lines at
most, a number, t or :false as they are; an array or an object as the
JSON it is, bounded alike; nil for nothing."
  (cond ((stringp value) (or (drover-bound-text (substring-no-properties value) 20 drover-call-argument-limit) ""))
        ((numberp value) value)
        ((memq value '(t :false)) value)
        ((memq value '(nil :null)) nil)
        (t (drover-bound-text (condition-case nil
                                  (decode-coding-string (json-serialize (drover--json-ready value)) 'utf-8-unix t)
                                (error (format "%S" value)))
                              20 drover-call-argument-limit))))

(defun drover-request-call (action input &optional resources)
  "Return what a request tells of the call that asks, a plist to add to it.
ACTION is the tool's name, as its harness names it; INPUT its
arguments, an alist of (NAME . VALUE) as read from JSON, NAME a symbol
or a string; RESOURCES what it acts on, strings, a file or a command.
The plist holds :action, a line of 200 characters, :input, an alist of
\(NAME . VALUE), NAME a string of letters, digits, dots, dashes and
underscores, 64 at most, VALUE as `drover-call-argument' bounds it,
`drover-call-arguments' at most, and :resources, 8 lines of 400
characters at most: each only when it tells something.  Nil when the
call tells nothing."
  (let ((action (and (or (stringp action) (and action (symbolp action)))
                     (drover-bound-line (format "%s" action) 200)))
        (arguments nil)
        (resources (seq-take (seq-keep (lambda (resource)
                                         (and (stringp resource) (drover-bound-line resource 400)))
                                       (and (proper-list-p resources) resources))
                             8)))
    (when (proper-list-p input)
      (dolist (pair input)
        (when (and (consp pair) (length< arguments drover-call-arguments))
          (let ((name (format "%s" (car pair)))
                (value (drover-call-argument (cdr pair))))
            (when (and value (string-match-p "\\`[A-Za-z0-9_.-]\\{1,64\\}\\'" name)
                       (not (assoc name arguments)))
              (push (cons name value) arguments))))))
    (append (and action (list :action action))
            (and arguments (list :input (nreverse arguments)))
            (and resources (list :resources resources)))))

(defun drover-call-resources (input)
  "Return what the call of arguments INPUT acts on, as strings, or nil.
The file, the command, the pattern or the address it names, by the
names harnesses give such an argument."
  (when (proper-list-p input)
    (seq-some (lambda (name)
                (let ((value (cdr (seq-find (lambda (pair)
                                              (and (consp pair) (equal (format "%s" (car pair)) name)))
                                            input))))
                  (cond ((and (stringp value) (not (string-blank-p value))) (list value))
                        ((and (proper-list-p value) value (seq-every-p #'stringp value))
                         (list (string-join value " ")))
                        ((and (vectorp value) (length> value 0) (seq-every-p #'stringp value))
                         (list (string-join (append value nil) " "))))))
              '("file_path" "path" "notebook_path" "command" "cmd" "url" "pattern" "query"))))

(defun drover-pending-call (engine engine-id)
  "Return the call ENGINE's conversation ENGINE-ID waits on, as recorded, or nil.
What the first backend recording ENGINE that tells one returns (see
:pending-call in `drover-register-backend'), as `drover-request-call'
makes it: the tool's call its newest turn made and that has no result
yet, which a permission its front end asks is for."
  (when (and engine engine-id)
    (seq-some (lambda (backend)
                (when-let* ((function (drover-backend-property backend :pending-call))
                            (call (drover-with-reporting "pending call"
                                    (funcall function engine-id))))
                  (and (plistp call) call)))
              (drover--recording-backends engine))))

(defun drover-recorded-turn (engine engine-id &optional since)
  "Return how ENGINE's conversation ENGINE-ID's newest turn stands, as recorded.
The plist the first backend recording ENGINE that tells returns, or nil
\(see :recorded-turn in `drover-register-backend'): SINCE, a float time,
leaves out work started before, as by a process gone since."
  (when (and engine engine-id)
    (seq-some (lambda (backend)
                (when-let* ((function (drover-backend-property backend :recorded-turn))
                            (turn (drover-with-reporting "recorded turn"
                                    (funcall function engine-id since))))
                  (and (plistp turn) turn)))
              (drover--recording-backends engine))))

(defun drover-recorded-shell-calls (engine engine-id &optional since)
  "Return the shell commands ENGINE's conversation ENGINE-ID runs, as recorded.
Those its calls gave a timeout, as the first backend recording ENGINE
that tells returns them (see :recorded-shell-calls in
`drover-register-backend'): SINCE, a float time, leaves out commands
started before, as by a process gone since."
  (when (and engine engine-id)
    (seq-some (lambda (backend)
                (when-let* ((function (drover-backend-property backend :recorded-shell-calls)))
                  (drover-with-reporting "shell calls"
                    (funcall function engine-id since))))
              (drover--recording-backends engine))))

(defun drover-recorded-title (engine engine-id)
  "Return the title of ENGINE's conversation ENGINE-ID, as recorded, or nil.
It is the title the first backend recording ENGINE tells (see
:recorded-title in `drover-register-backend'), for a front end's record
of the conversation, whose own title, such as its buffer's name, it
stands before."
  (when (and engine engine-id)
    (seq-some (lambda (backend)
                (when-let* ((function (drover-backend-property backend :recorded-title))
                            (title (drover-with-reporting "recorded title"
                                     (funcall function engine-id))))
                  (and (stringp title) (not (string-blank-p title)) title)))
              (drover--recording-backends engine))))

(defun drover-recorded-deleted (engine engine-id title)
  "Tell the backends recording ENGINE that its conversation ENGINE-ID was deleted.
TITLE names it.  Each deletes what the engine leaves of it (see
:recorded-deleted in `drover-register-backend'): any front end deleting
a conversation deletes the same, whoever knows what remains."
  (when (and engine engine-id)
    (dolist (backend (drover--recording-backends engine))
      (when-let* ((function (drover-backend-property backend :recorded-deleted)))
        (drover-with-reporting "recorded deleted"
          (funcall function engine-id title))))))

(defun drover--note-followed (record)
  "Tell the backends recording the conversation of RECORD that the user saw it.
RECORD is a front end's record of this host, idle: its turn ended seen,
or none ran, so that once the front end lets the conversation go, its
record as recorded is not shown done for a reply the user saw there
\(see :recorded-seen in `drover-register-backend')."
  (when-let* (((eq (drover-session-status record) 'idle))
              ((null (drover-session-host record)))
              (engine (drover-session-engine record))
              (engine-id (drover-session-engine-id record))
              ((not (drover--recorded-p (drover-session-backend record)))))
    (dolist (backend (drover--recording-backends engine))
      (when-let* ((function (drover-backend-property backend :recorded-seen)))
        (drover-with-reporting "recorded seen"
          (funcall function engine-id))))))

(defun drover--live-listing ()
  "List every registered backend: return the sessions they follow.
They are as the backends tell them, not merged, those archived among
them; a conversation another backend follows is left out of those a
backend lists as its engine records them (see `drover--unshadowed')."
  (drover--unshadowed (mapcan (lambda (entry) (drover--backend-sessions (cdr entry)))
                              drover--backends)))

(defvar drover--index-busy nil
  "Non-nil while the index of sessions is made or takes changes in.
`drover-sessions' and what tells the archived ones (see
`drover--live-archived') then list the backends rather than read the
index, so that a backend asking for the sessions as drover asks for its
own neither makes the index again nor reads it half changed.")

(defun drover-sessions ()
  "Return the sessions of every registered backend, as they reported them.
A backend whose :sessions function fails contributes nothing.  These
are the sessions backends follow live, but those drover archived and
the subagents going with them (see `drover-archive-session'); see
`drover-known-sessions' for those lists show.

They come from the index (see `drover-index-sessions'), which takes in
the changes backends reported, a session at a time, as it is asked:
listing every backend made a record of each of thousands of sessions,
and timers ask for the sessions after every change.  What changes
unreported, such as a branch, shows once `drover-index-refresh' looks.
While the index is made or takes changes in, the backends are listed
instead (see `drover--index-busy').

Two front ends may show one conversation of an engine, such as an
OpenCode session both opencode.el and agent-shell show: records of
different backends with the same engine and engine identifier (see
`drover-session-engine-key') are one session, listed once.  The record
kept is that of the backend whose buffer for it the user selected last,
else that of the backend registered first."
  (if drover--index-busy
      (drover--merge-duplicates (drover--unarchived (drover--live-listing)))
    (drover-index-sessions)))

(autoload 'drover-changes-prefetch "drover-changes")

(defvar drover-changes-prefetch-function #'drover-changes-prefetch
  "Function of a list of sessions of this host whose changes to read, or nil.
`drover-prefetch' calls it with the sessions a view shows, those it may
read the changes of once their turns end (see `drover-changes').  It
must cost nothing for sessions whose changes are known or being read.")

(defun drover-prefetch (sessions &optional kinds)
  "Ask for what the records of SESSIONS lack, as KINDS say.
KINDS is a list of `details', what their backends fetch, such as the
size of a context, and `changes', what the sessions changed in all
their turns; nil asks for both.  Each backend with a :prefetch function
is given its own SESSIONS, in their order, once, for `details'; what
arrives it reports as a change.  For `changes', the sessions of this
host go to `drover-changes-prefetch-function', the others to their
backend's :prefetch-changes.  Views call it for the sessions they show,
whenever they draw, so that a detail costing a request is fetched for
those sessions alone.  A backend whose function fails is reported, the
others asked all the same."
  (let ((kinds (or kinds '(details changes)))
        (by-backend nil))
    (dolist (session sessions)
      (push session (alist-get (drover-session-backend session) by-backend)))
    (setq by-backend (nreverse by-backend))
    (when (memq 'details kinds)
      (pcase-dolist (`(,backend . ,records) by-backend)
        (when-let* ((function (drover-backend-property backend :prefetch))
                    ((functionp function)))
          (drover-with-reporting "backend prefetch"
            (funcall function (reverse records))))))
    (when (memq 'changes kinds)
      (let ((local nil))
        (pcase-dolist (`(,backend . ,records) by-backend)
          (if-let* ((function (drover-backend-property backend :prefetch-changes))
                    ((functionp function)))
              (drover-with-reporting "backend changes"
                (funcall function (reverse records)))
            (dolist (record (reverse records))
              (unless (drover-session-host record)
                (push record local)))))
        (when (and local drover-changes-prefetch-function)
          (drover-with-reporting "session changes"
            (funcall drover-changes-prefetch-function (nreverse local))))))))

(defvar drover-show-history nil
  "Non-nil when session lists show older sessions too.
Older sessions are those backends keep beyond the ones they follow, as
their :history function fetches them.  Change it with
`drover-set-show-history', which fetches them.")

(defvar drover-show-archived nil
  "Non-nil when session lists show archived sessions too.
They are those the backends' :archived functions fetch, and those
drover archived itself (see `drover-archive-session').  Change it with
`drover-set-show-archived', which fetches them.")

(defvar drover--fetched-layout nil
  "The layout of the sessions of `drover--history' and `drover--archived'.
As `drover-layout' makes it, when they were fetched.")

(defun drover--fetched-current ()
  "Forget the older and archived sessions fetched by another version of drover.
Their records, made before the files of drover were loaded anew, would
be misread; those shown are fetched again."
  (unless (drover-layout-matches-p drover--fetched-layout)
    (setq drover--fetched-layout (drover-layout 'drover-session))
    (when (or drover--history drover--archived)
      (setq drover--history nil
            drover--archived nil)
      (drover--fetched-changed)
      (drover-stale-layout "older and archived sessions")
      (when (drover-fetch-wanted-p 'history) (drover--fetch 'history nil))
      (when (drover-fetch-wanted-p 'archived) (drover--fetch 'archived nil)))))

(defun drover--fetched-sessions (kind)
  "Return the sessions fetched of KIND, `history' or `archived', still registered."
  (drover--fetched-current)
  (mapcan (lambda (entry)
            (and (assq (car entry) drover--backends)
                 (copy-sequence (cdr entry))))
          (if (eq kind 'history) drover--history drover--archived)))

(defun drover--history-sessions ()
  "Return the older sessions, of the backends still registered.
Those aged past `drover-history-days', then those fetched; the
conversations drover archived are left out."
  (drover--unarchived (append (drover--aged-sessions) (drover--fetched-sessions 'history))))

(defun drover--recorded-history-sessions ()
  "Return the older sessions the recording backends list, in their order.
They are what the :history of each backend recording conversations
answers at once (see :recorded in `drover-register-backend'): the
conversations, and the subagents a backend lists with them."
  (let ((all nil))
    (pcase-dolist (`(,_ . ,properties) drover--backends)
      (when-let* (((plist-get properties :recorded))
                  (history (plist-get properties :history))
                  ((functionp history)))
        (drover-with-reporting "backend history"
          (funcall history (lambda (sessions) (push sessions all))))))
    (apply #'append (drover--aged-sessions) (nreverse all))))

(defun drover--recorded-history (&optional sessions)
  "Return the older conversations the recording backends list, by engine key.
They are those of SESSIONS, by default what the :history of each
backend recording conversations answers at once (see
`drover--recorded-history-sessions'), as a hash table mapping each
engine key to its record; the first record wins."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (session (or sessions (drover--recorded-history-sessions)))
      (when-let* ((key (drover-session-engine-key session))
                  ((not (gethash key table))))
        (puthash key session table)))
    table))

;; Defined with drover's archive, below: special here too, else the
;; bindings below would be lexical where this file is compiled alone.
(defvar drover--archive-checking)

(defun drover-archived-sessions ()
  "Return the archived sessions lists show while `drover-show-archived' is set.
They are those the backends' :archived functions fetched, those a
backend reports among the sessions it follows with their ARCHIVED set,
and the conversations drover archived itself: the record of a backend
following one live (see `drover--live-archived'), else the record of a
backend listing it among the older conversations its engine records,
else the record drover kept of it, when its backend is still
registered.  Each has its ARCHIVED set.  The subagents going with a
conversation drover archived come with it, live or among the older
sessions those backends list (see `drover--archived-below'), their
ARCHIVED set to when it was archived, so that lists show them under it.
Records of different backends showing one conversation are merged as
`drover-sessions' merges them."
  (let ((drover--archive-checking (or drover--archive-checking t))
        (followed (make-hash-table :test #'equal))
        (own nil)
        (subagents nil)
        (native nil)
        (taken (make-hash-table :test #'equal)))
    (cl-flet ((take (session above)
                ;; A subagent going with the conversation ABOVE.
                (let ((key (drover-session-key session)))
                  (unless (gethash key taken)
                    (puthash key t taken)
                    (push (drover--mark-archived session (drover--archive-lookup above)) subagents)))))
      (pcase-dolist (`(,away . ,session) (drover--live-archived))
        (cond ((drover--archive-entry session)
               (push (drover--mark-archived session)
                     (gethash (drover-session-engine-key session) followed)))
              ((drover-session-archived session) (push session native))
              ;; Restored in the file by another Emacs, it is told
              ;; changed: see `drover--archive'.
              ((and (consp away) (drover--archive-lookup away))
               (take session away))))
      (let ((older 'unread))
        (pcase-dolist (`(,key . ,entry) (drover--archive))
          (if-let* ((records (gethash key followed)))
              (setq own (append (nreverse records) own))
            (when (eq older 'unread)
              (let ((sessions (drover--recorded-history-sessions)))
                (setq older (drover--recorded-history sessions))
                (when-let* ((below (drover--archived-below sessions)))
                  (dolist (session sessions)
                    (when-let* (((not (drover-session-archived session)))
                                (above (gethash (drover-session-key session) below)))
                      (take session above))))))
            (if-let* ((recorded (gethash key older)))
                (push (drover--mark-archived recorded) own)
              (when (assq (plist-get entry :backend) drover--backends)
                (push (drover--archive-record key entry) own)))))))
    (append (drover--merge-duplicates (nconc (nreverse own) (nreverse subagents) (nreverse native)))
            (mapcar (lambda (session)
                      (if (drover-session-archived session)
                          session
                        (let ((copy (drover-copy-record session)))
                          (setf (drover-session-archived copy) t)
                          copy)))
                    (drover--fetched-sessions 'archived)))))

(defun drover--not-seen (sessions seen)
  "Return SESSIONS but those SEEN holds, noting those kept in SEEN.
SEEN is a hash table of the keys of the sessions listed already, and of
their engine keys under (engine . KEY).  The first of several records
of one backend's session wins; records of different backends showing
one conversation are merged as `drover-sessions' merges them, and only
then is their conversation noted, so that the merge chooses among
them."
  (let ((kept (drover--merge-duplicates
               (seq-remove (lambda (session)
                             (let ((key (drover-session-key session))
                                   (engine-key (drover-session-engine-key session)))
                               (prog1 (or (gethash key seen)
                                          (and engine-key (gethash (cons 'engine engine-key) seen)))
                                 (puthash key t seen))))
                           sessions))))
    (dolist (session kept)
      (when-let* ((key (drover-session-engine-key session)))
        (puthash (cons 'engine key) t seen)))
    kept))

(defun drover-known-sessions (&optional live everything)
  "Return the sessions lists show, unsorted.
They are LIVE, the sessions `drover-sessions' returns by default; while
`drover-show-archived' is set, the archived sessions (see
`drover-archived-sessions'); while `drover-show-history' is set, the
older sessions fetched from the backends.  With EVERYTHING, the archived
and older sessions come whether lists show them or not, those fetched
as they were kept (see `drover-keep-fetched').  A live session wins
over another record of the same session, whether of its own backend or
of another one with the same engine and engine identifier, an archived
record over an older one, and the first of several records of one
backend wins.  Records of different backends showing one conversation
are merged as `drover-sessions' merges live ones."
  (let ((live (or live (drover-sessions)))
        (archived (or everything drover-show-archived))
        (history (or everything drover-show-history)))
    (if (not (or archived history))
        live
      (let ((seen (make-hash-table :test #'equal)))
        (dolist (session live)
          (puthash (drover-session-key session) t seen)
          (when-let* ((key (drover-session-engine-key session)))
            (puthash (cons 'engine key) t seen)))
        (append live
                (and archived (drover--not-seen (drover-archived-sessions) seen))
                (and history (drover--not-seen (drover--history-sessions) seen)))))))

(defun drover-visible-sessions (&optional sessions)
  "Return SESSIONS, or every session, without hidden subagents.
Subagents show as `drover-show-subagents' says: all of them, those in
the middle of a turn, or none."
  (seq-filter (lambda (session)
                (or (null (drover-session-parent session))
                    (pcase drover-show-subagents
                      ('all t)
                      ('none nil)
                      (_ (drover-session-active-p session)))))
              (or sessions (drover-sessions))))

(defun drover-surfaced-sessions (&optional sessions unfiltered)
  "Return SESSIONS, or the live sessions, that drover points the user to.
They are the sessions lists draw: those `drover-filter' keeps, under
`drover-show-subagents', every subagent of `all', those in the middle of
a turn and the way to them in `active', none in `none', but a subagent
matching the filter (see `drover-view-trees').  And every subagent
waiting for the user in a tree the filter keeps, whatever the mode and
whether it matches or not: until it is answered, its parent waits for
its result.  It is answered from the top of its tree, which lists draw
\(see `drover-attention-target').  With UNFILTERED, the filter does not
apply: every tree counts, as lists would draw them without it.  The
sessions of a host not connected, whose statuses may be past, are left
out (see `drover-session-stale').  The mode-line count and
`drover-next' offer them, `drover-select' them UNFILTERED.  They keep
their order in SESSIONS."
  (let* ((sessions (or sessions (drover-sessions)))
         (trees (drover-tree sessions))
         (filtered (and (not unfiltered) (drover-filter-active-p)))
         (view (if filtered
                   (drover--view-trees sessions trees)
                 (cons (drover-tree-visible trees) trees)))
         (shown (make-hash-table :test #'equal))
         (listed (and filtered (make-hash-table :test #'equal))))
    (dolist (session (drover-tree-sessions (car view)))
      (puthash (drover-session-key session) t shown))
    (when filtered
      ;; A tree the filter keeps keeps its top: those waiting under it
      ;; are answered there, matching or not.
      (let ((kept (make-hash-table :test #'equal)))
        (dolist (node (cdr view))
          (puthash (drover-session-key (drover-node-session node)) t kept))
        (dolist (node trees)
          (when (gethash (drover-session-key (drover-node-session node)) kept)
            (dolist (session (drover-tree-sessions (list node)))
              (puthash (drover-session-key session) t listed))))))
    (seq-filter (lambda (session)
                  (let ((key (drover-session-key session)))
                    (and (not (drover-session-stale session))
                         (or (gethash key shown)
                             (and (eq (drover-session-status session) 'waiting)
                                  (or (not filtered) (gethash key listed)))))))
                sessions)))

(defun drover-attention-sessions ()
  "Return the sessions that need the user, most urgent first.
They are those of `drover-surfaced-sessions' whose status is one of
`drover-attention-statuses': the sessions lists do not draw do not
count, whether `drover-filter' or `drover-show-subagents' hides them,
but the subagents waiting for the user in a tree the filter keeps."
  (drover-sort (seq-filter #'drover-session-attention-p (drover-surfaced-sessions))))

(defun drover--trees-holding (nodes keys)
  "Return the trees of NODES holding a session of KEYS, as a hash table.
KEYS is a hash table of session keys; the value maps each tree, at any
depth, the root or a session below it of KEYS, to t."
  (let ((holding (make-hash-table :test #'eq)))
    (cl-labels ((walk (node)
                  (let ((held (gethash (drover-session-key (drover-node-session node)) keys)))
                    (dolist (child (drover-node-children node))
                      (when (walk child)
                        (setq held t)))
                    (when held
                      (puthash node t holding))
                    held)))
      (mapc #'walk nodes))
    holding))

;; Defined with the filter's commands, below.
(defvar drover-filter)

(defun drover--view-positions (sessions keys now)
  "Return where views draw the sessions of KEYS among SESSIONS.
KEYS is a hash table of session keys.  The value is (POSITIONS
. FILTERED): POSITIONS a hash table mapping each of those among SESSIONS
to its place, from 0: the order of `drover-view-groups' at NOW, groups
in their order, trees sorted in each, every session before its
subagents, the way to a session of KEYS shown whatever
`drover-show-subagents' says, as a match of `drover-filter' shows (see
`drover-tree-visible').  The sessions the filter leaves out come after,
in the order views would draw them without it; FILTERED is the number
of places before them, those the trees the filter keeps take, every
place when no filter is set."
  (let ((positions (make-hash-table :test #'equal))
        (position -1)
        (filtered nil)
        (trees (drover-tree sessions)))
    (cl-flet ((place (nodes &optional shown)
                (let ((holding (drover--trees-holding nodes keys)))
                  (dolist (session (drover-tree-sessions
                                    (apply #'append
                                           (mapcar #'cdr
                                                   (drover-view-arrange
                                                    (drover-tree-visible
                                                     nodes (lambda (node)
                                                             (or (gethash node holding)
                                                                 (and shown (funcall shown node)))))
                                                    now)))))
                    (let ((key (drover-session-key session)))
                      (when (and (gethash key keys) (not (gethash key positions)))
                        (puthash key (cl-incf position) positions)))))))
      (when (drover-filter-active-p)
        (pcase-let ((`(,kept . ,shown) (drover--filter-trees trees drover-filter)))
          (place kept (lambda (node) (gethash (drover-session-key (drover-node-session node)) shown))))
        (setq filtered (1+ position)))
      (when (< (hash-table-count positions) (hash-table-count keys))
        (place trees)))
    (cons positions (or filtered (1+ position)))))

(defun drover-attention-target (session)
  "Return the session to visit for SESSION, a session needing the user.
That is SESSION, but for a subagent waiting for the user: the session at
the top of its tree, as the index tells it, whose buffer answers its
subagents' requests (see `drover-session-to-answer') and whose turn the
answer resumes.  A subagent whose tree the index does not hold is its
own."
  (or (and (eq (drover-session-status session) 'waiting)
           (drover-session-parent session)
           (let* ((key (drover-session-key session))
                  (root (drover-index-root key)))
             (and (not (equal root key)) (drover-index-session root))))
      session))

(defun drover-attention-cache (session &optional now)
  "Return when the prompt cache answering SESSION expires, if live at NOW.
SESSION is one `drover-next' visits; the cache is the one of the session
visited for it (see `drover-attention-target'), as lists show it (see
`drover-session-shown-cache-fraction'): a subagent waiting for the user
has the cache of the top of its tree, which its answer reuses, another
subagent none.  NOW defaults to the current time; nil when no cache
lives then."
  (let ((target (drover-attention-target session)))
    (and (drover-session-shown-cache-fraction target now)
         (drover-session-cache-expires target))))

(defun drover-visit-order (sessions &optional now)
  "Return SESSIONS in the order `drover-next' visits them.
First come sessions with a live buffer, shown or not, then those
without one (see `drover-session-buffer').  Both tiers use the same
order: live prompt caches at NOW, soonest to expire first, then list
order, whether a session needs the user or is idle.  NOW defaults to
the current time.  A subagent waiting for the user takes the buffer and
cache of the top of its tree (see `drover-attention-target').  A cache
is live as lists show it (see `drover-attention-cache').  Within each
tier, equal cache expiries follow list order, as sessions without a
cache do.
List order is the order lists draw them (see `drover-view-groups'),
as `drover-group-by' groups them and `drover-sort-by' sorts them, each
subagent under its parent: a subagent lists hide comes in the place
they would draw it, its tree ranking as it would rank with it shown,
and a session `drover-filter' leaves out after those it keeps, in the
order lists would draw it without the filter (see
`drover--view-positions').  But a subagent waiting for the user that the
filter leaves out of a tree it keeps comes in the place of the top of
that tree, which is visited for it (see `drover-attention-target'): its
tree ranks as lists draw it, without it."
  (when sessions
    (let ((now (or now (float-time)))
          (keys (make-hash-table :test #'equal))
          (targets (make-hash-table :test #'eq)))
      (dolist (session sessions)
        (puthash (drover-session-key session) t keys)
        (let ((target (drover-attention-target session)))
          (unless (eq target session)
            (puthash session (drover-session-key target) targets)
            (puthash (drover-session-key target) t keys))))
      (pcase-let* ((`(,positions . ,filtered)
                    (drover--view-positions (drover--listed-sessions) keys now))
                   (keyed (mapcar (lambda (session)
                                    (let* ((expires (drover-attention-cache session now))
                                           (own (gethash (drover-session-key session) positions))
                                           (target (gethash session targets))
                                           (stand-in (and target own (>= own filtered)
                                                          (gethash target positions))))
                                      (list session
                                            (if (drover-session-buffer (drover-attention-target session)) 0 1)
                                            expires
                                            (cond ((and stand-in (< stand-in filtered)) stand-in)
                                                  (own)
                                                  (t most-positive-fixnum)))))
                                  sessions)))
        ;; `sort' is stable: sessions lists do not draw keep the order of
        ;; SESSIONS.
        (mapcar #'car
                (sort keyed
                      (pcase-lambda (`(,_ ,buffer-a ,expires-a ,position-a)
                                     `(,_ ,buffer-b ,expires-b ,position-b))
                        (cond ((/= buffer-a buffer-b) (< buffer-a buffer-b))
                              ((and expires-a expires-b (/= expires-a expires-b))
                               (< expires-a expires-b))
                              ((and expires-a (not expires-b)) t)
                              ((and expires-b (not expires-a)) nil)
                              (t (< position-a position-b))))))))))

(defun drover-attention-order (sessions &optional now)
  "Return SESSIONS, sessions needing the user, in the order to visit them.
That is their order in `drover-visit-order' at NOW, the current time by
default: sessions with a live buffer first, then those without one.
Within each tier, live caches come first, soonest to expire first,
then the others in list order.  Equal expiries follow list order too.
The mode line's tooltip and `drover-select' use this order."
  (drover-visit-order sessions now))

(defun drover-find (backend id)
  "Return the session ID of BACKEND, or nil.
A live session is preferred, whether or not drover archived it; while
`drover-show-archived' is set, an archived session of BACKEND is found
too, and while `drover-show-history' is set, an older one.  The record
is BACKEND's own, even when `drover-sessions' lists the session through
another backend showing the same conversation; one drover archived has
its ARCHIVED set."
  (cl-flet ((find (sessions)
              (seq-find (lambda (session)
                          (and (eq (drover-session-backend session) backend)
                               (equal (drover-session-id session) id)))
                        sessions)))
    (when-let* ((session (or (when-let* ((properties (alist-get backend drover--backends)))
                               (if (functionp (plist-get properties :session))
                                   (drover--backend-session properties id)
                                 (find (drover--backend-sessions properties))))
                             (and drover-show-archived
                                  (find (drover-archived-sessions)))
                             (and drover-show-history
                                  (or (drover--aged-session backend id)
                                      (find (and (assq backend drover--backends)
                                                 (progn (drover--fetched-current)
                                                        (alist-get backend drover--history)))))))))
      (drover--mark-archived session))))

(defun drover-find-archived (backend id)
  "Return the session ID of BACKEND, archived or not, or nil.
As `drover-find', and else, for a session its backend archived itself,
the record that backend still holds of it (see :archived-session in
`drover-register-backend'): for following a session once archived, as
its turn goes on, whether or not lists show archived sessions."
  (or (drover-find backend id)
      (when-let* ((function (drover-backend-property backend :archived-session))
                  ((functionp function)))
        (drover-with-reporting "archived session"
          (funcall function id)))))

(defun drover-find-engine-session (engine engine-id)
  "Return a session of ENGINE whose engine identifier is ENGINE-ID, or nil.
It may be of any backend: the one `drover-sessions' lists, which is
that of a backend with a live buffer for it when there is one.  While
`drover-show-history' is set, an older session is found too, after
the live ones."
  (when (and engine engine-id)
    (let ((key (cons engine engine-id)))
      (seq-find (lambda (session) (equal (drover-session-engine-key session) key))
                (drover-known-sessions)))))

(defun drover-buffer-session (buffer)
  "Return the session BUFFER belongs to, or nil.
It is the session at point in BUFFER (see
`drover-session-at-point-function'), nil for a dead buffer or one that
tells no session."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (drover-session-at-point t))))

(defvar drover-shown-session-functions nil
  "Functions of a buffer returning the session it shows, or nil.
For a buffer showing a session without being its own, which tells none
through `drover-session-at-point-function', as the viewport agent-shell
shows a shell in.  Each is called with a buffer telling no session of
its own, so it must cost no more than a look at that buffer.")

(defun drover-shown-session (buffer)
  "Return the session BUFFER shows, or nil.
The session BUFFER belongs to (see `drover-buffer-session'), unless it
lists sessions, whose session at point is only where its point is;
else the one a front end tells BUFFER shows (see
`drover-shown-session-functions')."
  (when (buffer-live-p buffer)
    (if (buffer-local-value 'drover-session-at-point-function buffer)
        (with-current-buffer buffer
          (and (not (drover-session-list-p))
               (drover-session-at-point t)))
      (seq-some (lambda (function)
                  (drover-with-reporting "session shown"
                    (funcall function buffer)))
                drover-shown-session-functions))))

(defun drover-parent (session)
  "Return the parent session of SESSION, a subagent, or nil.
It is nil too when the parent is not among the sessions."
  (when-let* ((parent (drover-session-parent session)))
    (drover-find (drover-session-backend session) parent)))

(defun drover-subagents (session &optional sessions)
  "Return the sessions of the subagents of SESSION, most urgent first.
They are taken from SESSIONS, by default those lists show (see
`drover-known-sessions')."
  (let ((backend (drover-session-backend session))
        (id (drover-session-id session)))
    (drover-sort (seq-filter (lambda (candidate)
                               (and (eq (drover-session-backend candidate) backend)
                                    (equal (drover-session-parent candidate) id)
                                    (not (equal (drover-session-id candidate) id))))
                             (or sessions (drover-known-sessions))))))

;;;; Changes

(defvar drover-changed-hook nil
  "Hook run once backends stop reporting changes for `drover-refresh-delay'.
It also runs at once when view settings change, through
`drover-view-settings-changed': views redraw from it.  While it runs,
`drover-changed-sessions' tells which sessions changed.")

(defvar drover-changed-sessions t
  "The sessions that changed, while `drover-changed-hook' runs.
A list of the keys of the sessions whose records changed, appeared or
went, or whose place among the trees of sessions changed (see
`drover-index-parent'), as `drover-index' has them now; or t when
anything may have changed, such as view settings or the sessions of a
backend drover could not follow one by one, and views draw everything
anew.  A key may be listed though its record is the same: a backend
reports a session whose buffer opened or closed, which its record does
not tell.")

(defvar drover--change-timer nil
  "Timer running `drover-changed-hook'.")

(defvar drover--changed-keys nil
  "Keys of the sessions reported changed since the hook last ran.")

(defvar drover--changed-backends nil
  "Backends reported changed, without a session, since the hook last ran.")

(defvar drover--sessions-generation 0
  "A count that grows whenever the sessions drover knows may have changed.
A change reported (`drover-backend-changed', `drover-views-changed') or
found by `drover-index-refresh' increments it before the hook runs, so
what is made of the sessions holds while the count is the same.")

(defvar drover--changed-all nil
  "Non-nil when views must draw everything anew the next time the hook runs.")

(defvar drover--changed-applied nil
  "What the index took in of the changes reported since the hook last ran.
Keys, or t, as `drover-changed-sessions' tells them: a view drawing
before the hook runs brings the index up to date first (see
`drover-index'), and the hook then tells what changed all the same.")

(defun drover--apply-changed ()
  "Bring the index up to date with the changes reported, noting what changed.
See `drover--changed-applied'."
  (when (or drover--changed-keys drover--changed-backends)
    (let ((keys (nreverse drover--changed-keys))
          (backends (nreverse drover--changed-backends)))
      (setq drover--changed-keys nil
            drover--changed-backends nil)
      (let ((changed (drover--index-apply keys backends)))
        (setq drover--changed-applied
              (if (or (eq changed t) (eq drover--changed-applied t))
                  t
                (append drover--changed-applied changed)))))))

(defvar drover--index)

(defun drover--run-changed ()
  "Bring the index up to date, then run `drover-changed-hook'.
It runs from a timer: an error is reported briefly (see
`drover-with-reporting'), and stops neither the hook's other functions
nor the next changes.  The index failing to take the changes in is
dropped, and views draw everything anew from an index made again."
  (setq drover--change-timer nil)
  (unless (drover-with-reporting "index of sessions"
            (let ((drover--archive-checking t))
              (drover--apply-changed))
            t)
    (setq drover--index nil
          drover--changed-all t))
  ;; A session may have learnt its conversation.
  (drover--notices-rekey-waiting)
  (let ((drover--archive-checking t)
        (drover-changed-sessions (if drover--changed-all
                                     t
                                   (if (listp drover--changed-applied)
                                       (delete-dups drover--changed-applied)
                                     t))))
    (setq drover--changed-applied nil
          drover--changed-all nil)
    (drover-run-hook-reporting 'drover-changed-hook)))

(defun drover--schedule-changed ()
  "Run `drover-changed-hook' after `drover-refresh-delay' seconds of quiet.
The sessions may have changed from now on: `drover--sessions-generation'
grows at once, not when the hook runs."
  (cl-incf drover--sessions-generation)
  (when (timerp drover--change-timer)
    (cancel-timer drover--change-timer))
  (setq drover--change-timer
        (run-at-time drover-refresh-delay nil #'drover--run-changed)))

(defun drover-backend-changed (&optional backend id)
  "Note that sessions of BACKEND changed: session ID, or any of them.
`drover-changed-hook' runs after `drover-refresh-delay' seconds without
another change.  A change of session ID costs drover the backend's
:session for ID alone, when the backend has one; a change of BACKEND
without ID, listing all its sessions anew.  Without BACKEND either,
views draw everything anew."
  (cond ((and backend id) (push (cons backend id) drover--changed-keys))
        (backend (push backend drover--changed-backends))
        (t (setq drover--changed-all t
                 drover--changed-backends (append (drover-backends) drover--changed-backends))))
  (drover--schedule-changed))

(defun drover-views-changed (keys)
  "Have views draw the sessions KEYS again, their records the same.
For what views show of sessions besides their records, such as the
usage their engines recorded (`drover-usage'): `drover-changed-hook'
runs as for a change backends report, KEYS among the sessions changed."
  (when keys
    (setq drover--changed-applied (if (eq drover--changed-applied t)
                                      t
                                    (append keys drover--changed-applied)))
    (drover--schedule-changed)))

(defun drover-changed-now ()
  "Run a pending `drover-changed-hook' at once."
  (when (timerp drover--change-timer)
    (cancel-timer drover--change-timer)
    (drover--run-changed)))

;;;; The index of sessions

;; Listing every session costs a record per session, and views used to
;; list them on every change: with thousands of sessions, a change cost
;; tens of milliseconds before anything was drawn.  The index keeps the
;; records `drover-sessions' would list, and the trees they make,
;; current through what backends report: a change of one session costs
;; its backend's :session for it, and tells views which sessions
;; changed (`drover-changed-sessions'), so that they draw only those.

(defvar drover-history-days)

(cl-defstruct (drover--index (:constructor drover--index-make)
                             (:copier nil))
  "The live sessions, kept current as backends report changes.
Those listed are its records; those left out as archived it holds."
  ;; First, whatever the version: see `drover-layout-current-p'.
  (stamp (drover-layout 'drover--index 'drover-session)
         :documentation "The layouts of the types it was made of, as `drover-layout' tells them.")
  (records (make-hash-table :test #'equal)
           :documentation "Copies of the records listed, by key: unarchived, not merged.")
  (held (make-hash-table :test #'equal)
        :documentation "The live sessions left out as archived, by key, as (AWAY . RECORD).
AWAY is what `drover--index-away' tells, RECORD a copy of the record.")
  (serials (make-hash-table :test #'equal)
           :documentation "When each key came to be listed, or held, a number, for the listing order.")
  (serial 0 :documentation "The last serial number given.")
  (engines (make-hash-table :test #'equal)
           :documentation "Keys of the records of each engine key.")
  (held-engines (make-hash-table :test #'equal)
                :documentation "Keys of the sessions held of each engine key.")
  (shared 0 :documentation "How many engine keys have several records, to merge.")
  (parents (make-hash-table :test #'equal)
           :documentation "The key of the parent of each session that has one listed.")
  (children (make-hash-table :test #'equal)
            :documentation "The keys of the subagents of each session that has some.")
  (claims (make-hash-table :test #'equal)
          :documentation "Keys of the sessions, listed or held, naming each (BACKEND . ID) their parent.")
  (engine-claims (make-hash-table :test #'equal)
                 :documentation "Keys of the sessions, listed or held, whose parent may be each engine key.")
  (pending nil :documentation "Engine keys whose followers changed, for recorded backends to look at again.
See `drover--index-settle'.")
  (unjudged nil :documentation "Keys whose parents changed, to look for in the archive again.
See `drover--index-judge'.")
  (cyclic nil :documentation "Non-nil when parents form a cycle.")
  (history-days drover-history-days
                :documentation "The `drover-history-days' its records were aged by."))

(drover-note-layout 'drover--index)

(defvar drover--index nil
  "The index of the live sessions, or nil until a view asks for it.")

(defun drover--index-current ()
  "Return the index of the live sessions, or nil when there is none to follow.
An index made by another version of drover, before its files were
loaded anew, is dropped, and so is one whose records were aged by
another `drover-history-days': views then draw everything anew, from an
index made again."
  (when drover--index
    (let ((stale (cond ((not (drover-layout-current-p drover--index 'drover--index)) 'layout)
                       ((not (eql (drover--index-history-days drover--index) drover-history-days))
                        'history))))
      (if (not stale)
          drover--index
        (setq drover--index nil
              drover--changed-all t)
        (when (eq stale 'layout)
          (drover-stale-layout "index of sessions"))
        (drover--schedule-changed)
        nil))))

(defun drover--index-record (index key)
  "Return the record of the session KEY in INDEX, listed or held, or nil."
  (or (gethash key (drover--index-records index))
      (cdr (gethash key (drover--index-held index)))))

(defun drover--index-map (function index)
  "Call FUNCTION with the key and the record of every session of INDEX.
Those it lists, then those it holds."
  (maphash function (drover--index-records index))
  (maphash (lambda (key entry) (funcall function key (cdr entry))) (drover--index-held index)))

(defun drover--index-ordered (index entries &optional record)
  "Return ENTRIES, sessions of INDEX, in the order they came to be there.
RECORD is a function returning the record of an entry, by default the
entry itself.  ENTRIES are sorted in place."
  (let ((serials (drover--index-serials index)))
    (sort entries
          :key (lambda (entry)
                 (gethash (drover-session-key (if record (funcall record entry) entry)) serials))
          :in-place t)))

(defun drover--index-away (index record)
  "Return how RECORD is archived, or nil when it is not: INDEX then lists it.
It is t when its backend or drover archived it, else the engine key of
the conversation drover archived it goes with (see
`drover--archived-above'), its parents looked for in INDEX."
  (or (drover-session-archived-p record)
      (drover--archived-above record (lambda (session) (drover--index-parent-record session index)))))

(defun drover--index-below (index keys)
  "Return KEYS and those of the sessions below them in INDEX, at any depth.
A subagent is found by its claim on its parent, whether INDEX lists
either, holds it, or knows no such parent: by the parent's key, else
through the subagent's engine."
  (let ((claims (drover--index-claims index))
        (engine-claims (drover--index-engine-claims index))
        (seen (make-hash-table :test #'equal))
        (stack nil)
        (below nil))
    (cl-flet ((add (keys)
                (dolist (key keys)
                  (unless (gethash key seen)
                    (puthash key t seen)
                    (push key stack)))))
      (add keys)
      (while stack
        (let* ((key (pop stack))
               (record (drover--index-record index key)))
          (push key below)
          (add (gethash key claims))
          (when-let* ((engine-key (and record (drover-session-engine-key record))))
            (add (gethash engine-key engine-claims))))))
    (nreverse below)))

(defun drover--index-going (index engine-key)
  "Return the keys of the sessions archiving the conversation ENGINE-KEY takes.
They are those of INDEX showing it, and the subagents below it, at any
depth: those INDEX lists leave as drover archives the conversation, and
those it holds come back as drover restores it or as it is deleted."
  (drover--index-below index (append (gethash engine-key (drover--index-engines index))
                                     (gethash engine-key (drover--index-held-engines index))
                                     (gethash engine-key (drover--index-engine-claims index)))))

(defun drover--index-resolve (index key record)
  "Return the key of the listed parent of RECORD, of KEY, in INDEX, or nil.
It is found as `drover-tree' finds it: by RECORD's backend, else
through RECORD's engine."
  (when-let* ((parent-id (drover-session-parent record)))
    (let* ((own (cons (drover-session-backend record) parent-id))
           (parent (if (gethash own (drover--index-records index))
                       own
                     (when-let* ((engine (drover-session-engine record)))
                       (car (gethash (cons engine parent-id) (drover--index-engines index)))))))
      (and parent (not (equal parent key)) parent))))

(defun drover--index-file (index key record &optional out)
  "File RECORD, of KEY, in INDEX's tables of engines and claims.
With OUT non-nil, take it out of them instead."
  (let ((engine-key (drover-session-engine-key record))
        (parent (drover-session-parent record)))
    (when engine-key
      (let* ((engines (drover--index-engines index))
             (before (cdr (gethash engine-key engines)))
             (after (cdr (drover--index-file-key engines engine-key key out))))
        (cond ((and after (not before)) (cl-incf (drover--index-shared index)))
              ((and before (not after)) (cl-decf (drover--index-shared index))))))
    (drover--index-claim index key record parent out)))

(defun drover--index-file-key (table table-key key out)
  "Add KEY to the keys TABLE holds of TABLE-KEY; with OUT non-nil, remove it.
Return the keys left there."
  (let* ((filed (gethash table-key table))
         (keys (if out (delete key filed) (cons key filed))))
    (if keys (puthash table-key keys table) (remhash table-key table))
    keys))

(defun drover--index-claim (index key record parent &optional out)
  "File in INDEX that RECORD, of KEY, names PARENT, nil for none, its parent.
With OUT non-nil, that it does no longer."
  (when parent
    (drover--index-file-key (drover--index-claims index) (cons (drover-session-backend record) parent) key out)
    (when-let* ((engine (drover-session-engine record)))
      (drover--index-file-key (drover--index-engine-claims index) (cons engine parent) key out))))

(defun drover--index-link (index key parent)
  "Make PARENT the parent of KEY in INDEX, nil for none.
Return the keys whose place changed: KEY and its parents, before and
after, or nil when its parent stays."
  (let ((before (gethash key (drover--index-parents index)))
        (children (drover--index-children index)))
    (unless (equal before parent)
      (when before
        (let ((siblings (delete key (gethash before children))))
          (if siblings (puthash before siblings children) (remhash before children))))
      (if parent
          (progn (puthash key parent (drover--index-parents index))
                 (push key (gethash parent children)))
        (remhash key (drover--index-parents index)))
      (delq nil (list key before parent)))))

(defun drover--index-cycle-p (index key)
  "Return non-nil when following the parents of KEY in INDEX comes back to it."
  (let ((parents (drover--index-parents index))
        (seen (list key))
        (current key)
        (cycle nil))
    (while (and (not cycle) (setq current (gethash current parents)))
      (if (member current seen)
          (setq cycle t)
        (push current seen)))
    cycle))

(defun drover--index-put (index key record)
  "Make RECORD, as listed, the record of KEY in INDEX; nil removes it.
Return the keys whose place among the trees changed."
  (let* ((records (drover--index-records index))
         (old (gethash key records))
         (moved nil))
    (when old
      (drover--index-file index key old t))
    (drover--note-activity key record)
    (if record
        (progn
          (puthash key record records)
          (drover--index-file index key record)
          (drover--note-followed record))
      (remhash key records))
    ;; Sessions naming KEY their parent, directly or through its
    ;; engine, find it or lose it as it comes, goes or changes engine.
    (let ((claimants (and (or (not (eq (null old) (null record)))
                              (not (equal (and old (drover-session-engine-key old))
                                          (and record (drover-session-engine-key record)))))
                          (append (gethash key (drover--index-claims index))
                                  (and old (drover-session-engine-key old)
                                       (gethash (drover-session-engine-key old)
                                                (drover--index-engine-claims index)))
                                  (and record (drover-session-engine-key record)
                                       (gethash (drover-session-engine-key record)
                                                (drover--index-engine-claims index)))))))
      (dolist (claimant (delete-dups (cons key claimants)))
        (let* ((claimant-record (gethash claimant records))
               (parent (and claimant-record (drover--index-resolve index claimant claimant-record)))
               (changed (drover--index-link index claimant parent)))
          (when changed
            (setq moved (append changed moved))
            (when (and parent (drover--index-cycle-p index claimant))
              (setf (drover--index-cyclic index) t))))))
    (unless record
      ;; Its subagents found it through their claims, now gone.
      (remhash key (drover--index-children index)))
    moved))

(defun drover--index-hold (index key record away)
  "Have INDEX hold RECORD, of KEY, archived as AWAY tells; nil for none.
See `drover--index-away'."
  (let* ((held (drover--index-held index))
         (engines (drover--index-held-engines index))
         (old (gethash key held)))
    (unless (and (equal away (car old))
                 (equal-including-properties record (cdr old)))
      (cl-flet ((file (record out)
                  (when-let* ((engine-key (drover-session-engine-key record)))
                    (drover--index-file-key engines engine-key key out))
                  (drover--index-claim index key record (drover-session-parent record) out)))
        (when old
          (file (cdr old) t))
        (if (not record)
            (remhash key held)
          (puthash key (cons away (drover-copy-record record)) held)
          (file record nil))))))

(defun drover--index-place (index key record &optional reported)
  "Take RECORD, what its backend tells of the session KEY, or nil, into INDEX.
INDEX lists it, holds it when archived (see `drover--index-away'), or
leaves it out, when a front end follows its conversation (see
`drover--index-admit').  Return nil when what INDEX lists of KEY stays,
unless REPORTED is non-nil, else (t . MOVED), MOVED the keys whose
place among the trees changed."
  (let* ((before (drover--index-record index key))
         (old (gethash key (drover--index-records index)))
         (record (drover--index-admit index record))
         (away (and record (drover--index-away index record)))
         (listed (and (not away) record))
         (serials (drover--index-serials index))
         (placed nil))
    ;; Out of where it was first: both file its claims in the same tables.
    (when listed
      (drover--index-hold index key nil nil))
    (when (or reported (not (equal-including-properties listed old)))
      (setq placed (cons t (drover--index-put index key (and listed (drover-copy-record listed))))))
    (unless listed
      (drover--index-hold index key record away))
    ;; Archived or restored, it comes after those that stayed.
    (cond ((not record) (remhash key serials))
          ((or (not (gethash key serials)) (not (eq (null old) (null listed))))
           (puthash key (cl-incf (drover--index-serial index)) serials)))
    (drover--index-note-placed index key before record)
    placed))

(defun drover--index-note-placed (index key before after)
  "Note in INDEX what the session KEY going from BEFORE to AFTER may change.
They are its records, listed or held, or nil."
  (let ((engine-before (and before (drover-session-engine-key before)))
        (engine-after (and after (drover-session-engine-key after))))
    ;; A conversation followed, or no longer, is told by the backends
    ;; recording it no longer, or again: `drover--index-settle' looks.
    (unless (or (equal engine-before engine-after) (drover--recorded-p (car key)))
      (dolist (engine-key (list engine-before engine-after))
        (when (and engine-key (drover--recording-backends (car engine-key)))
          (push engine-key (drover--index-pending index)))))
    ;; The sessions below it find another conversation above them, or
    ;; none: `drover--index-judge' looks.
    (when (and (drover--archive)
               (not (and before after
                         (equal engine-before engine-after)
                         (equal (drover-session-parent before) (drover-session-parent after)))))
      (dolist (claimants (list (gethash key (drover--index-claims index))
                               (and engine-before
                                    (gethash engine-before (drover--index-engine-claims index)))
                               (and engine-after
                                    (gethash engine-after (drover--index-engine-claims index)))))
        (dolist (claimant claimants)
          (push claimant (drover--index-unjudged index)))))))

(defun drover--index-followed-p (index engine-key)
  "Return non-nil when a front end follows the conversation ENGINE-KEY in INDEX.
That is a backend not recording conversations (see :recorded in
`drover-register-backend'), its session listed or held."
  (cl-flet ((follows (key) (not (drover--recorded-p (car key)))))
    (or (seq-some #'follows (gethash engine-key (drover--index-engines index)))
        (seq-some #'follows (gethash engine-key (drover--index-held-engines index))))))

(defun drover--index-admit (index record)
  "Return RECORD unless a front end follows its conversation in INDEX.
Only the record of a backend listing conversations as their engine
records them gives way (see :recorded in `drover-register-backend')."
  (and record
       (not (and (drover--recorded-p (drover-session-backend record))
                 (drover--index-followed-p index (drover-session-engine-key record))))
       record))

(defun drover--index-settle (index)
  "Look again at the conversations whose followers changed in INDEX.
A backend recording one tells it once no other backend follows it, and
no longer while one does.  Return (CHANGED . MOVED), as
`drover--index-relist' does."
  (let ((changed nil)
        (moved nil))
    (dolist (engine-key (delete-dups (cl-shiftf (drover--index-pending index) nil)))
      (dolist (backend (drover--recording-backends (car engine-key)))
        (let* ((key (cons backend (cdr engine-key)))
               (properties (alist-get backend drover--backends))
               (placed (drover--index-place
                        index key (and (functionp (plist-get properties :session))
                                       (drover--backend-session properties (cdr engine-key))))))
          (when placed
            (push key changed)
            (setq moved (append (cdr placed) moved))))))
    (cons changed moved)))

(defun drover--index-judge (index)
  "List or hold again the sessions below those whose parents changed in INDEX.
A session that came, went, or changed its parent or its conversation
may bring the subagents below it under a conversation drover archived,
or out from under one.  Return (CHANGED . MOVED), as
`drover--index-relist' does."
  (let ((changed nil)
        (moved nil))
    (when-let* ((unjudged (cl-shiftf (drover--index-unjudged index) nil)))
      (dolist (key (drover--index-below index unjudged))
        (when-let* ((record (drover--index-record index key))
                    ((not (equal (drover--index-away index record)
                                 (car (gethash key (drover--index-held index))))))
                    (placed (drover--index-place index key record)))
          (push key changed)
          (setq moved (append (cdr placed) moved)))))
    (cons changed moved)))

(defun drover--index-build ()
  "Return a new index of the sessions `drover-sessions' lists, before merging.
It holds those left out as archived.  The times sessions sort by are
noted anew, from those noted before, which a session listed again keeps
while its activity stays near them."
  (let* ((drover--index-busy t)
         (drover--archive-checking (or drover--archive-checking t))
         (index (drover--index-make))
         (times (make-hash-table :test #'equal))
         (listed nil)
         (sessions (drover--live-listing))
         (below (drover--archived-below sessions)))
    (dolist (record sessions)
      (let ((key (drover-session-key record)))
        ;; The first of several records of one key wins.
        (unless (drover--index-record index key)
          (puthash key (cl-incf (drover--index-serial index)) (drover--index-serials index))
          (if-let* ((away (drover--away record below)))
              (drover--index-hold index key record away)
            (puthash key (drover-copy-record record) (drover--index-records index))
            (drover--index-file index key record)
            (drover--note-followed record)
            (drover--note-activity key record times)
            (push key listed)))))
    (setq drover--activity-times times)
    (dolist (key listed)
      (drover--index-link index key (drover--index-resolve
                                     index key (gethash key (drover--index-records index)))))
    (setf (drover--index-cyclic index)
          (seq-some (lambda (key) (drover--index-cycle-p index key)) listed))
    index))

(defun drover--index-relist (index backend)
  "List the sessions of BACKEND anew into INDEX, as they differ from its records.
Return (CHANGED . MOVED): the keys whose records changed, came or went,
and those whose place among the trees changed.  The sessions of a
backend no longer registered go."
  (let* ((properties (alist-get backend drover--backends))
         (fresh (make-hash-table :test #'equal))
         (order nil)
         (gone nil)
         (changed nil)
         (moved nil))
    (dolist (record (and properties (drover--backend-sessions properties)))
      (let ((key (drover-session-key record)))
        (unless (gethash key fresh)
          (puthash key record fresh)
          (push key order))))
    (drover--index-map (lambda (key _)
                         (when (and (eq (car key) backend) (not (gethash key fresh)))
                           (push key gone)))
                       index)
    (dolist (key (nconc gone (nreverse order)))
      (when-let* ((placed (drover--index-place index key (gethash key fresh))))
        (push key changed)
        (setq moved (append (cdr placed) moved))))
    (cons changed moved)))

(defun drover--index-followers (index keys)
  "Return the keys of the sessions following the conversations of KEYS in INDEX.
Those of KEYS of a backend recording conversations (see :recorded in
`drover-register-backend') may be followed by front ends, whose records
take the times of the conversation as recorded (see
`drover-followed-times'): their sessions with the engine key of one."
  (let ((followers nil))
    (dolist (key keys)
      (dolist (engine (plist-get (alist-get (car key) drover--backends) :recorded))
        (dolist (follower (gethash (cons engine (cdr key)) (drover--index-engines index)))
          (unless (drover--recorded-p (car follower))
            (push follower followers)))))
    (nreverse followers)))

(defun drover--index-take (index keys backends)
  "Bring INDEX up to date with the sessions KEYS and BACKENDS reported.
Each key is looked up with its backend's :session, or its backend is
listed anew when it has none, as BACKENDS are; so are the sessions
following a conversation of KEYS as recorded (see
`drover--index-followers').  Return (CHANGED . MOVED), as
`drover--index-relist' does, CHANGED in the order taken."
  (let ((drover--index-busy t)
        (drover--archive-checking (or drover--archive-checking t))
        (relist (delete-dups (copy-sequence backends)))
        (changed nil)
        (moved nil))
    (dolist (key (delete-dups (append keys (drover--index-followers index keys))))
      (let* ((properties (alist-get (car key) drover--backends))
             (function (plist-get properties :session)))
        (if (and properties (not (functionp function)))
            (progn (cl-pushnew (car key) relist)
                   ;; Reported, it may have changed what its record
                   ;; does not tell, as its buffer.
                   (push key changed))
          (pcase (if properties
                     (condition-case err
                         (list (drover--age-one (car key) (cdr key)
                                                (drover--bound-record (funcall function (cdr key)))))
                       ((debug error) (drover-report-failure "backend session" err) 'failed))
                   (list nil))
            ('failed (cl-pushnew (car key) relist))
            (`(,record)
             (push key changed)
             (setq moved (append (cdr (drover--index-place index key record t)) moved)))))))
    (cl-flet ((also (taken)
                (setq changed (append (car taken) changed)
                      moved (append (cdr taken) moved))))
      (dolist (backend relist)
        (also (drover--index-relist index backend)))
      (also (drover--index-settle index))
      (also (drover--index-judge index)))
    (cons (nreverse changed) moved)))

(defun drover--index-changes (index changed moved)
  "Return what views must draw of INDEX, CHANGED and MOVED keys taken in.
That is those keys, or t when views must draw everything anew: while
records of several backends make one session, to merge, or while
parents form a cycle, which drops the index."
  (cond ((drover--index-cyclic index)
         ;; A cycle is rare: lists rebuild the index rather than follow it.
         (setq drover--index nil)
         t)
        ((> (drover--index-shared index) 0) t)
        (t (delete-dups (append changed moved)))))

(defun drover--index-apply (keys backends)
  "Bring the index up to date with the sessions KEYS and BACKENDS reported.
Each key is looked up with its backend's :session, or its backend is
listed anew when it has none, as BACKENDS are.  Return the keys whose
records or places changed, or t when views must draw everything anew:
without an index, or while records of several backends make one
session, to merge, or while parents form a cycle."
  (if (not (drover--index-current))
      t
    (pcase-let ((`(,changed . ,moved) (drover--index-take drover--index keys backends)))
      (drover--index-changes drover--index changed moved))))

(defun drover-index ()
  "Return the index of the live sessions, made if needed.
Views use it to draw only what changed, as `drover-changed-sessions'
tells it while `drover-changed-hook' runs."
  (let ((drover--archive-checking (or drover--archive-checking t)))
    (when (drover--index-current)
      (drover--apply-changed))
    ;; Taking changes in drops an index whose parents came to form a cycle.
    (unless drover--index
      (setq drover--index (drover--index-build))))
  drover--index)

(defun drover-index-incremental-p ()
  "Return non-nil when views may follow the index session by session.
They may not while records of several backends make one session, which
`drover-sessions' merges by the buffers the user selected last, nor
while parents form a cycle."
  (let ((index (drover-index)))
    (and (zerop (drover--index-shared index))
         (not (drover--index-cyclic index)))))

(defun drover-index-sessions ()
  "Return the sessions `drover-sessions' would list, from the index.
They come in the order the index first listed them, merged when
records of several backends make one session."
  (let* ((index (drover-index))
         (sessions nil))
    (maphash (lambda (_ record) (push record sessions)) (drover--index-records index))
    (setq sessions (drover--index-ordered index sessions))
    (if (> (drover--index-shared index) 0)
        (drover--merge-duplicates sessions)
      sessions)))

(defun drover--live-sessions ()
  "Return the sessions every registered backend follows, as they reported them.
They are those `drover--live-listing' lists, from the index, which lists
or holds each (see `drover--index-place')."
  (if drover--index-busy
      (drover--live-listing)
    (let ((index (drover-index))
          (sessions nil))
      (drover--index-map (lambda (_ record) (push record sessions)) index)
      (drover--index-ordered index sessions))))

(defun drover--live-archived ()
  "Return the archived sessions among `drover--live-sessions', as (AWAY . RECORD).
AWAY tells how each is archived (see `drover--away').  They come from
the index, which holds them: every change of a session had each backend
list its sessions again, only to find these."
  (if (not drover--index-busy)
      (let ((index (drover-index))
            (held nil))
        (maphash (lambda (_ entry) (push entry held)) (drover--index-held index))
        (drover--index-ordered index held #'cdr))
    (let* ((drover--archive-checking (or drover--archive-checking t))
           (live (drover--live-listing))
           (below (drover--archived-below live)))
      (seq-keep (lambda (session)
                  (when-let* ((away (drover--away session below)))
                    (cons away session)))
                live))))

(defun drover--listed-sessions ()
  "Return the live sessions lists draw, in the order they take them.
They are those of `drover-sessions' and, while older or archived
sessions show, those of `drover-known-sessions'.  Lists of the live
sessions alone take them in the order of the index, which places the
trees that rank alike (see `drover-index-sessions'); the records are
the backends' own, as `drover-surfaced-sessions' reads them."
  (if (or drover-show-history drover-show-archived)
      (drover-known-sessions)
    (let ((serials (drover--index-serials (drover-index))))
      (sort (drover-sessions)
            :key (lambda (session)
                   (gethash (drover-session-key session) serials most-positive-fixnum))))))

(defun drover-index-session (key)
  "Return the record of the session whose key is KEY in the index, or nil."
  (gethash key (drover--index-records (drover-index))))

(defun drover-index-serial (key)
  "Return the place of the session KEY in the order of the index, a number, or nil.
Sessions first listed earlier have lower numbers, as
`drover-index-sessions' orders them."
  (gethash key (drover--index-serials (drover-index))))

(defun drover-index-parent (key)
  "Return the key of the parent of the session KEY in the index, or nil.
It is nil for a session at the top of its tree, as `drover-tree' makes
them: no parent, or one not listed."
  (gethash key (drover--index-parents (drover-index))))

(defun drover-index-children (key)
  "Return the keys of the subagents of the session KEY in the index, unordered."
  (gethash key (drover--index-children (drover-index))))

(defun drover-index-listed-p (key record)
  "Return non-nil when RECORD, of KEY in the index, is its conversation's listed.
Records of several backends showing one conversation are listed once,
as `drover-sessions' merges them: what tells of the conversation tells
of that record alone, rather than once per front end."
  (let ((engine-key (drover-session-engine-key record)))
    (or (null engine-key)
        (let ((keys (gethash engine-key (drover--index-engines (drover-index)))))
          (or (null (cdr keys))
              (eq (car key)
                  (drover--preferred-backend (seq-keep #'drover-index-session keys))))))))

(defun drover-index-needing (key)
  "Return the record of the session KEY when it needs you, else nil.
The record listed of its conversation (see `drover-index-listed-p'),
its host heard from now (see `drover-session-stale'), whose status
needs you, at the top of its tree or waiting itself (see
`drover-session-attention-p').  What the desktop is told of (see
`drover-notify-mode') and the phones are pushed (see
`drover-remote-push'), whatever host owns the session: each tells of
the sessions it chose among these."
  (when-let* ((record (drover-index-session key))
              ((not (drover-session-stale record)))
              ((drover-index-listed-p key record))
              ((drover-session-attention-p record)))
    record))

(defun drover-index-conversation (engine-key)
  "Return the key of the session listed for the conversation ENGINE-KEY, or nil.
ENGINE-KEY is (ENGINE . ENGINE-ID), as `drover-session-engine-key'
tells it.  Of the records of several backends showing the conversation
in the index, it is the one listed (see `drover-index-listed-p')."
  (seq-find (lambda (key)
              (when-let* ((record (drover-index-session key)))
                (drover-index-listed-p key record)))
            (gethash engine-key (drover--index-engines (drover-index)))))

(defun drover-index-root (key)
  "Return the key of the session at the top of the tree of session KEY."
  (let ((parents (drover--index-parents (drover-index)))
        (parent nil))
    (while (setq parent (gethash key parents))
      (setq key parent))
    key))

(defun drover-index-tree-sessions (root)
  "Return the records of the tree of session ROOT, in the order of the index.
That is ROOT and every subagent below it, as `drover-tree' would nest
them from the sessions `drover-index-sessions' lists."
  (let* ((index (drover-index))
         (children (drover--index-children index))
         (records (drover--index-records index))
         (serials (drover--index-serials index))
         (keys nil)
         (stack (list root)))
    (while stack
      (let ((key (pop stack)))
        (push key keys)
        (setq stack (append (gethash key children) stack))))
    (mapcar (lambda (key) (gethash key records))
            (sort keys :key (lambda (key) (gethash key serials)) :in-place t))))

(defun drover--index-unreported (index backend)
  "Return the keys of the sessions of BACKEND in INDEX whose branch changed.
BACKEND reports every other change (:reports-changes): the branch of a
directory is read once, as `drover-git-branch' reads it, for every
session of it, and compared with what each record holds, bounded as
records are.  A session of another host is never looked at: its
directory is on that host, whose drover reports its branch."
  (let ((branches (make-hash-table :test #'equal))
        (keys nil))
    (drover--index-map
     (lambda (key record)
       (when (and (eq (car key) backend)
                  (not (drover-session-host record)))
         (when-let* ((directory (drover-session-directory record)))
           (let ((branch (with-memoization (gethash directory branches)
                           (let ((branch (ignore-errors (drover-git-branch directory))))
                             (if (drover--unbounded-line-p branch)
                                 (drover-bound-line branch)
                               branch)))))
             (unless (equal branch (drover-session-branch record))
               (push key keys))))))
     index)
    keys))

(defun drover-index-refresh (&optional full)
  "List anew what may have changed unreported, and tell views what did.
Backends report their changes, but some details change unreported, such
as a branch: views refresh the index from time to time, and on demand.
A backend reporting every change but branches (:reports-changes in
`drover-register-backend') has only the sessions whose branch changed
asked for again; the others list all their sessions anew, as every
backend does with FULL non-nil.  Run `drover-changed-hook' when
something changed."
  (when (drover--index-current)
    (drover-git-look-again)
    (let ((keys nil)
          (relist nil))
      (dolist (backend (delete-dups (append (drover-backends)
                                            (let ((backends nil))
                                              (drover--index-map
                                               (lambda (key _) (push (car key) backends)) drover--index)
                                              backends))))
        (let ((properties (alist-get backend drover--backends)))
          (if (and (not full)
                   (plist-get properties :reports-changes)
                   (functionp (plist-get properties :session)))
              (setq keys (append (drover--index-unreported drover--index backend) keys))
            (push backend relist))))
      (pcase-let ((`(,changed . ,moved) (drover--index-take drover--index keys (nreverse relist))))
        (when (or changed moved (drover--index-cyclic drover--index))
          (cl-incf drover--sessions-generation)
          (let ((drover-changed-sessions (drover--index-changes drover--index changed moved)))
            (drover-run-hook-reporting 'drover-changed-hook)))))))

;;;; Sessions aged into the older ones

;; Whatever its backend, a session of this host closed and idle for
;; `drover-history-days' leaves the live sessions for the older ones,
;; which lists show on demand.  Drover moves it as its backend lists it:
;; the backends list what they follow, and drover keeps the aged records
;; aside, served with the older sessions backends fetch.

(defcustom drover-history-days nil
  "Days after which a closed session counts as older, whatever its harness.
A session of this host idle for longer, no turn running, no work left
running and no buffer showing it, is listed among the older sessions,
which lists show on demand (see `drover-show-history'), its subagents
with it; nil lists them all.  Claude Code deletes its transcripts after
its own `cleanupPeriodDays', 30 by default."
  :type '(choice (const :tag "List them all" nil) natnum)
  :group 'drover)

(defconst drover-age-check-interval 300
  "Seconds between two looks at the live sessions for those aged meanwhile.")

(defvar drover--aged (make-hash-table :test #'eq)
  "The records aged past `drover-history-days', by backend.
Each value is a hash table of the records by session identifier.")

(defvar drover--age-timer nil
  "The timer looking for sessions aged meanwhile, or nil.")

(defun drover-history-cutoff (&optional now)
  "Return the time before which a closed session counts as older, or nil.
As `drover-history-days' says, from NOW, a float time, by default the
current time; nil when every session is listed."
  (and drover-history-days
       (- (or now (float-time)) (* 86400 drover-history-days))))

(defun drover--aged-p (record cutoff)
  "Return non-nil when RECORD, a root, aged past CUTOFF, a float time.
A session of this host, idle or done, no work left running, last active
before CUTOFF, its buffer not live: what a front end shows stays."
  (and cutoff
       (null (drover-session-host record))
       (memq (drover-session-status record) '(idle done))
       (not (drover-session-busy-p record))
       (< (or (drover-session-updated record) 0) cutoff)
       (not (drover-session-buffer record))))

(defun drover--aged-table (backend)
  "Return the table of the aged records of BACKEND, made when missing."
  (or (gethash backend drover--aged)
      (puthash backend (make-hash-table :test #'equal) drover--aged)))

(defun drover--age (backend records)
  "Return RECORDS of BACKEND but those aged, which go aside.
They replace those set aside before.  A subagent goes with its parent
\(see `drover--aged-p')."
  (let ((cutoff (drover-history-cutoff))
        (before (gethash backend drover--aged)))
    (if (not cutoff)
        (progn
          (when (and before (> (hash-table-count before) 0))
            (remhash backend drover--aged)
            (drover--aged-changed))
          records)
      (let ((aged (make-hash-table :test #'equal))
            (ids (make-hash-table :test #'equal)))
        (dolist (record records)
          (puthash (drover-session-id record) record ids))
        (cl-labels ((aged-p (record seen)
                      (if-let* ((parent (drover-session-parent record))
                                (above (gethash parent ids))
                                ((not (member parent seen))))
                          (aged-p above (cons parent seen))
                        (and (not (drover-session-parent record))
                             (drover--aged-p record cutoff)))))
          (dolist (record records)
            (when (aged-p record nil)
              (puthash (drover-session-id record) record aged))))
        (unless (and (null before) (= (hash-table-count aged) 0))
          (puthash backend aged drover--aged)
          (unless (and before (drover--same-keys-p before aged))
            (drover--aged-changed)))
        (if (= (hash-table-count aged) 0)
            records
          (seq-remove (lambda (record) (gethash (drover-session-id record) aged)) records))))))

(defun drover--same-keys-p (one other)
  "Return non-nil when hash tables ONE and OTHER have the same keys."
  (and (= (hash-table-count one) (hash-table-count other))
       (catch 'differ
         (maphash (lambda (key _) (unless (gethash key other) (throw 'differ nil))) one)
         t)))

(defun drover--parent-aged-p (backend parent cutoff table)
  "Return non-nil when session PARENT of BACKEND aged past CUTOFF.
As TABLE, BACKEND's aged records, holds it, else as the index's record
of it tells, it or its own parent aged: a subagent goes with its root,
whichever of them is reported first."
  (let ((seen nil)
        (aged nil))
    (while (and parent (not aged) (not (member parent seen)))
      (push parent seen)
      (if (gethash parent table)
          (setq aged t)
        (let ((record (and drover--index
                           (drover--index-record drover--index (cons backend parent)))))
          (setq parent (and record (drover-session-parent record)))
          (when (and record (not parent))
            (setq aged (drover--aged-p record cutoff))))))
    aged))

(defun drover--age-one (backend id record)
  "Return RECORD, session ID of BACKEND, or nil once aged, then set aside.
A subagent goes with its parent, aged when its parent is (see
`drover--parent-aged-p').  A RECORD of nil, the session gone, leaves the
aged ones too.  A session active again brings back its subagents set
aside, reported changed."
  (let* ((cutoff (drover-history-cutoff))
         (table (and cutoff (drover--aged-table backend)))
         (was (and table (gethash id table)))
         (aged (and record table
                    (if-let* ((parent (drover-session-parent record)))
                        (drover--parent-aged-p backend parent cutoff table)
                      (drover--aged-p record cutoff)))))
    (cond (aged (puthash id record table)
                (unless was (drover--aged-changed))
                nil)
          (t (when was
               (remhash id table)
               (drover--aged-changed)
               ;; Its subagents set aside come back with it.
               (let ((children nil))
                 (maphash (lambda (child aged)
                            (when (equal (drover-session-parent aged) id)
                              (push child children)))
                          table)
                 (dolist (child children)
                   (drover-backend-changed backend child))))
             record))))

(defun drover--aged-session (backend id)
  "Return the record of session ID of BACKEND set aside as aged, or nil."
  (when-let* ((table (gethash backend drover--aged)))
    (gethash id table)))

(defun drover--aged-sessions ()
  "Return the records aged past `drover-history-days', of backends registered."
  (let ((sessions nil))
    (maphash (lambda (backend table)
               (when (assq backend drover--backends)
                 (maphash (lambda (_ record) (push record sessions)) table)))
             drover--aged)
    sessions))

(defun drover--aged-changed ()
  "Note that the aged sessions changed: lists showing older sessions redraw."
  (drover--fetched-changed))

(defun drover--age-check ()
  "Report the live sessions aged past `drover-history-days' meanwhile.
Their backends' records go aside as reported (see `drover--age-one')."
  (drover-with-reporting "aged sessions"
    (when-let* ((cutoff (drover-history-cutoff))
                (index drover--index))
      (let ((keys nil))
        ;; Every key first: asking the index anything brings it up to date.
        (drover--index-map (lambda (key record)
                             (when (if-let* ((parent (drover-session-parent record)))
                                       ;; Its subagents go with it.
                                       (drover--parent-aged-p (car key) parent cutoff
                                                              (drover--aged-table (car key)))
                                     (drover--aged-p record cutoff))
                               (push key keys)))
                           index)
        (dolist (key keys)
          (drover-backend-changed (car key) (cdr key)))))))

(defun drover--watch-aging ()
  "Look for sessions aged meanwhile every `drover-age-check-interval' seconds."
  (unless (timerp drover--age-timer)
    (setq drover--age-timer (run-with-timer drover-age-check-interval drover-age-check-interval
                                            #'drover--age-check))))

;;;; View settings

(defcustom drover-group-by nil
  "How session views group sessions.
The value is one of `drover-groupings': `status', the most urgent
first; `project' (see `drover-session-view-project'), `task' (see
`drover-session-task'), `branch', `agent', `model', `provider', the
provider's name, or `harness' (see `drover-session-harness'), of the
session at the top of each tree; `host', this
host's sessions first, then each other host's; `updated', the last
activity, as today, yesterday, this week and older; or nil for no
groups, the default.  See `drover-group-trees'."
  :type '(choice (const :tag "By status" status)
                 (const :tag "By project" project)
                 (const :tag "By task" task)
                 (const :tag "By branch" branch)
                 (const :tag "By agent" agent)
                 (const :tag "By model" model)
                 (const :tag "By provider" provider)
                 (const :tag "By harness" harness)
                 (const :tag "By host" host)
                 (const :tag "By last activity" updated)
                 (const :tag "No groups" nil))
  :group 'drover)

(defvar drover-filter nil
  "Which sessions every view lists, as a plist; nil lists them all.
Its members are:

 :project   A project name, as `drover-session-view-project' returns it.
 :statuses  A list of statuses: sessions with one of them.
 :agent     An agent name, as `drover-session-agent' returns it.
 :model     A model name, as `drover-session-model' returns it.
 :provider  A provider name, as `drover-session-provider-name' returns
            it.
 :harness   A harness, as `drover-session-harness' returns it.
 :since     A float time: sessions last updated then or later.
 :search    A string found, ignoring case, in the title, summary,
            project or branch of the session.
 :host      A list of hosts: the sessions of one of them, each a name
            of another host, or `local' for this host's.

A categorical member also accepts (:include VALUE...) or
\(:exclude VALUE...): keep only those values, or everything except
them, including values encountered later.  (:include) matches none.
A nil or missing member, or an empty search string, matches every
session.  Change it with `drover-set-filter' so that views follow.")

(defvar-local drover-view-p nil
  "Non-nil in the buffers of drover's own session views.
Those follow `drover-filter', `drover-group-by' and `drover-sort-by'.")

(defconst drover--filter-keys '(:project :statuses :agent :model :provider :harness :since :search :host)
  "The members of `drover-filter', in the order they are described.")

(defun drover--filter-value (filter key)
  "Return member KEY of FILTER, or nil when it matches every session."
  (let ((value (plist-get filter key)))
    (unless (and (stringp value) (string-empty-p value))
      value)))

(defun drover-filter-active-p (&optional filter)
  "Return non-nil when FILTER, `drover-filter' by default, leaves sessions out."
  (let ((filter (or filter drover-filter)))
    (seq-some (lambda (key) (drover--filter-value filter key)) drover--filter-keys)))

(defun drover-filter-selection-values (selection)
  "Return the values named by categorical filter SELECTION.
Accept both tagged selections and the older single values or lists."
  (if (consp selection)
      (if (memq (car selection) '(:include :exclude)) (cdr selection) selection)
    (and selection (list selection))))

(defun drover-filter-selection-match-p (value selection)
  "Return non-nil when VALUE is kept by categorical filter SELECTION."
  (let ((found (member value (drover-filter-selection-values selection))))
    (if (or (null selection) (eq (car-safe selection) :exclude))
        (not found)
      (and found t))))

(defun drover-filter-match-p (session &optional filter)
  "Return non-nil when SESSION satisfies FILTER, `drover-filter' by default.
SESSION must satisfy every member of FILTER that is set."
  (let* ((filter (or filter drover-filter))
         (project (drover--filter-value filter :project))
         (statuses (drover--filter-value filter :statuses))
         (agent (drover--filter-value filter :agent))
         (model (drover--filter-value filter :model))
         (provider (drover--filter-value filter :provider))
         (harness (drover--filter-value filter :harness))
         (since (drover--filter-value filter :since))
         (search (drover--filter-value filter :search))
         (hosts (drover--filter-value filter :host)))
    (and (drover-filter-selection-match-p (drover-session-view-project session) project)
         (drover-filter-selection-match-p (drover-session-status session) statuses)
         (drover-filter-selection-match-p (drover-session-agent session) agent)
         (drover-filter-selection-match-p (drover-session-model session) model)
         (drover-filter-selection-match-p (drover-session-provider-name session) provider)
         (drover-filter-selection-match-p (drover-session-harness session) harness)
         (drover-filter-selection-match-p (or (drover-session-host session) 'local) hosts)
         (or (null since)
             (let ((updated (drover-session-updated session)))
               (and updated (>= updated since))))
         (or (null search)
             (let ((case-fold-search t)
                   (regexp (regexp-quote search)))
               (seq-some (lambda (text) (and text (string-match-p regexp text)))
                         (list (drover-session-title session)
                               (drover-session-summary session)
                               (drover-session-view-project session)
                               (drover-session-branch session))))))))

(defun drover--filter-trees (nodes filter)
  "Return trees NODES cut down to FILTER, and the trees to show.
The value is (TREES . SHOWN): TREES keep the sessions matching FILTER
and the sessions above them; SHOWN is a hash table of the keys of the
sessions below the root of a tree on the way to a match, the match
included, when no session above that match matches too.  They explain
why their parent is listed.  A root is never among them: a subagent at
the top of a tree of its own, its parent not listed, explains no parent,
and shows as `drover-show-subagents' says, matching or not."
  (let ((shown (make-hash-table :test #'equal)))
    (cl-labels ((cut (node matched-above root)
                  (let* ((session (drover-node-session node))
                         (match (drover-filter-match-p session filter))
                         (children (delq nil (mapcar (lambda (child)
                                                       (cut child (or matched-above match) nil))
                                                     (drover-node-children node)))))
                    (when (or match children)
                      ;; Kept, so a match is at or under it.
                      (unless (or matched-above root)
                        (puthash (drover-session-key session) t shown))
                      (drover--node session children)))))
      (cons (sort (delq nil (mapcar (lambda (node) (cut node nil t)) nodes))
                  #'drover--node-before-p)
            shown))))

(defun drover-filter-trees (nodes &optional filter)
  "Return trees NODES cut down to FILTER, `drover-filter' by default.
A tree stays when a session in it matches; it keeps the sessions that
match and those above them, so a matching subagent shows under its
parent.  Each tree ranks by what remains."
  (car (drover--filter-trees nodes (or filter drover-filter))))

(defun drover--view-trees (sessions &optional trees)
  "Return the trees of SESSIONS a view draws, and those it could draw.
The value is (VISIBLE . KEPT): KEPT are the trees `drover-filter'
leaves, VISIBLE the same without the subagents to hide.  TREES are the
trees of SESSIONS, when made already by `drover-tree'."
  (let ((trees (or trees (drover-tree sessions))))
    (if (drover-filter-active-p)
        (pcase-let ((`(,kept . ,shown) (drover--filter-trees trees drover-filter)))
          (cons (drover-tree-visible
                 kept (lambda (node) (gethash (drover-session-key (drover-node-session node)) shown)))
                kept))
      (cons (drover-tree-visible trees) trees))))

(defun drover-view-trees (&optional sessions)
  "Return the trees a session view draws, most urgent first.
They are the trees of SESSIONS, by default of the sessions lists show,
those of `drover-known-sessions', cut down to `drover-filter' (see
`drover-filter-trees'), without the subagents to hide (see
`drover-tree-visible').  While a filter is set, a subagent that matches
it shows whatever `drover-show-subagents' says, even `none', unless a
session above it matches too: the view then explains why each tree is
listed without listing every subagent of a matching session.  A
subagent at the top of a tree of its own, its parent not listed, has no
parent to explain: it shows as the mode says, filter or not."
  (car (drover--view-trees (or sessions (drover-known-sessions)))))

(defun drover-view-subagent-counts (&optional sessions)
  "Return how many subagents of SESSIONS a view could show, and hides.
SESSIONS defaults to the sessions lists show.  The value is (COUNT
. HIDDEN): COUNT is the number of subagents in the trees
`drover-filter' leaves, those at the top of a tree of their own, their
parent not listed, included; HIDDEN how many of them
`drover-view-trees' leaves out."
  (pcase-let ((`(,visible . ,kept) (drover--view-trees (or sessions (drover-known-sessions)))))
    (let ((all (length (drover-tree-sessions kept))))
      (cons (- all (seq-count (lambda (node) (null (drover-session-parent (drover-node-session node))))
                              kept))
            (- all (length (drover-tree-sessions visible)))))))

(defun drover-view-hidden-count (&optional sessions)
  "Return how many subagents of SESSIONS a view hides.
SESSIONS defaults to the sessions lists show.  They are the subagents
of the trees `drover-filter' leaves that `drover-view-trees' leaves
out."
  (cdr (drover-view-subagent-counts sessions)))

(defun drover-view-groups (&optional sessions now)
  "Return the groups of trees a session view draws, in order.
The trees are those of `drover-view-trees' for SESSIONS, grouped as
`drover-group-by' says, at NOW for groups of last activity (see
`drover-group-trees'), and sorted within each group as `drover-sort-by'
and `drover-sort-descending' say (see `drover-sort-trees').  The value
is a list of (GROUP . TREES): GROUP is (GROUPING . VALUE), or nil when
sessions are not grouped.  It is nil when no tree is drawn."
  (drover-view-arrange (drover-view-trees sessions) now))

(defun drover-view-arrange (trees &optional now)
  "Return TREES grouped and sorted as views draw them, a list of (GROUP . TREES).
TREES are the trees of `drover-view-trees'; the value is that of
`drover-view-groups', at NOW for groups of last activity."
  (mapcar (pcase-lambda (`(,value . ,nodes))
            (cons (and drover-group-by (cons drover-group-by value))
                  (drover-sort-trees nodes)))
          (drover-group-trees trees drover-group-by now)))

(defun drover-view-settings-changed ()
  "Redraw every session view at once, after view settings changed.
Views redraw from `drover-changed-hook', which runs now; their mode
lines, which hint at the settings, are drawn again, and only theirs."
  (when (timerp drover--change-timer)
    (cancel-timer drover--change-timer))
  (setq drover--changed-all t)
  (drover--run-changed)
  (dolist (buffer (buffer-list))
    (when (buffer-local-value 'drover-view-p buffer)
      (with-current-buffer buffer
        (force-mode-line-update)))))

(defun drover-set-filter (key value)
  "Set member KEY of `drover-filter' to VALUE, nil removing it, and redraw views.
KEY is one of :project, :statuses, :agent, :model, :provider, :harness,
:since, :search and :host."
  (unless (memq key drover--filter-keys)
    (error "Unknown filter member %S" key))
  (let ((filter (copy-sequence drover-filter)))
    (cl-remf filter key)
    (when (and value (not (equal value "")))
      (setq filter (append filter (list key value))))
    (setq drover-filter filter))
  (drover-view-settings-changed))

(defun drover-set-group-by (grouping)
  "Group sessions in every view by GROUPING, and redraw views.
GROUPING is one of `drover-groupings'."
  (unless (memq grouping drover-groupings)
    (error "Unknown grouping %S" grouping))
  (setq drover-group-by grouping)
  (drover-view-settings-changed))

(defun drover-set-sort (field &optional descending)
  "Sort sessions in every view by FIELD, DESCENDING when non-nil, and redraw.
FIELD is one of `drover-sort-fields'."
  (unless (memq field drover-sort-fields)
    (error "Unknown sort field %S" field))
  (setq drover-sort-by field
        drover-sort-descending (and descending t))
  (drover-view-settings-changed))

(defun drover-set-show-subagents (mode)
  "Show the subagents MODE says in every view, and redraw them.
MODE is one of `drover-subagent-modes'; see `drover-show-subagents'."
  (unless (memq mode drover-subagent-modes)
    (error "Unknown subagent mode %S" mode))
  (setq-default drover-show-subagents mode)
  (drover-view-settings-changed))

(defun drover-next-subagent-mode (&optional mode)
  "Return the mode of `drover-subagent-modes' after MODE, around.
MODE defaults to the global value of `drover-show-subagents'."
  (let ((modes drover-subagent-modes))
    (or (cadr (memq (or mode (default-value 'drover-show-subagents)) modes))
        (car modes))))

;;;; Older and archived sessions

;; A backend fetches its older sessions (:history) and its archived ones
;; (:archived) on demand, while they are wanted: while lists show them,
;; and once a search kept them, as it offers every session.  Each fetch
;; of a kind and backend has a generation: an answer to an earlier
;; fetch, or arriving once its kind is no longer wanted, is dropped.

(defvar drover--fetch-generations nil
  "Generations of the fetches of sessions, as an alist ((KIND . BACKEND) . N).
KIND is `history' or `archived'.")

(defvar drover--fetch-kept nil
  "The kinds of sessions kept fetched whether lists show them or not.
`history' and `archived', as `drover-keep-fetched' kept them, for the
rest of the Emacs session.")

(defvar drover--fetch-started nil
  "When the last fetch of each kind and backend started, an alist.
Its entries are ((KIND . BACKEND) . TIME).")

(defvar drover--fetch-pending nil
  "The fetches whose answer is awaited, a list of (KIND . BACKEND).")

(defun drover-fetch-wanted-p (kind)
  "Return non-nil while the sessions of KIND are to be fetched and kept.
KIND is `history' or `archived': wanted while lists show them (see
`drover-show-history' and `drover-show-archived'), and once kept (see
`drover-keep-fetched').  A backend that fetches them again after an
event of its own, as one moving its sessions into the archive or out of
it, does so while they are wanted."
  (or (if (eq kind 'history) drover-show-history drover-show-archived)
      (and (memq kind drover--fetch-kept) t)))

(defun drover--fetch-generation (kind backend)
  "Return the generation of the last fetch of KIND from BACKEND."
  (alist-get (cons kind backend) drover--fetch-generations 0 nil #'equal))

(defun drover--forget-fetches (kind)
  "Make every fetch of KIND in progress stale, so that its answer is dropped."
  (dolist (entry drover--fetch-generations)
    (when (eq (caar entry) kind)
      (cl-incf (cdr entry))))
  (setq drover--fetch-pending (seq-remove (lambda (pending) (eq (car pending) kind))
                                          drover--fetch-pending)))

(defun drover--fetch (kind backends)
  "Fetch the sessions of KIND from BACKENDS, those of every backend when nil.
KIND is `history', fetched by :history into `drover--history', or
`archived', by :archived into `drover--archived', while they are
wanted, as `drover-fetch-wanted-p' tells.  Each backend's answer
replaces what it answered before, as long as KIND stays wanted and no
later fetch of KIND from that backend started meanwhile; it redraws the
views when they show KIND.  A backend failing to start its fetch is
reported, the others fetching all the same."
  (let ((operation (if (eq kind 'history) :history :archived))
        (now (float-time)))
    (dolist (backend (or backends (drover-backends)))
      (when-let* ((function (drover-backend-property backend operation))
                  ((functionp function)))
        (let ((generation (cl-incf (alist-get (cons kind backend) drover--fetch-generations
                                              0 nil #'equal)))
              (pending (cons kind backend)))
          (setf (alist-get pending drover--fetch-started nil nil #'equal) now)
          (unless (member pending drover--fetch-pending)
            (push pending drover--fetch-pending))
          (drover-with-reporting "backend fetch"
            (funcall function
                     (lambda (sessions)
                       ;; Called back from a process or a timer, as often.
                       (drover-with-reporting "backend fetch"
                         (when (= generation (drover--fetch-generation kind backend))
                           (setq drover--fetch-pending (delete pending drover--fetch-pending))
                           (when (drover-fetch-wanted-p kind)
                             (drover--fetched-current)
                             (let ((sessions (mapcar #'drover--bound-record sessions)))
                               (if (eq kind 'history)
                                   (setf (alist-get backend drover--history) sessions)
                                 (setf (alist-get backend drover--archived) sessions)))
                             (drover--fetched-changed)
                             (if (if (eq kind 'history) drover-show-history drover-show-archived)
                                 (drover-backend-changed backend)
                               ;; Not shown: the views have nothing to draw, but
                               ;; what keeps the sessions fetched learns of them.
                               (drover--schedule-changed)))))))))))))

(defun drover-keep-fetched (kinds &optional age)
  "Keep the sessions of KINDS fetched from now on, whether lists show them or not.
KINDS lists `history' and `archived'.  They are fetched from every
backend that keeps them but those whose last fetch of a kind started
less than AGE seconds ago, all of them when AGE is nil; then fetched
again as they would be while lists show them, and never forgotten,
until Emacs exits: for the search, which offers every session (see
`drover-known-sessions' with EVERYTHING)."
  (let ((now (float-time)))
    (dolist (kind kinds)
      (unless (memq kind drover--fetch-kept)
        (push kind drover--fetch-kept))
      (let ((operation (if (eq kind 'history) :history :archived))
            (due nil))
        (dolist (backend (drover-backends))
          (when (functionp (drover-backend-property backend operation))
            (let ((started (alist-get (cons kind backend) drover--fetch-started nil nil #'equal)))
              (unless (and age started (< (- now started) age))
                (push backend due)))))
        (when due
          (drover--fetch kind (nreverse due)))))))

(defun drover-fetch-pending-p (&optional within)
  "Return non-nil while a fetch of older or archived sessions is awaited.
Of the backends still registered, and only of those that started less
than WITHIN seconds ago when WITHIN is given: a backend may never
answer."
  (let ((now (float-time)))
    (seq-some (lambda (pending)
                (and (assq (cdr pending) drover--backends)
                     (or (null within)
                         (< (- now (alist-get pending drover--fetch-started 0 nil #'equal)) within))))
              drover--fetch-pending)))

(defun drover-history-available-p ()
  "Return non-nil when there may be older sessions to show.
That is when `drover-history-days' ages sessions, or when a registered
backend fetches older sessions."
  (or (and drover-history-days t)
      (seq-some (lambda (backend) (functionp (drover-backend-property backend :history)))
                (drover-backends))))

(defun drover-history-fetch (&optional backend)
  "Fetch the older sessions of BACKEND, or of every backend that keeps them.
Each backend's answer replaces what it answered before and redraws the
views, as long as they are wanted (see `drover-fetch-wanted-p') and no
later fetch started meanwhile."
  (drover--fetch 'history (and backend (list backend))))

(defun drover-set-show-history (show)
  "Show older sessions in every view when SHOW is non-nil, else hide them.
Showing them fetches them (see `drover-history-fetch'); hiding them
forgets them, unless they are kept (see `drover-keep-fetched').  Views
redraw at once, and again as older sessions arrive."
  (setq drover-show-history (and show t))
  (cond (drover-show-history (drover-history-fetch))
        ((not (drover-fetch-wanted-p 'history))
         (drover--forget-fetches 'history)
         (setq drover--history nil)
         (drover--fetched-changed)))
  (drover-view-settings-changed))

(defun drover-archived-available-p ()
  "Return non-nil when there may be archived sessions to show.
That is when a registered backend fetches its archived sessions, or
when drover archived a conversation of a registered backend itself."
  (or (seq-some (lambda (backend) (functionp (drover-backend-property backend :archived)))
                (drover-backends))
      (seq-some (lambda (entry) (assq (plist-get (cdr entry) :backend) drover--backends))
                (drover--archive))))

(defun drover-archived-fetch (&optional backend)
  "Fetch the archived sessions of BACKEND, or of every backend that has them.
Each backend's answer replaces what it answered before and redraws the
views, as long as they are wanted (see `drover-fetch-wanted-p') and no
later fetch started meanwhile.  What drover archived itself needs no
fetch."
  (drover--fetch 'archived (and backend (list backend))))

(defun drover-set-show-archived (show)
  "Show archived sessions in every view when SHOW is non-nil, else hide them.
Showing them fetches them (see `drover-archived-fetch'); hiding them
forgets those fetched, unless they are kept (see
`drover-keep-fetched').  Views redraw at once, and again as archived
sessions arrive."
  (setq drover-show-archived (and show t))
  (cond (drover-show-archived (drover-archived-fetch))
        ((not (drover-fetch-wanted-p 'archived))
         (drover--forget-fetches 'archived)
         (setq drover--archived nil)
         (drover--fetched-changed)))
  (drover-view-settings-changed))

(defun drover--forget-fetched (session)
  "Forget the records of SESSION fetched as older or archived, once it is gone."
  (let ((key (drover-session-key session)))
    (cl-flet ((forget (fetched)
                (mapcar (lambda (entry)
                          (cons (car entry)
                                (seq-remove (lambda (record) (equal (drover-session-key record) key))
                                            (cdr entry))))
                        fetched)))
      (setq drover--history (forget drover--history)
            drover--archived (forget drover--archived))
      (drover--fetched-changed))))

(defun drover-take-in-again (keys)
  "Take in anew the records of the sessions KEYS, as drover takes records in.
For what `drover-brief-function' and `drover-changes-function' give
records, which changed though the sessions did not: the live sessions
are asked of their backends again, each its :session alone, and the
older and archived sessions fetched are taken in again from the records
kept, their backends' views drawn anew."
  (let ((wanted (make-hash-table :test #'equal))
        (refetched nil))
    (dolist (key keys)
      (puthash key t wanted))
    (cl-flet ((again (fetched)
                (mapcar (lambda (entry)
                          (cons (car entry)
                                (mapcar (lambda (record)
                                          (if (and (drover-session-p record)
                                                   (gethash (drover-session-key record) wanted))
                                              (progn (cl-pushnew (car entry) refetched)
                                                     (drover--bound-record record))
                                            record))
                                        (cdr entry))))
                        fetched)))
      (setq drover--history (again drover--history)
            drover--archived (again drover--archived)))
    (when refetched
      (drover--fetched-changed))
    (dolist (key keys)
      (when (drover-index-session key)
        (drover-backend-changed (car key) (cdr key))))
    (dolist (backend refetched)
      (drover-backend-changed backend))))

;;;; State files

(defun drover-write-data (file description version key entries)
  "Write ENTRIES to FILE as Lisp data, atomically, or signal an error.
FILE holds (:version VERSION KEY (ENTRY...)), after a comment saying
it is DESCRIPTION, written by drover.  It is written to a temporary
file in the same directory, created if needed, then renamed over FILE,
so that a reader never sees it half written."
  (let ((directory (file-name-directory file))
        (temporary nil))
    (unwind-protect
        (progn
          (make-directory directory t)
          (setq temporary (make-temp-file (expand-file-name (concat "." (file-name-base file) "-")
                                                            directory)
                                          nil ".eld"))
          (with-temp-buffer
            (insert ";;; " description ", written by drover.  -*- mode: lisp-data; coding: utf-8-unix -*-\n")
            (let ((print-length nil)
                  (print-level nil)
                  (print-circle nil)
                  (print-escape-newlines t))
              (insert (format "(:version %d\n %s\n (" version key))
              (dolist (entry entries)
                (unless (eq entry (car entries))
                  (insert "\n  "))
                (prin1 entry (current-buffer)))
              (insert "))\n"))
            (let ((coding-system-for-write 'utf-8-unix))
              (write-region nil nil temporary nil 'silent)))
          (rename-file temporary file t)
          (setq temporary nil))
      (when temporary
        (ignore-errors (delete-file temporary))))))

(defun drover-read-data (file version key)
  "Return the entries FILE holds, as `drover-write-data' wrote them, or nil.
Nil when FILE does not exist.  Signal an error when it holds another
VERSION, or no list under KEY."
  (when (file-exists-p file)
    (let ((form (with-temp-buffer
                  (insert-file-contents file)
                  (read (current-buffer)))))
      (unless (and (plistp form) (eql (plist-get form :version) version))
        (error "Unknown format"))
      (let ((entries (plist-get form key)))
        (unless (proper-list-p entries)
          (error "Malformed entries"))
        entries))))

;;;; Drover's own archive

;; A backend without an archive of its own, such as claude-code-ide's
;; terminals or agent-shell's shells, has its sessions archived by
;; drover: it keeps the conversations it archived, by engine and engine
;; identifier, in a file of `drover-state-directory', read again
;; whenever another Emacs wrote it, with what lists show of each, so
;; that an archived session whose buffer is gone still shows among the
;; archived ones.  Archived, a conversation leaves `drover-sessions'
;; whichever backend follows it.

(defconst drover--archive-version 1
  "Version of the format of the file of the sessions drover archived.")

(defconst drover--archive-fields
  '(:backend :title :directory :project :branch :agent :model :effort :created :updated)
  "What drover keeps of a session it archives, besides when.")

(defvar drover--archive nil
  "Conversations drover archived, as an alist ((ENGINE . ENGINE-ID) . PLIST).
PLIST holds :time, when, and the fields of `drover--archive-fields'.")

(defvar drover--archive-stamp 'unread
  "Modification time of the archive's file when last read or written.
`unread' before it is read, nil when it does not exist.")

(defvar drover--archive-warned nil
  "Non-nil once a problem with the archive's file was reported.
It is reported once per Emacs session, as sessions are listed often.")

(defvar drover--archive-table nil
  "The conversations of `drover--archive' by engine key, as (ARCHIVE . TABLE).
TABLE, a hash table, maps each key of ARCHIVE to its plist, the first
of that key; it is made anew once `drover--archive' is another list.
Every listing looks up each session there.")

(defvar drover--archive-deferring nil
  "Non-nil while `drover--archive-write' only notes what it would write.
As while drover acts on several sessions (see `drover--bulk-run'): the
file is written once, at the end, rather than whole for each session.")

(defvar drover--archive-checking nil
  "Non-nil while the archive's file is looked at once, `checked' once it was.
Bound while drover takes in changes, or acts on sessions: listing a
backend looks up every session in the archive, and looking at the file
for each cost a system call each.")

(defvar drover--archive-unwritten nil
  "Non-nil while drover's archive holds what its file does not, yet.
The file is not read again meanwhile (see `drover--archive-flush').")

(defun drover-archive-file ()
  "Return the file of the sessions drover archived, in `drover-state-directory'."
  (expand-file-name "archive.eld" drover-state-directory))

(defun drover--archive-warn (format-string &rest args)
  "Report a problem with the archive's file, once per session.
FORMAT-STRING and ARGS are as for `format-message'."
  (unless drover--archive-warned
    (setq drover--archive-warned t)
    (apply #'drover-warn format-string args)))

(defun drover--archive-entry-p (entry)
  "Return non-nil when ENTRY is an entry of `drover--archive'."
  (pcase entry
    (`((,(and engine (pred symbolp)) . ,(and id (pred stringp))) . ,plist)
     (and engine (not (string-empty-p id))
          (plistp plist)
          (numberp (plist-get plist :time))
          (symbolp (plist-get plist :backend))
          (seq-every-p (lambda (field)
                         (let ((value (plist-get plist field)))
                           (or (null value)
                               (if (memq field '(:created :updated)) (numberp value) (stringp value)))))
                       (remq :backend drover--archive-fields))))))

(defun drover--archive-read ()
  "Return the conversations the archive's file holds, nil when there is none.
A file of another version, or with a malformed entry, is reported once
and ignored."
  (let ((file (drover-archive-file)))
    (condition-case err
        (let ((entries (drover-read-data file drover--archive-version :sessions)))
          (unless (seq-every-p #'drover--archive-entry-p entries)
            (error "Malformed entries"))
          entries)
      (error
       (drover--archive-warn "Ignoring the sessions drover archived in %s: %s"
                             (abbreviate-file-name file) (drover-error-message err))
       nil))))

(defun drover--archive ()
  "Return the conversations drover archived, reading the file when it changed.
Read again, as another Emacs archived or restored some, every session
is reported changed: the index lists or holds each as the file told
before."
  (unless (or drover--archive-unwritten (eq drover--archive-checking 'checked))
    (let ((stamp (file-attribute-modification-time (file-attributes (drover-archive-file))))
          (before drover--archive-stamp))
      (unless (equal stamp before)
        (setq drover--archive (drover--archive-read)
              drover--archive-stamp stamp)
        (unless (eq before 'unread)
          (drover-backend-changed))))
    (when drover--archive-checking
      (setq drover--archive-checking 'checked)))
  drover--archive)

(defun drover--archive-write (archive)
  "Make ARCHIVE the conversations drover archived, and write it to its file.
A failure is reported once; ARCHIVE stays for this Emacs session.
While `drover--archive-deferring' is set, the file is written later,
by `drover--archive-flush'."
  (setq drover--archive archive)
  (if drover--archive-deferring
      (setq drover--archive-unwritten t)
    (setq drover--archive-unwritten nil)
    (let ((file (drover-archive-file)))
      (condition-case err
          (drover-write-data file "Sessions drover archived" drover--archive-version :sessions archive)
        (error (drover--archive-warn "Could not remember the sessions drover archived in %s: %s"
                                     (abbreviate-file-name file) (drover-error-message err))))
      (setq drover--archive-stamp (file-attribute-modification-time (file-attributes file))))))

(defun drover--archive-flush ()
  "Write drover's archive to its file, if it holds what the file does not."
  (when drover--archive-unwritten
    (let ((drover--archive-deferring nil))
      (drover--archive-write drover--archive))))

(defun drover--archive-lookup (key)
  "Return what drover's archive holds of the conversation of engine KEY, or nil."
  (when-let* ((archive (drover--archive)))
    (unless (eq (car drover--archive-table) archive)
      (let ((table (make-hash-table :test #'equal :size (length archive))))
        (dolist (entry archive)
          (unless (gethash (car entry) table)
            (puthash (car entry) (cdr entry) table)))
        (setq drover--archive-table (cons archive table))))
    (gethash key (cdr drover--archive-table))))

(defun drover--archive-put (key entry)
  "Make ENTRY what drover's archive holds for the conversation of engine KEY.
The table of `drover--archive-lookup' follows, rather than being made
anew: archiving a selection puts thousands."
  (let* ((old (drover--archive))
         (archive (cons (cons key entry)
                        (if (drover--archive-lookup key)
                            (seq-remove (lambda (other) (equal (car other) key)) old)
                          old))))
    (when (and old (eq (car drover--archive-table) old))
      (puthash key entry (cdr drover--archive-table))
      (setq drover--archive-table (cons archive (cdr drover--archive-table))))
    (drover--archive-write archive)))

(defun drover--archive-entry (session)
  "Return what drover keeps of SESSION's conversation, archived, or nil."
  (when-let* ((key (drover-session-engine-key session)))
    (drover--archive-lookup key)))

;; Drover archives a conversation by its engine key, and a subagent has
;; none of its own, such as a Claude Code subagent, or one that names
;; its own conversation: archived alone, the conversation left its
;; subagents among the sessions in use, at the top of trees of their
;; own.  A subagent goes with the conversation drover archived above it,
;; at any depth, as the OpenCode backend has its subagents go with the
;; session its service archived: out of the sessions in use and the
;; older ones, and listed under it among the archived ones.

(defun drover--archived-above (session parent-of)
  "Return the engine key of the conversation drover archived above SESSION, or nil.
SESSION goes with it, a subagent of it at any depth.  SESSION's own
conversation is not looked at (see `drover--archive-entry'), nor is a
session of another host, which its host archives.  Each parent is
looked for in the archive first, as the conversation of SESSION's
engine it names, as an archived parent may be listed nowhere; else
PARENT-OF, a function of a session returning the record of its parent
or nil, gives the parent, whose own conversation is looked for, then
its parent's.  A cycle of parents ends the search."
  (when (and (drover-session-parent session)
             (not (drover-session-host session))
             (drover--archive))
    (let ((current session)
          (seen nil)
          (found nil))
      (while current
        (let ((parent (drover-session-parent current))
              (key (drover-session-key current)))
          (if (or (null parent) (member key seen))
              (setq current nil)
            (push key seen)
            (let ((named (when-let* ((engine (drover-session-engine current)))
                           (cons engine parent))))
              (if (and named (drover--archive-lookup named))
                  (setq found named
                        current nil)
                (let* ((record (funcall parent-of current))
                       (engine-key (and record (drover-session-engine-key record))))
                  (if (and engine-key (drover--archive-lookup engine-key))
                      (setq found engine-key
                            current nil)
                    (setq current record))))))))
      found)))

(defun drover--index-parent-record (session index)
  "Return the record of SESSION's parent in INDEX, listed or held, or nil.
The parent is found as `drover-tree' finds it: by SESSION's backend,
else through SESSION's engine."
  (when-let* ((parent (drover-session-parent session)))
    (or (drover--index-record index (cons (drover-session-backend session) parent))
        (when-let* ((engine (drover-session-engine session))
                    (engine-key (cons engine parent))
                    (key (car (or (gethash engine-key (drover--index-engines index))
                                  (gethash engine-key (drover--index-held-engines index))))))
          (drover--index-record index key)))))

(defun drover--parent-record (session)
  "Return the record of SESSION's parent, or nil.
It is looked for in the index of the live sessions, among those listed
and those left out as archived, when there is one of this version of
drover, else asked of SESSION's backend, through its :session."
  (when-let* ((parent (drover-session-parent session)))
    (or (and drover--index
             (drover-layout-current-p drover--index 'drover--index)
             (drover--index-parent-record session drover--index))
        (when-let* ((properties (alist-get (drover-session-backend session) drover--backends))
                    ((functionp (plist-get properties :session))))
          (drover--backend-session properties parent)))))

(defun drover--archived-below (sessions)
  "Return the sessions of SESSIONS going with a conversation drover archived.
The value is a hash table mapping the key of each subagent going with
one (see `drover--archived-above') to the engine key of that
conversation, or nil when none does.  A parent is found among SESSIONS
as `drover-tree' finds it, by the backend of the subagent naming it,
else through its engine."
  (when (and (drover--archive) (seq-some #'drover-session-parent sessions))
    (let* ((size (length sessions))
           (by-key (make-hash-table :test #'equal :size size))
           (by-engine (make-hash-table :test #'equal :size size))
           (parent-of (lambda (session)
                        (let ((parent (drover-session-parent session)))
                          (or (gethash (cons (drover-session-backend session) parent) by-key)
                              (when-let* ((engine (drover-session-engine session)))
                                (gethash (cons engine parent) by-engine))))))
           (below nil))
      (dolist (session sessions)
        (puthash (drover-session-key session) session by-key)
        (when-let* ((engine-key (drover-session-engine-key session)))
          (unless (gethash engine-key by-engine)
            (puthash engine-key session by-engine))))
      (dolist (session sessions)
        (when-let* ((above (drover--archived-above session parent-of)))
          (unless below
            (setq below (make-hash-table :test #'equal)))
          (puthash (drover-session-key session) above below)))
      below)))

(defun drover--away (session below)
  "Return how SESSION is archived, or nil when it is not.
It is t when its backend or drover archived it, else the engine key of
the conversation drover archived it goes with, as BELOW, of
`drover--archived-below', tells it."
  (or (drover-session-archived-p session)
      (and below (gethash (drover-session-key session) below))))

(defun drover--unarchived (sessions)
  "Return SESSIONS but those archived: by their backend, or by drover.
A backend reports its archived sessions through :archived, not among
the sessions it follows; a record telling it is archived is left out
all the same.  A subagent going with a conversation drover archived is
left out with it (see `drover--archived-below').  The archive's file is
looked at once."
  (let* ((drover--archive-checking (or drover--archive-checking t))
         (below (drover--archived-below sessions)))
    (seq-remove (lambda (session) (drover--away session below)) sessions)))

(defun drover--mark-archived (session &optional entry)
  "Return SESSION, or a copy with its ARCHIVED set when drover archived it.
Drover archived its conversation, or SESSION goes with a conversation
drover archived above it (see `drover--archived-above'): ENTRY is what
the archive holds of that conversation, when known."
  (if-let* (((not (drover-session-archived session)))
            (entry (or entry
                       (drover--archive-entry session)
                       (when-let* ((above (drover--archived-above session #'drover--parent-record)))
                         (drover--archive-lookup above)))))
      (let ((copy (drover-copy-record session)))
        (setf (drover-session-archived copy) (plist-get entry :time))
        copy)
    session))

(defun drover--archive-record (key entry)
  "Return the session drover archived as KEY, (ENGINE . ENGINE-ID), from ENTRY.
It stands for a conversation no backend follows any more, such as one
whose buffer is gone: idle, identified by its engine identifier."
  (drover-session-create :backend (plist-get entry :backend) :id (cdr key)
                         :engine (car key) :engine-id (cdr key)
                         :title (plist-get entry :title)
                         :directory (plist-get entry :directory)
                         :project (plist-get entry :project)
                         :branch (plist-get entry :branch)
                         :agent (plist-get entry :agent)
                         :model (plist-get entry :model)
                         :effort (plist-get entry :effort)
                         :created (plist-get entry :created)
                         :updated (plist-get entry :updated)
                         :status 'idle
                         :archived (plist-get entry :time)))

(defun drover-session-archived-p (session)
  "Return non-nil when SESSION is archived, by its backend or by drover."
  (or (and (drover-session-archived session) t)
      (and (drover--archive-entry session) t)))

(defun drover--native-archive-p (session)
  "Return non-nil when the backend of SESSION archives it itself."
  (drover-supports-p session :archive))

(defun drover-archivable-p (session)
  "Return non-nil when SESSION may be archived: by its backend, else by drover.
Drover archives a session of a backend without an archive of its own,
or whose archive does not take it (see `drover-supports-p'), once its
engine identifier is known, as it keeps it by conversation; never a
session of another host, which its host archives."
  (and (not (drover-session-archived-p session))
       (or (drover--native-archive-p session)
           (and (not (drover-session-host session))
                (drover-session-engine-key session)
                t))))

(defun drover--archived-with-parent-p (session)
  "Return non-nil when SESSION, a subagent, is archived with a session above it.
Archived by drover (see `drover--archived-above') or by its backend, as
a parent the archive holds: a subagent goes there with its parent, and
comes back with it, whatever archive holds them."
  (and (drover-session-parent session)
       (or (and (drover--archived-above session #'drover--parent-record) t)
           (when-let* ((parent (or (drover--parent-record session)
                                   (drover-find-archived (drover-session-backend session)
                                                         (drover-session-parent session)))))
             (and (drover-session-archived parent) t)))))

(defun drover-unarchivable-p (session)
  "Return non-nil when SESSION is archived and may be restored.
A subagent archived with a session above it is restored with it, not
alone (see `drover--archived-with-parent-p')."
  (or (and (drover--archive-entry session) t)
      (and (drover-session-archived session)
           (drover-supports-p session :unarchive)
           (not (drover--archived-with-parent-p session)))))

(defvar drover--front-end-backends)

(defun drover-wrap-up-p (session)
  "Return non-nil when SESSION may be wrapped up (see `drover-wrap-up').
That is a session, not a subagent nor waiting for the user, which may
be archived, whose conversation is known, and which a prompt may reach:
its backend takes prompts, or a front end resumes its conversation.  A
session of another host is wrapped up by its host, when it offers to
\(:wrap-up).  Cheap: menus and the hosts serving their peers ask."
  (and (not (drover-session-parent session))
       (not (eq (drover-session-status session) 'waiting))
       (not (drover-session-archived-p session))
       (if (drover-session-host session)
           (drover-supports-p session :wrap-up)
         (when-let* ((engine (car (drover-session-engine-key session))))
           (and (drover-archivable-p session)
                (or (drover-supports-p session :submit)
                    (drover-resumer engine)
                    (seq-some (lambda (entry) (memq engine (cddr entry)))
                              drover--front-end-backends))
                t)))))

(defun drover--archive-changed (session)
  "Report that drover archived or restored the conversation of SESSION.
Its backend lists its sessions anew; the backends recording the
conversation (see :recorded in `drover-register-backend') look at it
alone, and so do, at their own session, the other backends showing it
and those of the subagents going with it: the index lists those leaving
as it is archived, and holds those coming back as it is restored or
deleted (see `drover--index-going').  Without an index, views draw
everything anew from what backends list."
  (drover-backend-changed (drover-session-backend session))
  (when-let* ((key (drover-session-engine-key session)))
    (dolist (backend (drover--recording-backends (car key)))
      (unless (eq backend (drover-session-backend session))
        (drover-backend-changed backend (cdr key))))
    (when (and drover--index (drover-layout-current-p drover--index 'drover--index))
      (dolist (going (drover--index-going drover--index key))
        (drover-backend-changed (car going) (cdr going))))))

(defun drover-archive-session (session)
  "Archive SESSION, through its backend, else in drover's own archive.
A backend without an archive of its own, or whose archive does not take
SESSION, has its sessions archived by drover, by conversation, so that
they leave every list until restored with `drover-unarchive-session',
which they show among while `drover-show-archived' is set.  The
subagents of such a conversation go with it, at any depth, and come
back with it (see `drover--archived-above').  Signal a
`user-error' when SESSION is archived already, or cannot be.

Archived, SESSION's buffer closes (see `drover--close-archived'): the
value tells how, for `drover--archive-note'.  A backend whose archive
is confirmed later (:archive-confirms) has the buffer closed once it
is, and the value is `confirming' when there is one to close."
  (let ((title (drover-session-display-title session)))
    (cond
     ((drover-session-archived-p session) (user-error "%s is archived already" title))
     ((and (drover--native-archive-p session) (drover-backend-property session :archive-confirms))
      (drover--archive-confirmed session))
     ((drover--native-archive-p session)
      (drover-backend-call session :archive)
      (drover--close-archived session))
     ((drover-session-host session)
      (user-error "%s is archived by its host, %s" title (drover-host-label (drover-session-host session))))
     ((not (drover-session-engine-key session))
      (user-error "%s cannot be archived before its conversation is known" title))
     (t
      (drover--archive-own session)
      (drover--close-archived session)))))

(defun drover--archive-own (session)
  "Archive SESSION in drover's own archive, by conversation, and say it changed.
Its engine key is known."
  (cl-flet ((text (value) (and (stringp value) (substring-no-properties value))))
    (drover--archive-put (drover-session-engine-key session)
                         (list :time (float-time)
                               :backend (drover-session-backend session)
                               :title (text (drover-session-title session))
                               :directory (text (drover-session-directory session))
                               :project (text (drover-session-project session))
                               :branch (text (drover-session-branch session))
                               :agent (text (drover-session-agent session))
                               :model (text (drover-session-model session))
                               :effort (text (drover-session-effort session))
                               :created (drover-session-created session)
                               :updated (drover-session-updated session)))
    (drover--archive-changed session)))

(defvar drover--confirming nil
  "Archives asked of backends that confirm them, and not answered yet.
An alist (KEY . TOKEN): KEY is the key of the session archived (see
`drover-session-key'), TOKEN the archive's own, so that only the answer
to the latest archive of a session closes its buffer, and none once the
session was restored meanwhile (see `drover--close-cancel').")

(defun drover--archive-confirmed (session)
  "Archive SESSION through its backend, closing its buffer once the archive took.
The backend's :archive tells later whether it took (:archive-confirms):
the buffer closes then, as `drover--close-archived' closes it, which is
told only when there is something to tell, unsent input kept or a turn
waiting for the user's answer; a refusal leaves the buffer open
and is told on one line, as a warning.  Return `confirming' when
SESSION has a buffer to close, else nil."
  (let ((key (drover-session-key session))
        (title (drover-bound-line (drover-session-display-title session)))
        (token (list 'archive))
        (closes (and (functionp (drover-backend-property session :close))
                     (drover-session-buffer session)
                     t))
        (asked nil))
    (cl-flet ((settle ()
                ;; Non-nil when this archive is still the one awaited.
                (when (eq (alist-get key drover--confirming nil nil #'equal) token)
                  (drover--confirming-forget key)
                  t)))
      (setf (alist-get key drover--confirming nil nil #'equal) token)
      (unwind-protect
          (progn
            (drover-backend-call
             session :archive
             (lambda ()
               (drover-with-reporting "archive"
                 (when (settle)
                   (let ((outcome (drover--close-archived session)))
                     (pcase outcome
                       (`(failed . ,message)
                        (drover-warn "Could not close the buffer of %s, archived: %s" title message))
                       ((or 'kept 'waiting)
                        (drover-message "Archived %s; %s" title (drover--archive-note outcome nil))))))))
             (lambda (message)
               (drover-with-reporting "archive"
                 (when (settle)
                   (drover-warn "Could not archive %s: %s; its buffer stays open"
                                title (or (drover-bound-line message drover-error-length) "refused"))))))
            (setq asked t))
        (unless asked
          (drover--confirming-forget key))))
    (and closes 'confirming)))

(defun drover--confirming-forget (key)
  "Forget the archive awaited of the session of KEY, if any."
  (setq drover--confirming (seq-remove (lambda (entry) (equal (car entry) key)) drover--confirming)))

(defun drover-unarchive-session (session)
  "Restore SESSION from the archive, drover's own or its backend's.
Signal a `user-error' when SESSION is not archived, and when drover
archived it and no backend lists its conversation any more, neither a
front end following it nor one listing what its engine records, as for
a Claude Code conversation whose transcript is gone: restored, it would
leave every list, so it stays archived, and listed among the archived
sessions.  Signal one too for a subagent going with a conversation
drover archived (see `drover--archived-above'): it is restored with
that conversation, not alone.  A buffer archiving was to close once its
turn ended stays open.

A backend whose restore is confirmed later (:unarchive-confirms) has
SESSION's record fetched among the archived sessions forgotten once it
took (see `drover-archived-left'), and a refusal told on one line, as a
warning."
  (cond
   ((drover--archive-entry session)
    (when-let* ((refusal (drover--unarchive-refusal session)))
      (user-error "%s stays archived: %s" (drover-session-display-title session) refusal))
    (drover--archive-forget session)
    (drover--close-cancel session)
    (drover--archive-changed session))
   ((when-let* ((above (drover--archived-above session #'drover--parent-record)))
      (user-error "%s goes with %s, archived: restore that"
                  (drover-session-display-title session)
                  (if-let* ((conversation (drover-archived-conversation above)))
                      (drover-session-display-title conversation)
                    "the session above it"))))
   ((and (drover-session-archived session) (drover-backend-property session :unarchive-confirms))
    (let ((backend (drover-session-backend session))
          (id (drover-session-id session))
          (title (drover-bound-line (drover-session-display-title session))))
      (drover-backend-call session :unarchive
                           (lambda ()
                             (drover-with-reporting "unarchive"
                               (drover-archived-left backend id)))
                           (lambda (message)
                             (drover-with-reporting "unarchive"
                               (drover-warn "Could not restore %s from the archive: %s" title
                                            (or (drover-bound-line message drover-error-length)
                                                "refused"))))))
    (drover--close-cancel session))
   ((drover-session-archived session)
    (drover-backend-call session :unarchive)
    (drover--close-cancel session))
   (t (user-error "%s is not archived" (drover-session-display-title session)))))

(defun drover--unarchive-refusal (session)
  "Return why SESSION, which drover archived, cannot be restored, or nil.
Restored while no backend lists its conversation, it would leave every
list."
  (unless (drover--followed-p session)
    "no front end follows its conversation, and its engine keeps no record of it that drover lists"))

(defun drover-unarchive-to-send (session)
  "Restore SESSION from drover's own archive, so that a prompt may go to it.
Return non-nil once restored, nil when drover did not archive its
conversation: a backend archiving its sessions itself restores one as
it takes a prompt, as opencode.el does.  Signal a `user-error' telling,
on one line, why SESSION cannot be restored (see
`drover-unarchive-session'): nothing is to be sent to it then."
  (when (drover--archive-entry session)
    (when-let* ((refusal (drover--unarchive-refusal session)))
      (user-error "Could not restore %s from the archive: %s"
                  (drover-bound-line (drover-session-display-title session)) refusal))
    (drover-unarchive-session session)
    t))

(defun drover-archived-takes-prompt-p (session &optional operation)
  "Return non-nil when SESSION, archived, may be sent a prompt through OPERATION.
OPERATION is :send, the default, or :submit, which its backend must
perform on SESSION.  A session of another host may as its host allows
\(see `drover-supports-p').  One of this host may while its buffer is
live, drover restoring first what it archived itself (see
`drover-unarchive-to-send'); without a buffer, only when its backend
archived it, as such a backend restores and opens a session as it takes
a prompt (see :send in `drover-register-backend').  A front end whose
session drover archived needs its buffer, gone, to take a prompt."
  (and (drover-supports-p session (or operation :send))
       (or (drover-session-host session)
           (drover-session-buffer session)
           (and (drover-session-archived session)
                (not (drover--archive-entry session))
                (drover--native-archive-p session)))
       t))

(defun drover-archived-conversation (key)
  "Return a session standing for the conversation of engine KEY drover archived.
KEY is an engine key, (ENGINE . ENGINE-ID).  The session is the record
of a backend following the conversation live, else of one listing what
its engine records, else the record drover kept of it, when its backend
is still registered.  Nil when drover did not archive it."
  (when-let* ((entry (drover--archive-lookup key)))
    (or (cdr (seq-find (pcase-lambda (`(,_ . ,session)) (equal (drover-session-engine-key session) key))
                       (drover--live-archived)))
        (and (drover--recording-backends (car key))
             (gethash key (drover--recorded-history)))
        (and (assq (plist-get entry :backend) drover--backends)
             (drover--archive-record key entry)))))

(defun drover-archived-live-sessions ()
  "Return the live sessions whose conversations drover archived itself.
They are left out of `drover-sessions', yet have buffers a prompt may
go to, restoring them (see `drover-unarchive-to-send').  Records of
different backends showing one conversation are merged as
`drover-sessions' merges them."
  (let ((drover--archive-checking (or drover--archive-checking t)))
    (when (drover--archive)
      (drover--merge-duplicates
       (seq-keep (pcase-lambda (`(,_ . ,session))
                   (and (drover--archive-entry session) session))
                 (drover--live-archived))))))

(defun drover-archived-left (backend id)
  "Forget the record of session ID of BACKEND fetched as archived: it left.
For a backend learning that a session left its archive before its
archived sessions are fetched again (see :archived in
`drover-register-backend'): lists then no longer show it archived.
Return non-nil when there was such a record, BACKEND then noted
changed (see `drover-backend-changed')."
  (when-let* ((records (alist-get backend drover--archived))
              ((seq-find (lambda (record) (equal (drover-session-id record) id)) records)))
    (setf (alist-get backend drover--archived)
          (seq-remove (lambda (record) (equal (drover-session-id record) id)) records))
    (drover--fetched-changed)
    (drover-backend-changed backend)
    t))

(defun drover--followed-p (session)
  "Return non-nil when a backend lists the conversation of SESSION.
That is when a backend lists it, live or among the older sessions it
fetched or those a backend recording conversations lists at once,
whether drover's archive hides it or not: restored, it shows again."
  (when-let* ((key (drover-session-engine-key session)))
    (or (seq-some (lambda (record) (equal (drover-session-engine-key record) key))
                  (append (drover--live-sessions) (drover--fetched-sessions 'history)))
        (and (drover--recording-backends (car key))
             (gethash key (drover--recorded-history))
             t))))

(defun drover--archive-forget (session)
  "Remove SESSION's conversation from drover's archive, if there."
  (when-let* ((key (drover-session-engine-key session))
              ((drover--archive-lookup key)))
    (let ((archive (seq-remove (lambda (entry) (equal (car entry) key)) (drover--archive)))
          (table (cdr drover--archive-table)))
      ;; The table follows, as `drover--archive-put' has it follow.
      (remhash key table)
      (setq drover--archive-table (cons archive table))
      (drover--archive-write archive))))

;;;; Closing the buffers of archived sessions

;; Archiving a session closes its buffer: the user is done with it.  A
;; buffer showing a session that runs elsewhere, as an OpenCode session
;; runs in the service, closes at once, ending nothing.  A buffer that
;; runs its agent, a terminal or a shell, would end a turn in progress:
;; it closes once the turn ended, which `drover-changed-hook' tells,
;; whether or not a list shows, unless the session is restored first.
;; A turn waiting for the user's answer cannot end before it: the buffer
;; stays, for the answer, rather than lose the turn's work.

(defvar drover--closing nil
  "Buffers of archived sessions to close once their turns end.
An alist (KEY . BUFFER): KEY is the key of the session archived (see
`drover-session-key'), BUFFER its buffer, which runs its agent.")

(defvar drover--closing-deferred nil
  "Buffers to close, read from the file, whose backends did not start yet.
A list of plists, as `drover--closing-entry-p' accepts.")

(defvar drover-unsent-functions nil
  "Functions called with (BUFFER TEXT) as BUFFER closes holding TEXT unsent.
`drover-keep-unsent' runs them, after it put TEXT in the kill ring:
the remote layer tells the hosts mirroring BUFFER, whose user may have
typed TEXT there.")

(defun drover-keep-unsent (texts &optional buffer)
  "Put TEXTS in the kill ring, as one entry, unless every one is blank.
TEXTS are strings, or nil: what a buffer about to close holds that its
agent never got, such as input typed at its prompt.  BUFFER, when
given, is that buffer: `drover-unsent-functions' hear of it.  Return
non-nil when they went to the kill ring."
  (when-let* ((texts (seq-remove (lambda (text) (or (null text) (string-blank-p text))) texts)))
    (let ((text (mapconcat #'string-trim texts "\n\n")))
      (kill-new text)
      (when buffer
        (drover-run-hook-reporting 'drover-unsent-functions buffer text)))
    t))

(defun drover--view-shown-elsewhere-p (buffer window)
  "Return non-nil when BUFFER is one of drover's views shown beside WINDOW.
That is a buffer whose `drover-view-p' is set, shown in a window of any
frame other than WINDOW."
  (and (buffer-local-value 'drover-view-p buffer)
       (seq-some (lambda (other) (not (eq other window)))
                 (get-buffer-window-list buffer nil t))))

(defun drover--skip-shown-views (skip)
  "Return a value of `switch-to-prev-buffer-skip' skipping drover's views shown.
A view, a buffer whose `drover-view-p' is set, shown in another window
already, is skipped, as are the buffers SKIP, the value the user set,
skips."
  (let ((skip (cond ((or (functionp skip) (memq skip '(nil t visible 0))) skip)
                    (t 'frame))))
    (lambda (window buffer bury-or-kill)
      (or (drover--view-shown-elsewhere-p buffer window)
          (switch-to-prev-buffer-skip-p (if (eq skip 'frame) (window-frame window) skip)
                                        window buffer bury-or-kill)))))

(defun drover--prev-buffer-skip ()
  "Return the value of `switch-to-prev-buffer-skip' for windows drover empties.
While one of drover's views shows, it skips the views shown in another
window already (see `drover--skip-shown-views'), so that a window drover
empties does not show a view a second time; otherwise it is the user's
value."
  (if (seq-some (lambda (window) (buffer-local-value 'drover-view-p (window-buffer window)))
                (window-list-1 nil 'nomini t))
      (drover--skip-shown-views switch-to-prev-buffer-skip)
    switch-to-prev-buffer-skip))

(defun drover-kill-buffer (buffer)
  "Kill BUFFER without asking.
The caller kept first what killing would lose, such as input not sent,
with `drover-keep-unsent': `kill-buffer-query-functions', which would
ask about a live process or work in progress, are not run.  Its windows
show what Emacs shows in place of a killed buffer, a dedicated window
going as usual, but while one of drover's views shows, none of them
shows that view a second time."
  (let ((switch-to-prev-buffer-skip (drover--prev-buffer-skip)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        ;; Bound in BUFFER: buffers ask through local values too, as
        ;; agent-shell's do about prompts queued.
        (let ((kill-buffer-query-functions nil))
          (kill-buffer buffer))))))

(defun drover--close (session)
  "Close the buffer of SESSION through its backend's :close.
Return `kept' when what the buffer held unsent went to the kill ring,
`closed' otherwise, or (failed . MESSAGE) when closing failed."
  (condition-case err
      (if (funcall (drover-backend-property session :close) session) 'kept 'closed)
    (error (cons 'failed (drover-error-message err)))))

(defun drover--close-archived (session)
  "Close the buffer of SESSION, just archived, now or once its turn ends.
Return how it went, for `drover--archive-note': nil without a buffer,
or for a backend closing none (without :close); `closed' or `kept', as
`drover--close' returns them, or (failed . MESSAGE); `later' when its
buffer runs its agent (see :runs-in-buffer) in the middle of a turn,
which closing would end, so that it closes once the turn ended, and
`waiting' when that turn waits for the user."
  (when-let* (((functionp (drover-backend-property session :close)))
              (buffer (drover-session-buffer session)))
    ;; The record as the backend tells it now: SESSION may be the one a
    ;; list drew a while ago.
    (if-let* (((drover-backend-property session :runs-in-buffer))
              (current (or (drover-find (drover-session-backend session) (drover-session-id session))
                           session))
              ((drover-session-active-p current)))
        (progn
          (drover--closing-arm session buffer)
          (if (eq (drover-session-status current) 'waiting) 'waiting 'later))
      (drover--close session))))

(defun drover--close-cancel (session)
  "Keep open the buffer of SESSION, restored before its turn ended.
Or before its backend confirmed the archive: the confirmation, when it
comes, closes nothing."
  (drover--confirming-forget (drover-session-key session))
  (setq drover--closing (seq-remove (lambda (entry) (equal (car entry) (drover-session-key session)))
                                    drover--closing)
        drover--closing-deferred (seq-remove (lambda (entry)
                                               (equal (plist-get entry :key) (drover-session-key session)))
                                             drover--closing-deferred))
  (unless drover--closing
    (remove-hook 'drover-changed-hook #'drover--close-pending))
  (drover--closing-save))

(defun drover--close-pending ()
  "Close the buffers of archived sessions whose turns ended.
For `drover-changed-hook', while buffers wait (see `drover--closing').
Closing is told only when the user would otherwise miss something:
unsent input kept in the kill ring, or a failure, as a warning.  A
buffer killed meanwhile, or showing another session, or whose session
was restored, is forgotten."
  (dolist (entry (copy-sequence drover--closing))
    (pcase-let* ((`(,key . ,buffer) entry)
                 (record (and (buffer-live-p buffer) (drover-find (car key) (cdr key))))
                 (still (and record
                             (eq (drover-session-buffer record) buffer)
                             (drover-session-archived-p record))))
      (unless (and still (drover-session-active-p record))
        (setq drover--closing (delq entry drover--closing))
        (when still
          (drover--close-later-ended record)))))
  (unless drover--closing
    (remove-hook 'drover-changed-hook #'drover--close-pending))
  (drover--closing-save))

(defun drover--close-later-ended (record)
  "Close the buffer of RECORD, archived, whose turn ended.
Told only when the user would otherwise miss something: unsent input
kept in the kill ring, or a failure, as a warning."
  (let ((title (drover-session-display-title record))
        (outcome (drover--close record)))
    (pcase outcome
      (`(failed . ,message)
       (drover-warn "Could not close the buffer of %s, archived: %s" title message))
      ('kept (drover-message "The unsent input of %s, archived, is in the kill ring"
                             title)))))

;;;; Closing once turns end, across Emacs sessions

;; The buffers to close once their turns end are remembered in a file
;; of `drover-state-directory', so that a buffer an archive was to close
;; still closes after drover or Emacs started anew, as when drover's
;; files are loaded anew, or its buffer outlived its Emacs session, as a
;; restored desktop's does.  Each is named by its session's key, its
;; conversation and its buffer's name: as its backend starts, a buffer
;; found with all three, its session still archived, is closed at once
;; when its turn ended, else once it ends; any other is forgotten, a
;; buffer named alike yet showing another conversation kept open.

(defconst drover--closing-version 1
  "Version of the file of the buffers to close once their turns end.")

(defconst drover--closing-limit 100
  "Buffers to close once their turns end the file remembers, at most.")

(defconst drover--closing-days 30
  "Days after which a buffer to close once its turn ends is forgotten.")

(defvar drover--closing-saved nil
  "What the file remembers of each buffer of `drover--closing'.
A list of plists, newest first, as `drover--closing-entry-p' accepts.")

(defvar drover--closing-restored nil
  "Non-nil once the file of the buffers to close was read in this Emacs.")

(defvar drover--closing-written 'unread
  "The entries last read from or written to the file of buffers to close.")

(defun drover-closing-file ()
  "Return the file of the buffers to close once their turns end."
  (expand-file-name "closing.eld" drover-state-directory))

(defun drover--closing-entry-p (entry)
  "Return non-nil when ENTRY is an entry of the file of buffers to close.
A plist of :key, the key of the session archived, (BACKEND . ID), :engine
its conversation, (ENGINE . ENGINE-ID), or nil, :buffer, its buffer's
name, and :time, when it was archived."
  (and (plistp entry)
       (pcase (plist-get entry :key)
         (`(,(and backend (pred symbolp)) . ,(and id (pred stringp)))
          (and backend (not (string-empty-p id)) (<= (length id) drover-line-limit))))
       (pcase (plist-get entry :engine)
         ('nil t)
         (`(,(and engine (pred symbolp)) . ,(and id (pred stringp)))
          (and engine (<= (length id) drover-line-limit))))
       (let ((name (plist-get entry :buffer)))
         (and (stringp name) (not (string-empty-p name)) (<= (length name) drover-line-limit)))
       (numberp (plist-get entry :time))))

(defun drover--closing-arm (session buffer)
  "Close BUFFER, that of SESSION, just archived, once its turn ends.
It is remembered in the file, so that it closes even after Emacs
started anew (see `drover--closing-restore')."
  (let ((key (drover-session-key session)))
    (setf (alist-get key drover--closing nil nil #'equal) buffer)
    (add-hook 'drover-changed-hook #'drover--close-pending)
    (setq drover--closing-saved
          (cons (list :key key :engine (drover-session-engine-key session)
                      :buffer (buffer-name buffer) :time (float-time))
                (seq-remove (lambda (entry) (equal (plist-get entry :key) key)) drover--closing-saved)))
    (drover--closing-save)))

(defun drover--closing-entries ()
  "Return the entries the file of the buffers to close holds, newest first.
Those of `drover--closing' and `drover--closing-deferred', each key
once, `drover--closing-limit' at most, none older than
`drover--closing-days' days."
  (let ((oldest (- (float-time) (* drover--closing-days 86400)))
        (seen nil)
        (entries nil))
    (setq drover--closing-saved
          (seq-filter (lambda (entry) (assoc (plist-get entry :key) drover--closing))
                      drover--closing-saved))
    (dolist (entry (sort (append drover--closing-saved drover--closing-deferred)
                         :key (lambda (entry) (- (plist-get entry :time)))))
      (let ((key (plist-get entry :key)))
        (unless (or (member key seen) (< (plist-get entry :time) oldest))
          (push key seen)
          (push entry entries))))
    (seq-take (nreverse entries) drover--closing-limit)))

(defun drover--closing-save ()
  "Write the buffers to close once their turns end to their file, if changed.
A failure is reported, once per `drover-error-interval'."
  ;; Entries of an earlier Emacs session not read yet would be lost.
  (drover--closing-restore)
  (let ((entries (drover--closing-entries)))
    (unless (equal entries drover--closing-written)
      (let ((file (drover-closing-file)))
        (condition-case err
            (progn
              (if (and (null entries) (not (file-exists-p file)))
                  nil
                (drover-write-data file "Buffers to close once their turns end"
                                   drover--closing-version :buffers entries))
              (setq drover--closing-written entries))
          (error (drover-report-failure "remembering the buffers to close" err)))))))

(defun drover--closing-read ()
  "Return the entries of the file of the buffers to close, nil without one.
A file of another version, or not read, is reported and taken as empty."
  (let ((file (drover-closing-file)))
    (condition-case err
        (let ((entries (drover-read-data file drover--closing-version :buffers)))
          (unless (seq-every-p #'drover--closing-entry-p entries)
            (error "Malformed entries"))
          (seq-take entries drover--closing-limit))
      (error
       (drover-warn "Ignoring the buffers to close of %s: %s"
                    (abbreviate-file-name file) (drover-error-message err))
       nil))))

(defun drover--closing-restore ()
  "Read the buffers an earlier Emacs was to close once their turns ended.
Once per Emacs session, as drover starts: each waits for its backend to
start, then is looked at (see `drover--closing-resume')."
  (unless drover--closing-restored
    (setq drover--closing-restored t)
    (drover-with-reporting "reading the buffers to close"
      (let ((entries (drover--closing-read)))
        (setq drover--closing-written entries
              drover--closing-deferred
              (seq-remove (lambda (entry) (assoc (plist-get entry :key) drover--closing))
                          entries))))))

(defun drover--closing-resume (&optional backend)
  "Look at the buffers to close, read from the file, whose backends started.
Those of BACKEND, or of every backend started.  A buffer still there,
its session still archived, closes now when its turn ended, else once
it ends; the others are forgotten."
  (when drover--closing-deferred
    (let ((due (seq-filter (lambda (entry)
                             (let ((name (car (plist-get entry :key))))
                               (if backend (eq name backend) (memq name drover--started))))
                           drover--closing-deferred)))
      (when due
        (setq drover--closing-deferred (seq-difference drover--closing-deferred due #'eq))
        (dolist (entry due)
          (drover-with-reporting "closing a buffer once its turn ends"
            (drover--closing-resume-entry entry)))
        (drover--closing-save)))))

(defun drover--closing-resume-entry (entry)
  "Close the buffer of ENTRY, from the file, now or once its turn ends.
Only when its session is found, with the conversation and the buffer
ENTRY names, still archived and its backend closing buffers."
  (pcase-let* ((`(,backend . ,id) (plist-get entry :key))
               (record (drover-find backend id))
               (buffer (and record (drover-session-buffer record))))
    (when (and buffer
               (equal (buffer-name buffer) (plist-get entry :buffer))
               (equal (drover-session-engine-key record) (plist-get entry :engine))
               (drover-session-archived-p record)
               (functionp (drover-backend-property record :close)))
      (if (and (drover-backend-property record :runs-in-buffer)
               (drover-session-active-p record))
          (progn
            (setf (alist-get (plist-get entry :key) drover--closing nil nil #'equal) buffer)
            (add-hook 'drover-changed-hook #'drover--close-pending)
            (push entry drover--closing-saved))
        (drover--close-later-ended record)))))

(defun drover--archive-note (outcome title)
  "Return the note on closing the buffer of a session archived, or nil.
OUTCOME is what `drover-archive-session' returned; TITLE the session's
title, or nil for a session acted on alone, which the report names.
Only what the user would otherwise miss, or must act on, is noted:
unsent input kept, a turn waiting for their answer, a buffer that could
not close.  When the buffer closes, at once, once its turn ends or once
the archive is confirmed, is not: it closes, as archiving says."
  (pcase outcome
    ('kept (if title
               (format "the unsent input of %s is in the kill ring" title)
             "its unsent input is in the kill ring"))
    ('waiting (format "%s waits for you" (or title "it")))
    (`(failed . ,message)
     (format "%s stays open: %s" (if title (format "the buffer of %s" title) "its buffer") message))))

;;;; Warnings and asynchronous steps

(defcustom drover-step-timeout 15
  "Seconds a step of `drover-run-steps' may take before the next one runs.
Steps are requests to a running session, such as switching its model
before a prompt is sent.  A timeout fails a strict sequence, or is
reported and skipped when no failure callback was given."
  :type 'number
  :group 'drover)

(defun drover-warn (format-string &rest args)
  "Report something that went wrong on its own, out of a command.
Such as an option a session refused, or a prompt it did not take.  The
message is a warning of type `drover', FORMAT-STRING and ARGS as for
`format-message', the message bounded (see `drover-format-message')."
  (display-warning 'drover (apply #'drover-format-message format-string args) :warning))

;; A cap keeps a count of things bounded by dropping or leaving out the
;; others: it says so, rather than lose them unseen.  Reached once, it
;; is reached again and again, as a list read every few seconds: one
;; warning per occasion's KEY, such as a list and its cap, comes at most
;; once in `drover-error-interval' seconds.

(defconst drover-dropped-named 3
  "Things at most a warning of a cap names, the others counted.")

(defun drover-dropped-names (names &optional count)
  "Return NAMES, strings naming what a cap dropped, as a warning names them.
The first `drover-dropped-named', each quoted on a line of 60
characters at most, then how many more of COUNT, by default how many
NAMES there are."
  (let* ((count (or count (length names)))
         (named (mapcar (lambda (name)
                          (format "\"%s\"" (or (drover-bound-line (format "%s" (or name "")) 60) "")))
                        (seq-take names drover-dropped-named)))
         (more (- count (length named))))
    (concat (string-join named ", ")
            (cond ((<= more 0) "")
                  (named (format " and %d more" more))
                  (t (format "%d" more))))))

(defun drover-warn-dropped (key format-string &rest args)
  "Warn, as `drover-warn', that a cap dropped or left out what ARGS name.
KEY names the occasion, such as the cap and the list it bounds: a
warning of one KEY comes once in `drover-error-interval' seconds at
most.  FORMAT-STRING and ARGS are as for `format-message'.  Return
non-nil when it warned."
  (when (drover--report-due-p (cons 'dropped key))
    (apply #'drover-warn format-string args)
    t))

(defun drover-run-steps (steps then &optional else)
  "Run asynchronous STEPS in order, then call THEN with no argument.
STEPS is a list of (LABEL . FUNCTION): FUNCTION is called with NEXT, a
function of no argument it calls once its request settled, whichever
way.  A step that signals, or that has not called NEXT after
`drover-step-timeout' seconds, is reported with `drover-warn', naming
LABEL, and the next step runs; NEXT called late, or twice, does
nothing.  With ELSE, NEXT accepts a failure string, and a failure or
timeout calls ELSE instead of advancing.  THEN or ELSE runs once."
  (if (null steps)
      (funcall then)
    (let* ((label (caar steps))
           (settled nil)
           (timer nil)
           (next (lambda (&optional failure)
                   (unless settled
                     (setq settled t)
                     (when timer (cancel-timer timer))
                     (if (and failure else) (funcall else failure)
                       (when failure (drover-warn "%s" failure))
                       (drover-run-steps (cdr steps) then else))))))
      (setq timer (run-at-time drover-step-timeout nil
                               (lambda ()
                                 (drover-with-reporting "prompt steps"
                                   (unless settled
                                     (funcall next (format "Timed out setting %s" label)))))))
      (condition-case err
          (funcall (cdar steps) next)
        (error
         (unless settled
           (funcall next (format "Could not set %s: %s" label (drover-error-message err)))))))))

;;;; Git branches

(defcustom drover-branch-ttl 30
  "Seconds `drover-git-branch' trusts what it read of a directory's HEAD.
Past them, it looks at the file's status again, and reads it only when
it changed; so does a refresh of the sessions (see
`drover-git-look-again'), once per directory."
  :type 'natnum
  :group 'drover)

(cl-defstruct (drover--git-entry (:constructor drover--git-entry-make)
                                 (:copier nil))
  "What `drover-git-branch' read of a directory."
  ;; First, whatever the version: see `drover-layout-current-p'.
  (stamp (drover-layout 'drover--git-entry)
         :documentation "The layout it was made of, as `drover-layout' tells it.")
  (directory nil :documentation "The directory, expanded.")
  (far nil :documentation "Non-nil when read in the background (see `drover--git-read-far').")
  (branch nil :documentation "Its branch, or a short commit when detached.")
  (head nil :documentation "The file name of the HEAD of its worktree, nil outside Git.")
  (status nil :documentation "The status of that file when read (see `drover--git-head-status').")
  (default nil :documentation "The default branch of its repository, for a far one.")
  (look nil :documentation "The look its status was last compared at (see `drover--git-look').")
  (time nil :documentation "When it was, a float time, or nil before."))

(drover-note-layout 'drover--git-entry)

(defvar drover--git-heads (make-hash-table :test #'equal)
  "Directories mapped to what was read of them, each a `drover--git-entry'.
A directory is found by its expanded name, and by the absolute name it
was asked by, which share the entry.  One of another version of drover
is made anew once asked for (see `drover--git-entry').")

(defvar drover--git-look 0
  "How many times `drover-git-look-again' asked for HEAD files to be looked at.")

;; Read from the file system: views ask as they draw, and must never
;; wait for a Git process.  Nor for a network share: a look at a file
;; there takes from a millisecond to seconds, over a VPN or once the
;; share slept, and Emacs does nothing else meanwhile.  A directory on
;; another volume, or whose look once was slow, is far: a batch Emacs
;; reads it, and what was read last shows until it answers.

(defvar drover--git-slow 0.2
  "Seconds of a look at a directory's HEAD past which the directory is far.
Those Emacs collected garbage for do not count.")

(defconst drover--git-far-limit 100
  "Directories one batch Emacs reads at most, the others after them.")

(defvar drover--git-far-due nil
  "The entries of `drover--git-heads' to read far away, latest asked first.")

(defvar drover--git-far-timer nil
  "The timer starting to read `drover--git-far-due', or nil.")

(defvar drover--git-far-reading nil
  "Non-nil while a batch Emacs reads far directories.")

(defun drover--volume (file)
  "Return the volume FILE is on, as its name alone tells, or nil.
A share by its UNC name, a drive, or a directory where systems mount
volumes, such as /Volumes/Share."
  (cond ((string-match "\\`//[^/]+/[^/]+" file) (match-string 0 file))
        ((string-match "\\`[a-zA-Z]:" file) (downcase (match-string 0 file)))
        ((string-match "\\`/\\(?:Volumes\\|mnt\\|media\\|net\\|run/media/[^/]+\\)/[^/]+" file)
         (match-string 0 file))))

(defun drover--other-volume-p (directory)
  "Return non-nil when DIRECTORY is on another volume than the home directory.
As its name tells, or that of a link on the way to it (see
`drover--volume'): nothing on that volume is looked at."
  (let* ((home (drover--volume (expand-file-name "~/")))
         (file (file-name-as-directory (expand-file-name directory)))
         (other-p (lambda (name)
                    (when-let* ((volume (drover--volume name)))
                      (not (equal volume home)))))
         (root (lambda (name) (if (string-match "\\`\\(?:[a-zA-Z]:\\)?/" name) (match-end 0) (length name))))
         (start (funcall root file))
         (links 0)
         (other (funcall other-p file))
         (slash nil))
    (while (and (not other) (setq slash (string-search "/" file start)))
      (let* ((name (substring file 0 slash))
             (target (and (< links 20) (ignore-errors (file-symlink-p name)))))
        (if (not target)
            (setq start (1+ slash))
          (setq file (file-name-as-directory
                      (expand-file-name (substring file (1+ slash))
                                        (expand-file-name target (file-name-directory name))))
                start (funcall root file)
                other (funcall other-p file)
                links (1+ links)))))
    other))

(defun drover--git-entry (directory)
  "Return the entry of DIRECTORY in `drover--git-heads', made when missing."
  (cl-flet ((kept (name)
              (let ((entry (gethash name drover--git-heads)))
                (and (drover-layout-current-p entry 'drover--git-entry) entry))))
    (or (kept directory)
        (let* ((normal (file-name-as-directory (expand-file-name directory)))
               (entry (or (kept normal)
                          (puthash normal (drover--git-entry-make :directory normal
                                                                  :far (drover--other-volume-p normal))
                                   drover--git-heads))))
          ;; Asked again by the same name, as backends do, it is found
          ;; without expanding it.
          (when (file-name-absolute-p directory)
            (puthash directory entry drover--git-heads))
          entry))))

(defun drover--git-cached (table directory reader)
  "Return what READER reads of DIRECTORY, kept in TABLE for a while.
It is read again once `drover-branch-ttl' seconds passed.
Nil for a nil or missing directory."
  (when directory
    (let* ((directory (file-name-as-directory (expand-file-name directory)))
           (entry (gethash directory table))
           (now (float-time)))
      (if (and entry (< (- now (cdr entry)) drover-branch-ttl))
          (car entry)
        (let ((value (and (file-directory-p directory)
                          (ignore-errors (funcall reader directory)))))
          (puthash directory (cons value now) table)
          value)))))

(defun drover-git-look-again ()
  "Have `drover-git-branch' look at each directory's HEAD again, once.
A refresh of the sessions begins with it: every branch it reads then is
current, at the cost of a file status per directory, however many
sessions run there."
  (cl-incf drover--git-look))

(defun drover--git-look-at (entry now)
  "Look at the directory of ENTRY, of `drover--git-heads', at NOW.
Its HEAD is read when its status changed, or when none was found: the
worktree is then found anew.  ENTRY takes what was read, in place, and
is far from then on when the look was slow (see `drover--git-slow'), and
read in the background at once, for the default branch too."
  (let ((collecting gc-elapsed))
    (unless (and (drover--git-entry-head entry)
                 (equal (drover--git-head-status (drover--git-entry-head entry)) (drover--git-entry-status entry)))
      (let* ((directory (drover--git-entry-directory entry))
             (head (and (file-directory-p directory)
                        (ignore-errors (drover--git-head directory))))
             (status (and head (drover--git-head-status head))))
        (setf (drover--git-entry-branch entry) (and status (ignore-errors (drover--read-git-head head))))
        (setf (drover--git-entry-head entry) head)
        (setf (drover--git-entry-status entry) status)))
    (when (> (- (float-time) now (- gc-elapsed collecting)) drover--git-slow)
      (setf (drover--git-entry-far entry) t)
      (drover--git-far-ask entry))))

(defun drover-git-branch (directory)
  "Return the Git branch of DIRECTORY, or a short commit when detached, or nil.
It is read from HEAD without running Git, so backends may call it for
every session they list: what was read of a directory is trusted for
`drover-branch-ttl' seconds and until the next refresh of the sessions,
as `drover-git-look-again' tells; then HEAD's file status is compared,
and the file read again only when it changed.  A directory on a network
share is never waited for: what was read of it last is returned, nil at
first, and the sessions there are told changed once a background read
finds another branch (see `drover--git-read-far').  Nil outside Git and
for a missing directory."
  (when directory
    (let ((entry (drover--git-entry directory))
          (now (float-time)))
      (unless (and (drover--git-entry-time entry)
                   (eql (drover--git-entry-look entry) drover--git-look)
                   (< (- now (drover--git-entry-time entry)) drover-branch-ttl))
        (if (drover--git-entry-far entry)
            (drover--git-far-ask entry)
          (drover--git-look-at entry now))
        (setf (drover--git-entry-look entry) drover--git-look)
        (setf (drover--git-entry-time entry) now))
      (drover--git-entry-branch entry))))

;;;;; Directories far away

(autoload 'drover-command-run "drover-command")

(defun drover--git-entries-current (entries)
  "Return those of ENTRIES, a list, that this version of drover made."
  (seq-filter (lambda (entry) (drover-layout-current-p entry 'drover--git-entry)) entries))

(defun drover--git-far-ask (entry)
  "Have the directory of ENTRY, far, read in the background, with others asked now."
  (unless (memq entry drover--git-far-due)
    (push entry drover--git-far-due))
  (unless (or drover--git-far-reading (timerp drover--git-far-timer))
    (setq drover--git-far-timer (run-at-time 0 nil #'drover--git-read-far))))

(defun drover--git-read-far ()
  "Read the directories `drover--git-far-due' in a batch Emacs, one at a time.
Emacs waits neither for it to start nor for the share.  One that fails,
or does not answer in time, leaves what was read before."
  (drover-with-reporting "Git branches"
    (setq drover--git-far-timer nil)
    (when (and drover--git-far-due (not drover--git-far-reading))
      (let* ((due (nreverse (drover--git-entries-current drover--git-far-due)))
             (entries (seq-take due drover--git-far-limit)))
        (setq drover--git-far-due (nreverse (seq-drop due drover--git-far-limit))
              drover--git-far-reading t)
        (condition-case err
            (drover-command-run
             "Git branches"
             (list (expand-file-name invocation-name invocation-directory) "-Q" "--batch"
                   "-l" (file-name-sans-extension (locate-library "drover-git"))
                   "-f" "drover-git-batch"
                   (drover-git-batch-argument (mapcar (lambda (entry) (drover--git-entry-directory entry)) entries)))
             (lambda (result) (drover--git-far-read entries result)))
          (error (setq drover--git-far-reading nil)
                 (signal (car err) (cdr err))))))))

(defun drover--git-far-read (entries result)
  "Take in RESULT, of the batch Emacs that read the directories of ENTRIES.
RESULT is as `drover-command-run' tells it.  The sessions of those whose
branches changed are told changed."
  (setq drover--git-far-reading nil)
  (unwind-protect
      (if (not (eql (plist-get result :exit) 0))
          (drover-report-failure "Git branches"
                                 (list 'error (or (plist-get result :failure)
                                                  (drover-bound-line (plist-get result :errors))
                                                  (format "exit %s" (plist-get result :exit)))))
        (let ((read (drover-git-batch-results (plist-get result :output)))
              (changed nil))
          (dolist (entry (drover--git-entries-current entries))
            (when-let* ((found (assoc (drover--git-entry-directory entry) read)))
              (let ((facts (cdr found)))
                (unless (and (equal (drover--git-entry-branch entry) (plist-get facts :branch))
                             (equal (drover--git-entry-head entry) (plist-get facts :head))
                             (equal (drover--git-entry-default entry) (plist-get facts :default)))
                  (push entry changed))
                (setf (drover--git-entry-branch entry) (plist-get facts :branch))
                (setf (drover--git-entry-head entry) (plist-get facts :head))
                (setf (drover--git-entry-status entry) (plist-get facts :status))
                (setf (drover--git-entry-default entry) (plist-get facts :default)))))
          (when changed
            (drover--git-far-changed changed))))
    (when (and drover--git-far-due (not (timerp drover--git-far-timer)))
      (setq drover--git-far-timer (run-at-time 0 nil #'drover--git-read-far)))))

(defun drover--git-far-changed (entries)
  "Tell changed the sessions of this host in the directories of ENTRIES.
The live ones are asked of their backends again; the older and archived
ones fetched are given their branches here, their backends reading them
only as they are fetched."
  (let ((entry-of (lambda (record)
                    (and (drover-session-p record)
                         (null (drover-session-host record))
                         (drover-session-directory record)
                         (car (memq (drover--git-entry (drover-session-directory record)) entries)))))
        (refetched nil)
        (keys nil))
    (cl-flet ((again (fetched)
                (mapcar (pcase-lambda (`(,backend . ,records))
                          (cons backend
                                (mapcar (lambda (record)
                                          (let ((entry (funcall entry-of record)))
                                            (if (or (null entry)
                                                    (equal (drover--git-entry-branch entry) (drover-session-branch record)))
                                                record
                                              (cl-pushnew backend refetched)
                                              (let ((copy (drover-copy-record record)))
                                                (setf (drover-session-branch copy) (drover--git-entry-branch entry))
                                                (drover--bound-record copy)))))
                                        records)))
                        fetched)))
      (setq drover--history (again drover--history)
            drover--archived (again drover--archived)))
    (when refetched
      (drover--fetched-changed))
    (when (drover--index-current)
      (maphash (lambda (key record)
                 (when (funcall entry-of record)
                   (push key keys)))
               (drover--index-records drover--index)))
    (dolist (key keys)
      (drover-backend-changed (car key) (cdr key)))
    (dolist (backend refetched)
      (drover-backend-changed backend))))

(defvar drover--default-branches (make-hash-table :test #'equal)
  "Directories mapped to (BRANCH . TIME), as `drover-git-default-branch' read them.")

(defun drover-git-directory-cached (directory)
  "Return the Git directory of the worktree of DIRECTORY, or nil outside Git.
As `drover-git-branch' found it, read again as it reads branches again:
asked for every session, each directory is looked for once in a while,
which a directory on a network share makes slow."
  (when (and directory (drover-git-branch directory))
    (when-let* ((head (drover--git-entry-head (drover--git-entry directory))))
      (file-name-directory head))))

(defun drover-git-default-branch (directory &optional wait)
  "Return the default branch of the repository of DIRECTORY, or nil when unknown.
It is the branch the HEAD of a remote names, origin's first, read
without running Git and kept `drover-branch-ttl' seconds, so that views
may ask for it as they draw.  A directory on a network share is read in
the background, as `drover-git-branch' reads it, but with WAIT, for a
command that acts on what it tells.  Nil outside Git, for a missing
directory, and for a repository whose remotes record no HEAD."
  (when directory
    (let ((entry (and (not wait) (drover--git-entry directory))))
      (if (and entry (drover--git-entry-far entry))
          (progn (drover-git-branch directory)
                 (drover--git-entry-default entry))
        (drover--git-cached drover--default-branches directory #'drover--read-git-default-branch)))))

(defcustom drover-default-branches '("main" "master")
  "Branches taken for the default one of a repository whose own is unknown.
See `drover-session-default-branch-p'."
  :type '(repeat string)
  :group 'drover)

(defun drover-session-default-branch-p (session)
  "Return non-nil when SESSION works on the default branch of its repository.
The default branch is the one a remote of the repository names (see
`drover-git-default-branch'), else one of `drover-default-branches'.
For a session of another host, it is the one its owner read, which the
record tells (`drover-session-default-branch'): its directory is on
that host, and this host's file system is never looked at for it.  Nil
for a session without a branch."
  (when-let* ((branch (drover-session-branch session)))
    (if-let* ((default (if (drover-session-host session)
                           (drover-session-default-branch session)
                         (drover-git-default-branch (drover-session-directory session)))))
        (equal branch default)
      (and (member branch drover-default-branches) t))))

(defun drover-session-local-directory (session)
  "Return the directory of SESSION when it is one of this host, else nil.
A session of another host runs in a directory of that host, which this
host's file system must not be asked about, nor commands run in."
  (and (not (drover-session-host session))
       (drover-session-directory session)))

(defun drover-relative-file-name (file directory)
  "Return FILE named relative to DIRECTORY when under it, else FILE.
Compared as names, the files may be gone.  For the files a session
changed, DIRECTORY its own, on this host."
  (if (and directory (file-name-absolute-p file)
           (string-prefix-p (file-name-as-directory (expand-file-name directory))
                            (expand-file-name file)))
      (file-relative-name file directory)
    file))

;;;; The session at point

(defvar-local drover-session-at-point-function nil
  "Function of no argument returning the session at point, or nil.
Every list of sessions sets it in its buffer, and so does every buffer
belonging to one session, such as a prompt buffer, to return that
session.")

(defvar drover-session-keys-mode)

(defun drover-session-at-point (&optional noerror)
  "Return the session at point.
Without one, signal a `user-error', or return nil when NOERROR is
non-nil."
  (or (and drover-session-at-point-function
           (funcall drover-session-at-point-function))
      (unless noerror
        (user-error "No session at point"))))

(defun drover-session-list-p ()
  "Return non-nil when the current buffer lists sessions.
Drover's views are lists, and so are the buffers where
`drover-session-keys-mode' is on, the lists of other front ends."
  (or drover-view-p (bound-and-true-p drover-session-keys-mode)))

(defvar-local drover-beside-session-p nil
  "Non-nil in a view about sessions that shows no conversation of theirs.
Such as the side list of a session's items, a comparison of attempts or
a review of changes.  The view tells a session at point, for commands to
act on, but does not show it (see `drover-window-shows-session-p').")

(defun drover-window-shows-session-p (window session)
  "Return non-nil when WINDOW shows SESSION.
WINDOW shows SESSION's buffer (see `drover-session-buffer'), or a buffer
telling SESSION as its own (see `drover-session-at-point-function'),
such as the view of a session of another host, or its conversation in
another front end.  The session at point of a list is merely its row,
and does not count, nor does that of a view about the session beside its
conversation (see `drover-beside-session-p')."
  (let ((buffer (window-buffer window)))
    (or (eq buffer (drover-session-buffer session))
        (when-let* ((shown (with-current-buffer buffer
                             (and (not (drover-session-list-p))
                                  (not drover-beside-session-p)
                                  (drover-session-at-point t)))))
          (or (equal (drover-session-key shown) (drover-session-key session))
              (when-let* ((engine (drover-session-engine-key session)))
                (equal (drover-session-engine-key shown) engine)))))))

(defvar-local drover-selected-sessions-function nil
  "Function of no argument returning the sessions the user selected, or nil.
A list of sessions sets it to return those its active region selects,
as drover's list does; nil stands for no selection, and the commands
acting on selected sessions then act on the session at point.")

(defun drover-selected-sessions (&optional noerror)
  "Return the sessions selected in the current buffer, else the session at point.
The selection is what `drover-selected-sessions-function' returns, such
as the sessions an active region selects in drover's list.  Without
one, the value lists the session at point alone; without that either,
signal a `user-error', or return nil when NOERROR is non-nil."
  (or (and drover-selected-sessions-function
           (funcall drover-selected-sessions-function))
      (when-let* ((session (drover-session-at-point noerror)))
        (list session))))

(defun drover--running-p (session)
  "Return non-nil when SESSION runs a turn, which can be interrupted.
Its turn, not what it shows (see `drover-session-turn-active-p'): work
left running after its turn is no turn to interrupt."
  (drover-session-turn-active-p session))

(defun drover--ended-unseen-p (session)
  "Return non-nil when SESSION ended a turn the user did not see."
  (memq (drover-session-status session) '(done failed)))

(defun drover--selected-for (operation &optional applies doing)
  "Return the sessions a command performing OPERATION acts on.
They are the selected sessions (see `drover-selected-sessions'), as a
session alone or a list of several.  Of several, only those whose
backend performs OPERATION, a keyword (see `drover-supports-p'), unless
OPERATION is nil, and for which APPLIES, a function of a session,
returns non-nil, are kept: a region sweeping over sessions means those
it applies to.  A session alone is kept whatever: its backend tells
what it cannot do.  Signal a `user-error' when none of several is kept,
DOING telling what none does, such as \"runs a turn\"."
  (let ((sessions (drover-selected-sessions)))
    (if (null (cdr sessions))
        (car sessions)
      (or (seq-filter (lambda (session)
                        (and (or (null operation) (drover-supports-p session operation))
                             (or (null applies) (funcall applies session))))
                      sessions)
          (user-error "None of the %d selected sessions %s" (length sessions) doing)))))

(defun drover--session-names (sessions)
  "Return the titles of SESSIONS, each on one line and cut short, joined by commas."
  (mapconcat (lambda (session)
               (truncate-string-to-width
                (replace-regexp-in-string "[\n\r\t]+" " "
                                          (format "%s" (drover-session-display-title session)))
                40 nil nil (truncate-string-ellipsis)))
             sessions ", "))

(defconst drover--confirm-named 5
  "Sessions a confirmation names at most, the others counted.")

(defun drover--confirm (verb sessions &optional suffix strongly)
  "Ask whether to VERB SESSIONS, signalling a `user-error' unless the user agrees.
SESSIONS is a session or a list of them.  VERB is capitalized, such
as \"Archive\", and SUFFIX, such as \" for good\", follows what it acts
on: a session by its title, several by their count, then their
titles, as \"Archive 3 sessions: A, B, C? \", the first
`drover--confirm-named' of them, the others counted.  With STRONGLY, the
answer is typed in full."
  (let ((sessions (if (drover-session-p sessions) (list sessions) sessions)))
    (unless (funcall (if strongly #'yes-or-no-p #'y-or-n-p)
                     (if (cdr sessions)
                         (format "%s %d sessions%s: %s%s? " verb (length sessions) (or suffix "")
                                 (drover--session-names (seq-take sessions drover--confirm-named))
                                 (if (> (length sessions) drover--confirm-named)
                                     (format " and %d more" (- (length sessions) drover--confirm-named))
                                   ""))
                       (format "%s %s%s? " verb (drover-session-display-title (car sessions))
                               (or suffix ""))))
      (user-error "Abort"))))

(defun drover--confirms-property (operation)
  "Return the property telling that a backend confirms OPERATION later.
Such as :archive-confirms for :archive (see `drover-register-backend')."
  (intern (concat (symbol-name operation) "-confirms")))

(defun drover--request-kind (session operation)
  "Return what OPERATION on SESSION is, for `drover--bulk-start'.
`batched' for a backend batching its requests (:batches), `confirmed'
for one confirming OPERATION later, else `request'."
  (cond ((drover-backend-property session :batches) 'batched)
        ((drover-backend-property session (drover--confirms-property operation)) 'confirmed)
        (t 'request)))

(defun drover--call-confirming (session operation then else)
  "Perform OPERATION on SESSION; call THEN once it took, ELSE if refused.
OPERATION is a keyword.
A backend confirming OPERATION later (see `drover--confirms-property')
is given THEN and ELSE; otherwise THEN is called once OPERATION
returned.  ELSE receives a message, bounded here."
  (if (drover-backend-property session (drover--confirms-property operation))
      (drover-backend-call session operation then
                           (lambda (message)
                             (funcall else (or (drover-bound-line message drover-error-length)
                                               "refused"))))
    (drover-backend-call session operation)
    (funcall then)))

(defun drover--act (sessions operation done &rest properties)
  "Perform OPERATION on SESSIONS, a session or a list, and say so.
OPERATION is a keyword, the backend operation, or a function of a
session.  DONE is a format string for what was done, given the title of
a session or a count of sessions, such as \"Archived %s\".  A session
alone failing signals, as `drover-backend-call' does; of a list, each
session is acted on whatever happens to the others, and those failing
are named after how many were acted on.  Acting on a list in a buffer
selecting sessions ends its selection.

PROPERTIES are a plist.  :note is a function of what OPERATION returned
for a session alone and of nil, returning a note on the outcome, or nil,
which follows what was done.  The others tell how to act on a list, as
`drover--bulk-start' does: :verb, :step, :kind, :finish and :notes.
Without :step, OPERATION is the step, a request to the backend for a
keyword, which a backend may confirm later (see
`drover--confirms-property'), otherwise work in Emacs."
  (if (drover-session-p sessions)
      (let* ((title (drover-session-display-title sessions))
             (value (if (keywordp operation)
                        (drover--call-confirming
                         sessions operation #'ignore
                         (lambda (message)
                           (drover-with-reporting (drover--operation-name operation)
                             (drover-warn "Could not %s %s: %s"
                                          (drover--operation-name operation) title message))))
                      (funcall operation sessions)))
             (note (plist-get properties :note)))
        (drover-message "%s" (concat (format done title)
                                     (when-let* ((text (and note (funcall note value nil))))
                                       (concat "; " text)))))
    ;; Done with the selection, as Magit's commands are: kept, it would
    ;; select other sessions once these went.
    (when drover-selected-sessions-function
      (deactivate-mark))
    (drover--bulk-start
     sessions done
     (or (plist-get properties :verb) "Acting on")
     (or (plist-get properties :step)
         (if (keywordp operation)
             (lambda (session settle)
               (drover--call-confirming session operation
                                        (lambda () (funcall settle t))
                                        (lambda (message) (funcall settle nil message))))
           (lambda (session settle)
             (funcall settle t (funcall operation session)))))
     (or (plist-get properties :kind)
         (if (keywordp operation)
             (lambda (session) (drover--request-kind session operation))
           (lambda (_session) 'local)))
     (plist-get properties :finish)
     (plist-get properties :notes))))

;;;; Acting on several sessions

;; A selection may hold thousands of sessions, as when the user
;; archives all those a list shows.  Acting on all of them in the
;; command kept Emacs for minutes, each request and buffer closed in
;; turn, and then the answers all at once.  An action on several
;; sessions is a job, `drover--bulk', run in slices of a few
;; milliseconds from a timer, between which Emacs redisplays and reads
;; input: a few requests in flight at most, the next sent as answers
;; come, the buffers of sessions archived closed a few at a time.
;; Echo area tells its progress, `drover-stop-actions' stops it, and
;; one bounded line reports it at the end.  A small selection, done in
;; the first slice, is done and reported in the command, as before.
;; What sessions report as they change goes to the index as any change
;; does, coalesced: lists draw once things settle (see
;; `drover-changed-hook').

(defcustom drover-bulk-requests 8
  "Most requests drover keeps in flight acting on several sessions.
Acting on a selection, a backend's action that is a request answered
later, such as OpenCode's archive, is sent for this many sessions at
most, the next as answers come; a request of which no answer is
awaited, for this many per hundredth of a second."
  :type 'natnum
  :group 'drover)

(defcustom drover-bulk-timeout 120
  "Seconds drover awaits a backend's answer to an action on a session.
Acting on several sessions, a session whose backend has not told
whether its action took in this time is reported as failed, so that
the others go on."
  :type 'number
  :group 'drover)

(defconst drover--bulk-slice 0.008
  "Seconds of work a slice of an action on several sessions takes at most.")

(defconst drover--bulk-least 4
  "Sessions a slice acts on at least, however long they take.
A selection of this many is acted on in the command, as one alone.")

(defconst drover--bulk-pace 0.01
  "Seconds between slices sending requests whose answers are not awaited.")

(defconst drover--bulk-progress-delay 0.5
  "Seconds an action on several sessions runs before its progress shows.")

(defconst drover--bulk-progress-interval 0.25
  "Seconds at least between two messages of an action's progress.")

(defconst drover--bulk-batch-flight 512
  "Answers awaited at most of backends batching their requests (:batches).
Such a backend sends one request for many sessions, as a peer's proxy
does, so that more may be in flight than `drover-bulk-requests'.")

(defconst drover--bulk-named 3
  "Failures a report names, and notes it gives one by one, at most.")

(cl-defstruct (drover--bulk (:constructor drover--bulk-make)
                            (:copier nil))
  "An action on several sessions, run in slices (see `drover--bulk-run')."
  ;; First, whatever the version: see `drover-layout-current-p'.
  (stamp (drover-layout 'drover--bulk 'drover-session)
         :documentation "The layouts of the types it was made of, as `drover-layout' tells them.")
  (verb nil :documentation "What it does, for its progress, such as \"Archiving\".")
  (done nil :documentation "A format string for what was done, such as \"Archived %s\".")
  (step nil :documentation "Function of a session and SETTLE acting on the session.")
  (kind nil :documentation "Function of a session telling what acting on it is.
`confirmed', `request' or `local'.")
  (finish nil :documentation "Function of a session settled and its value, or nil.
It runs in slices.")
  (notes nil :documentation "Function of the notes, (VALUE . TITLE), returning texts, or nil.")
  (queue nil :documentation "The sessions not acted on yet, in order.")
  (keys nil :documentation "The keys of the sessions it acts on, a hash table.")
  (total 0 :documentation "How many sessions it acts on.")
  (flight 0 :documentation "How many answers it awaits.")
  (batched 0 :documentation "How many of those its backends batch.")
  (waiting nil :documentation "The sessions whose answers it awaits, by key.
Each is (DEADLINE . SETTLE).")
  (settled 0 :documentation "How many sessions settled, whichever way.")
  (finishing nil :documentation "The sessions settled to finish, (SESSION . VALUE), newest first.")
  (noted nil :documentation "The notes on outcomes, (VALUE . TITLE), newest first.")
  (failures nil :documentation "The first sessions that failed, with their messages, newest first.")
  (failed 0 :documentation "How many sessions failed.")
  (title nil :documentation "The title of the last session acted on, for a report of one.")
  (started nil :documentation "When it started, a float time.")
  (shown nil :documentation "When its progress last showed, or nil.")
  (stopped nil :documentation "Non-nil once stopped, the sessions not acted on left.")
  (async nil :documentation "Non-nil once the command starting it returned."))

(drover-note-layout 'drover--bulk)

(defvar drover--bulk-jobs nil
  "The actions on several sessions running, oldest first.")

(defvar drover--bulk-timer nil
  "Timer running the next slice of the actions on several sessions.")

(defvar drover--bulk-due nil
  "When `drover--bulk-timer' runs, a float time.")

(defun drover--bulk-current ()
  "Return the actions on several sessions running.
Those made by another version of drover are dropped."
  (let ((stale (seq-remove (lambda (job) (drover-layout-current-p job 'drover--bulk))
                           drover--bulk-jobs)))
    (when stale
      (setq drover--bulk-jobs (seq-difference drover--bulk-jobs stale #'eq))
      (drover-stale-layout "action on several sessions")))
  drover--bulk-jobs)

(defun drover--bulk-start (sessions done verb step kind &optional finish notes)
  "Act on SESSIONS, a list, in slices, and report it once all settled.
DONE is a format string for what was done, given a title or a count of
sessions, such as \"Archived %s\"; VERB tells the progress, such as
\"Archiving\".  STEP is a function of a session and SETTLE, which it
calls once, sooner or later, with non-nil and a value once the session
was acted on, or nil and a message, a line, when it failed; a step
signalling fails.  KIND, a function of a session, tells what STEP is:
`confirmed', a request whose answer is awaited, of which
`drover-bulk-requests' are in flight at most; `request', one whose
answer is not, as many sent per hundredth of a second at most;
`batched', a request whose answer is awaited, gathered with others into
one by its backend, of which `drover--bulk-batch-flight' are in flight at
most; or `local', work in Emacs.  FINISH, if any, is a function of a
session and its value, run in slices once the session settled, as
closing its buffer: what it returns is noted instead.  NOTES, if any, is
a function of the notes, the non-nil values (VALUE . TITLE) in order,
returning the texts the report gives after what was done.

A session listed twice, or acted on already by an action of DONE still
running, is acted on once: when all are, that is all said.  The first
slice runs at once: a selection done in it is reported before this
returns."
  (let* ((keys (make-hash-table :test #'equal))
         (others (seq-filter (lambda (job) (equal (drover--bulk-done job) done))
                             (drover--bulk-current)))
         (queue (seq-filter (lambda (session)
                              (let ((key (drover-session-key session)))
                                (unless (or (gethash key keys)
                                            (seq-some (lambda (job) (gethash key (drover--bulk-keys job)))
                                                      others))
                                  (puthash key t keys))))
                            sessions))
         (job (drover--bulk-make :verb verb :done done :step step :kind kind
                                 :finish finish :notes notes :queue queue :keys keys
                                 :total (length queue) :waiting (make-hash-table :test #'equal)
                                 :started (float-time))))
    (if (and sessions (null queue))
        (drover-message "%s %s already" verb (if (cdr sessions)
                                                 (format "%d sessions" (length sessions))
                                               (drover-session-display-title (car sessions))))
      (setq drover--bulk-jobs (append drover--bulk-jobs (list job)))
      (drover--bulk-run)
      (when (memq job drover--bulk-jobs)
        (setf (drover--bulk-async job) t)))))

(defun drover--bulk-over-p (job)
  "Return non-nil when nothing is left to do of JOB."
  (and (null (drover--bulk-queue job))
       (zerop (drover--bulk-flight job))
       (null (drover--bulk-finishing job))))

(defun drover--bulk-note (job value title)
  "Note VALUE, of the session of TITLE, for the report of JOB, unless nil.
Only for a job taking notes (see `drover--bulk-start')."
  (when (and value (drover--bulk-notes job))
    (push (cons value title) (drover--bulk-noted job))))

(defun drover--bulk-settler (job session confirmed)
  "Return the function settling SESSION in JOB, for its step.
It acts once, however often called.  CONFIRMED non-nil tells that JOB
awaits its answer, `batched' when its backend batches it."
  (let ((link (drover-link job))
        (key (drover-session-key session))
        (settled nil))
    (lambda (ok &optional value)
      (unless settled
        (setq settled t)
        (drover-with-reporting "action on several sessions"
          (when-let* ((job (drover-linked link))
                      ((drover-layout-current-p job 'drover--bulk)))
            (when confirmed
              (cl-decf (drover--bulk-flight job))
              (when (eq confirmed 'batched)
                (cl-decf (drover--bulk-batched job)))
              (remhash key (drover--bulk-waiting job)))
            (cl-incf (drover--bulk-settled job))
            (if ok
                (progn
                  (setf (drover--bulk-title job) (drover-session-display-title session))
                  (if (drover--bulk-finish job)
                      (push (cons session value) (drover--bulk-finishing job))
                    (drover--bulk-note job value (drover-session-display-title session))))
              (cl-incf (drover--bulk-failed job))
              (when (<= (drover--bulk-failed job) drover--bulk-named)
                (push (format "%s (%s)" (drover--session-names (list session))
                              (or (drover-bound-line (format "%s" value) drover-error-length)
                                  "failed"))
                      (drover--bulk-failures job))))
            (when (memq job drover--bulk-jobs)
              (if (and (drover--bulk-async job) (drover--bulk-over-p job))
                  (drover--bulk-end job)
                (drover--bulk-schedule 0)))))))))

(defun drover--bulk-capacity (kind sent)
  "Return non-nil when a session of KIND may be acted on now.
SENT is how many requests whose answers are not awaited this slice sent."
  (pcase kind
    ('confirmed (< (apply #'+ (mapcar (lambda (job) (- (drover--bulk-flight job) (drover--bulk-batched job)))
                                      drover--bulk-jobs))
                   (max 1 drover-bulk-requests)))
    ('batched (< (apply #'+ (mapcar #'drover--bulk-batched drover--bulk-jobs))
                 drover--bulk-batch-flight))
    ('request (< sent (max 1 drover-bulk-requests)))
    (_ t)))

(defun drover--bulk-expire (job now)
  "Fail the sessions of JOB whose answers did not come by NOW."
  (let ((late nil))
    (maphash (lambda (_key entry) (when (< (car entry) now) (push (cdr entry) late)))
             (drover--bulk-waiting job))
    (dolist (settle late)
      (funcall settle nil (format "no answer after %s seconds" drover-bulk-timeout)))))

(defun drover--bulk-run ()
  "Run a slice of the actions on several sessions, and schedule the next.
A slice finishes sessions settled (see `drover--bulk-start'), then acts
on the next ones, as long as requests may go and for
`drover--bulk-slice' seconds, `drover--bulk-least' sessions at least."
  (drover-with-reporting "action on several sessions"
    (when (timerp drover--bulk-timer)
      (cancel-timer drover--bulk-timer))
    (setq drover--bulk-timer nil)
    (let* ((now (float-time))
           (deadline (+ now drover--bulk-slice))
           (count 0)
           (sent 0)
           (paced nil)
           (drover--archive-deferring t)
           (drover--archive-checking (or drover--archive-checking t)))
      (cl-labels ((more () (or (< count drover--bulk-least) (< (float-time) deadline)))
                  (finish (job)
                    (when-let* ((finishing (drover--bulk-finishing job)))
                      (setf (drover--bulk-finishing job) nil)
                      (setq finishing (nreverse finishing))
                      (while (and finishing (more))
                        (pcase-let ((`(,session . ,value) (pop finishing)))
                          (cl-incf count)
                          (drover--bulk-note job
                                             (condition-case err
                                                 (funcall (drover--bulk-finish job) session value)
                                               (error (cons 'failed (drover-error-message err))))
                                             (drover-session-display-title session))))
                      ;; Those left, and any settled meanwhile, newest first.
                      (setf (drover--bulk-finishing job)
                            (append (drover--bulk-finishing job) (nreverse finishing))))))
        (dolist (job (copy-sequence (drover--bulk-current)))
          (drover--bulk-expire job now)
          (finish job)
          (while (and (drover--bulk-queue job) (not (drover--bulk-stopped job)) (more)
                      (let ((kind (funcall (drover--bulk-kind job) (car (drover--bulk-queue job)))))
                        (or (drover--bulk-capacity kind sent)
                            (progn (when (eq kind 'request) (setq paced t))
                                   nil))))
            (let* ((session (pop (drover--bulk-queue job)))
                   (kind (funcall (drover--bulk-kind job) session))
                   (settle (drover--bulk-settler job session (and (memq kind '(confirmed batched)) kind))))
              (cl-incf count)
              (pcase kind
                ((or 'confirmed 'batched)
                 (cl-incf (drover--bulk-flight job))
                 (when (eq kind 'batched)
                   (cl-incf (drover--bulk-batched job)))
                 (puthash (drover-session-key session) (cons (+ (float-time) drover-bulk-timeout) settle)
                          (drover--bulk-waiting job)))
                ('request (cl-incf sent)))
              (condition-case err
                  (funcall (drover--bulk-step job) session settle)
                (error (funcall settle nil (drover-error-message err))))))
          ;; Those settled at once, such as archived by drover.
          (finish job)
          (when (drover--bulk-stopped job)
            (setf (drover--bulk-queue job) nil))
          (if (drover--bulk-over-p job)
              (drover--bulk-end job)
            (drover--bulk-progress job))))
      (unless drover--bulk-jobs
        (drover--archive-flush))
      (drover--bulk-schedule-next paced))))

(defun drover--bulk-schedule (delay)
  "Run a slice of the actions on several sessions in DELAY seconds, or sooner."
  (let ((due (+ (float-time) delay)))
    (unless (and (timerp drover--bulk-timer) drover--bulk-due (<= drover--bulk-due due))
      (when (timerp drover--bulk-timer)
        (cancel-timer drover--bulk-timer))
      (setq drover--bulk-timer (run-at-time delay nil #'drover--bulk-run)
            drover--bulk-due due))))

(defun drover--bulk-schedule-next (paced)
  "Schedule the next slice of the actions on several sessions, if any is due.
After `drover-slice-delay' while sessions may be acted on or finished
now, so that Emacs reads its processes between slices; after
`drover--bulk-pace' seconds when PACED, requests whose answers are not
awaited having been sent as many as may be; otherwise in a second, to
fail answers late, the answers that come running slices sooner."
  (when drover--bulk-jobs
    (cond ((seq-some (lambda (job)
                       (or (drover--bulk-finishing job)
                           (and (drover--bulk-queue job)
                                (drover--bulk-capacity
                                 (funcall (drover--bulk-kind job) (car (drover--bulk-queue job))) 0)
                                (not paced))))
                     drover--bulk-jobs)
           (drover--bulk-schedule drover-slice-delay))
          (paced (drover--bulk-schedule drover--bulk-pace))
          (t (drover--bulk-schedule 1)))))

(defun drover--bulk-progress (job)
  "Tell in the echo area how far JOB is, now and then, once it took a while.
Not while the minibuffer is in use, nor in the log of messages."
  (let ((now (float-time)))
    (when (and (drover--bulk-async job)
               (> (- now (drover--bulk-started job)) drover--bulk-progress-delay)
               (or (null (drover--bulk-shown job))
                   (> (- now (drover--bulk-shown job)) drover--bulk-progress-interval))
               (not (active-minibuffer-window)))
      (setf (drover--bulk-shown job) now)
      (let ((message-log-max nil))
        (message "%s %d/%d sessions…  %s stops" (drover--bulk-verb job)
                 (drover--bulk-settled job) (drover--bulk-total job)
                 (drover--stop-actions-keys))))))

(defun drover--stop-actions-keys ()
  "Return the keys running `drover-stop-actions', as the echo area tells them.
Its own global key, if any, else its entry in `drover-dispatch' after
that menu's global key, else its name after the key of
`execute-extended-command'."
  (or (and (where-is-internal #'drover-stop-actions nil t)
           (substitute-command-keys "\\[drover-stop-actions]"))
      (and (fboundp 'drover-dispatch-keys)
           (drover-dispatch-keys #'drover-stop-actions))
      (substitute-command-keys "\\[drover-stop-actions]")))

(defun drover-actions-progress ()
  "Return how far the actions on several sessions running are, or nil.
Such as \"Archiving 340/2202\", one per action, as `drover-dispatch'
shows it beside Stop actions."
  (when-let* ((jobs (drover--bulk-current)))
    (mapconcat (lambda (job)
                 (format "%s %d/%d" (drover--bulk-verb job)
                         (drover--bulk-settled job) (drover--bulk-total job)))
               jobs ", ")))

(defun drover--bulk-report (job)
  "Return the report of JOB, done, on one bounded line."
  (let* ((failed (drover--bulk-failed job))
         (count (- (drover--bulk-settled job) failed))
         (left (- (drover--bulk-total job) (drover--bulk-settled job)))
         (noted (reverse (drover--bulk-noted job)))
         (notes (and noted (funcall (drover--bulk-notes job) noted))))
    (drover-format-message
     "%s"
     (concat (format (drover--bulk-done job)
                     (if (and (= count 1) (zerop failed) (zerop left))
                         (drover--bulk-title job)
                       (format "%d session%s" count (if (= count 1) "" "s"))))
             (when (drover--bulk-stopped job)
               (format "; stopped, %d left as they were" left))
             (mapconcat (lambda (text) (concat "; " text)) (delq nil notes) "")
             (when (> failed 0)
               (concat (if (> failed 1) (format "; %d failed: " failed) "; failed for ")
                       (string-join (reverse (drover--bulk-failures job)) ", ")
                       (when (> failed drover--bulk-named)
                         (format " and %d more" (- failed drover--bulk-named)))))))))

(defun drover--bulk-end (job)
  "Report JOB, done, and forget it.
In the command that started it, as a message; later, as a warning
when sessions failed, the report then being the only trace."
  (setq drover--bulk-jobs (delq job drover--bulk-jobs))
  (unless drover--bulk-jobs
    (drover--archive-flush))
  (let ((report (drover--bulk-report job)))
    (if (and (drover--bulk-async job) (> (drover--bulk-failed job) 0))
        (drover-warn "%s" report)
      (message "%s" report))))

(defun drover-stop-actions ()
  "Stop the actions on several sessions in progress, as archiving a selection.
The sessions not acted on yet are left as they are; those whose answers
are awaited settle, and the buffers of those archived still close.
Each action then reports what it did."
  (interactive)
  (unless (drover--bulk-current)
    (user-error "No action on several sessions in progress"))
  (dolist (job drover--bulk-jobs)
    (setf (drover--bulk-stopped job) t))
  (drover--bulk-run))

(defun drover--archive-kind (session)
  "Return what archiving SESSION is, for `drover--bulk-start'."
  (cond ((drover-session-archived-p session) 'local)
        ((drover--native-archive-p session)
         (drover--request-kind session :archive))
        (t 'local)))

(defun drover--archive-step (session settle)
  "Archive SESSION as `drover-archive-session' does, then SETTLE.
Its buffer is closed later, by `drover--archive-finish'.
For `drover--bulk-start': SETTLE is given t once SESSION is archived,
its buffer to close (see `drover--archive-finish'), or nil when a
confirmation came once SESSION was restored meanwhile, or when SESSION
was archived already."
  (let ((title (drover-session-display-title session)))
    (cond
     ((drover-session-archived-p session) (funcall settle t nil))
     ((and (drover--native-archive-p session) (drover-backend-property session :archive-confirms))
      (let ((key (drover-session-key session))
            (token (list 'archive))
            (asked nil))
        (cl-flet ((settle-token ()
                    ;; Non-nil when this archive is still the one awaited.
                    (when (eq (alist-get key drover--confirming nil nil #'equal) token)
                      (drover--confirming-forget key)
                      t)))
          (setf (alist-get key drover--confirming nil nil #'equal) token)
          (unwind-protect
              (progn
                (drover-backend-call
                 session :archive
                 (lambda ()
                   (drover-with-reporting "archive"
                     (funcall settle t (settle-token))))
                 (lambda (message)
                   (drover-with-reporting "archive"
                     (settle-token)
                     (funcall settle nil (or (drover-bound-line message drover-error-length) "refused")))))
                (setq asked t))
            (unless asked
              (drover--confirming-forget key))))))
     ((drover--native-archive-p session)
      (drover-backend-call session :archive)
      (funcall settle t t))
     ((drover-session-host session)
      (user-error "%s is archived by its host, %s" title (drover-host-label (drover-session-host session))))
     ((not (drover-session-engine-key session))
      (user-error "%s cannot be archived before its conversation is known" title))
     (t
      (drover--archive-own session)
      (funcall settle t t)))))

(defun drover--archive-finish (session close)
  "Close the buffer of SESSION, archived, when CLOSE is non-nil, in a slice.
Return how it went, as `drover--close-archived' tells it."
  (and close (drover--close-archived session)))

(defun drover--archive-notes (noted)
  "Return the notes on closing the buffers of the sessions archived, NOTED.
NOTED lists (OUTCOME . TITLE), OUTCOME as `drover--close-archived'
returns it: told one by one when few, else counted.  Only the outcomes
`drover--archive-note' notes are told."
  (let ((noted (seq-filter (lambda (entry) (drover--archive-note (car entry) (cdr entry))) noted)))
    (if (<= (length noted) drover--bulk-named)
        (mapcar (lambda (entry) (drover--archive-note (car entry) (cdr entry))) noted)
      (let ((kept 0) (waiting 0) (failed 0) (message nil))
        (pcase-dolist (`(,outcome . ,_) noted)
          (pcase outcome
            ('kept (cl-incf kept))
            ('waiting (cl-incf waiting))
            (`(failed . ,text) (cl-incf failed) (setq message (or message text)))))
        (delq nil
              (list (and (> kept 0)
                         (format "the unsent input of %d buffer%s is in the kill ring"
                                 kept (if (= kept 1) "" "s")))
                    (and (> waiting 0)
                         (if (= waiting 1)
                             "1 session waits for you"
                           (format "%d sessions wait for you" waiting)))
                    (and (> failed 0)
                         (format "%d buffer%s open: %s" failed (if (= failed 1) " stays" "s stay")
                                 message))))))))

(defun drover--unarchive-kind (session)
  "Return what restoring SESSION is, for `drover--bulk-start'."
  (cond ((drover--archive-entry session) 'local)
        ((drover-session-archived session)
         (drover--request-kind session :unarchive))
        (t 'local)))

(defun drover--unarchive-step (session settle)
  "Restore SESSION as `drover-unarchive-session' does, then SETTLE.
For `drover--bulk-start'.  A backend confirming restores settles SESSION
once it answered; a session not archived settles at once."
  (cond
   ((and (not (drover--archive-entry session))
         (drover-session-archived session)
         (drover-backend-property session :unarchive-confirms))
    (let ((backend (drover-session-backend session))
          (id (drover-session-id session)))
      (drover-backend-call session :unarchive
                           (lambda ()
                             (drover-with-reporting "unarchive"
                               (drover-archived-left backend id)
                               (funcall settle t)))
                           (lambda (message)
                             (drover-with-reporting "unarchive"
                               (funcall settle nil (or (drover-bound-line message drover-error-length)
                                                       "refused")))))
      (drover--close-cancel session)))
   ((drover-session-archived-p session)
    (drover-unarchive-session session)
    (funcall settle t))
   (t (funcall settle t))))

(defun drover--delete-kind (session)
  "Return what deleting SESSION is, for `drover--bulk-start'."
  (drover--request-kind session :delete))

(defun drover--delete-step (session settle)
  "Delete SESSION as `drover-delete-session' does, then SETTLE.
For `drover--bulk-start'."
  (drover-delete-session session
                         (lambda () (funcall settle t))
                         (lambda (message) (funcall settle nil message))))

;;;; Prompt actions

(defvar-local drover-prompt-actions nil
  "Prompt actions of the current buffer, as an alist (ACTION . FUNCTION).
ACTION is a symbol such as `send' or `revert', and FUNCTION the command
performing it, called with `call-interactively' in this buffer.  Define
actions with `drover-prompt-define'.  The actions drover knows are:

 send          Send the prompt.
 schedule      Schedule the prompt.
 clear         Erase the prompt being written.
 attach        Attach the region, or a file or buffer.
 slash         Insert a slash command.
 mention       Mention a subagent.
 revert        Stage a revert of what follows point.
 revert-cancel Cancel the staged revert.
 copy-block    Copy the code block at point.
 agent         Choose the agent.
 model         Choose the model.
 effort        Choose the reasoning effort.
 directory     Move the session to another directory.
 compact       Compact the conversation.
 fork          Fork the conversation from point.
 last-answer   Show the start of the last answer.
 open-link     Open the link at point.")

(autoload 'drover-prompt-default-buffer "drover-prompt")

(defcustom drover-default-prompt-buffer-function #'drover-prompt-default-buffer
  "Function of no argument returning the default prompt buffer, or nil.
The prompt actions `agent', `model', `effort' and `directory' apply to
that buffer when the current one has none of its own.  It is called
only when one of these actions runs, so it may create the buffer; menus
deciding whether the actions apply only check that it is set.  The
default is drover's own prompt, the buffer of `drover-prompt-dwim',
created on demand, so those actions choose what the next prompt runs
from anywhere; nil keeps them to prompt buffers and lists."
  :type '(choice (const :tag "None" nil) function)
  :group 'drover)

(defconst drover--default-prompt-actions '(agent model provider effort directory)
  "Prompt actions that fall back on `drover-default-prompt-buffer-function'.")

(defconst drover--backend-prompt-actions '((compact . :compact) (fork . :fork))
  "Prompt actions that, in a list, are backend operations on the session.")

(defconst drover--list-prompt-actions '(agent model provider effort directory last-answer)
  "Prompt actions that, in a list, apply to the buffer of the session at point.
The others edit or read what the user sees in a prompt buffer, the input
or the text at point, and so apply only there.")

(defun drover-prompt-define (action function)
  "Make FUNCTION perform prompt ACTION in the current buffer.
FUNCTION is a command, called with no argument; nil removes ACTION.
See `drover-prompt-actions' for the actions."
  (let ((actions (assq-delete-all action (copy-alist drover-prompt-actions))))
    (setq-local drover-prompt-actions
                (if function (cons (cons action function) actions) actions))))

(defun drover-prompt-defines-p (buffer action)
  "Return non-nil when BUFFER is live and defines prompt ACTION."
  (and (buffer-live-p buffer)
       (assq action (buffer-local-value 'drover-prompt-actions buffer))))

(defvar drover-prepared-prompt-function nil
  "Function of no argument returning a prompt buffer ready to send, or nil.
The prompt action `send' applies from a buffer that does not define it
to the buffer it returns, when that buffer defines it (see
`drover-prompt-target'): drover's own prompt, which `drover-prompt'
sets it to, holding something to send.  It is called whenever a menu
tells whether Send applies, so it must cost little.")

(defun drover--prompt-target (action session list &optional probe)
  "Return the buffer prompt ACTION applies to, or nil.
SESSION is the session at point, or nil; LIST is non-nil in a list of
sessions.  See `drover-prompt-target'.  With PROBE, only tell whether
ACTION applies: `drover-default-prompt-buffer-function', which may
create its buffer, is then not called, and its presence stands for the
symbol `default'."
  (cond
   ((drover-prompt-defines-p (current-buffer) action) (current-buffer))
   ((eq action 'send)
    (when-let* ((function drover-prepared-prompt-function)
                (buffer (drover-with-reporting "prepared prompt"
                          (funcall function))))
      (and (drover-prompt-defines-p buffer action) buffer)))
   ((and list (assq action drover--backend-prompt-actions)) nil)
   ((and list session (memq action drover--list-prompt-actions)
         (let ((buffer (drover-session-buffer session)))
           (and (drover-prompt-defines-p buffer action) buffer))))
   ((memq action drover--default-prompt-actions)
    (when-let* ((function drover-default-prompt-buffer-function))
      (if probe
          'default
        (let ((buffer (funcall function)))
          (and (drover-prompt-defines-p buffer action) buffer)))))
   ((eq action 'last-answer)
    (seq-find (lambda (buffer) (drover-prompt-defines-p buffer action))
              (buffer-list)))))

(defun drover-prompt-target (action)
  "Return the buffer prompt ACTION applies to from the current buffer, or nil.
It is, in order:

 1. the current buffer, when it defines ACTION;
 2. in a list of sessions, for `agent', `model', `effort', `directory'
    and `last-answer', the live buffer of the session at point, when it
    defines ACTION; for `compact' and `fork' there is none, as the
    backend operates on the session instead;
 3. for `send', the buffer of a prompt ready to send that
    `drover-prepared-prompt-function' returns, when it defines ACTION,
    in a list too;
 4. for `agent', `model', `effort' and `directory', the buffer
    `drover-default-prompt-buffer-function' returns, when it defines
    ACTION;
 5. for `last-answer', the most recently selected buffer defining it."
  (let ((list (drover-session-list-p)))
    ;; Only these actions look at the session at point, which its backend
    ;; may have to list all its sessions to find: Send's name in the menu
    ;; asks for the target of `send' as the menu opens.
    (drover--prompt-target action
                           (and list (memq action drover--list-prompt-actions)
                                (drover-session-at-point t))
                           list)))

(defun drover--prompt-call (buffer action)
  "Perform prompt ACTION in BUFFER.
A buffer other than the current one is used in a window showing it, if
any, so that commands see the point the user sees; `last-answer' is
displayed and selected first."
  (let ((function (alist-get action (buffer-local-value 'drover-prompt-actions buffer)))
        window)
    (cond ((eq buffer (current-buffer)) (call-interactively function))
          ((eq action 'last-answer)
           (pop-to-buffer buffer)
           (call-interactively function))
          ((setq window (get-buffer-window buffer))
           (with-selected-window window
             (call-interactively function)))
          (t (with-current-buffer buffer
               (call-interactively function))))))

(defun drover-prompt-run (action)
  "Perform prompt ACTION where `drover-prompt-target' finds it.
Signal a `user-error' when no buffer applies."
  (drover--prompt-call (or (drover-prompt-target action)
                           (user-error "No prompt here to %s" (drover--prompt-action-label action)))
                       action))

(defun drover--prompt-action-label (action)
  "Return what prompt ACTION does, as a verb phrase for messages."
  (pcase action
    ('revert-cancel "cancel a revert")
    ('copy-block "copy a code block from")
    ('last-answer "show the last answer of")
    ('open-link "open a link from")
    ('slash "insert a slash command in")
    ('mention "mention a subagent in")
    ('effort "choose the effort of")
    ((or 'agent 'model) (format "choose the %s of" action))
    ('directory "move to another directory")
    (_ (symbol-name action))))

(defun drover--prompt-or-backend (action)
  "Perform prompt ACTION, or in a list its backend operation.
ACTION is `compact' or `fork'; in a list, the backend operates on the
session at point."
  (if-let* ((buffer (drover-prompt-target action)))
      (drover--prompt-call buffer action)
    (if (drover-session-list-p)
        (drover-backend-call (drover-session-at-point)
                             (alist-get action drover--backend-prompt-actions))
      (user-error "No prompt here to %s" (drover--prompt-action-label action)))))

;;;; Actions

(defvar-local drover-main-window-function nil
  "Function of no argument returning the window to show sessions in, or nil.
A list in a side window, such as `drover-list-side', sets it to the
window where the user works: `drover-open' displays sessions there, and
`drover-follow-mode' shows them there.")

(defun drover--session-window-p (window)
  "Return non-nil when WINDOW may be given a session to show.
Side windows, windows dedicated to their buffer and windows showing
one of drover's views may not: a session must never replace a list."
  (and (window-live-p window)
       (not (window-minibuffer-p window))
       (not (window-parameter window 'window-side))
       (not (window-dedicated-p window))
       (not (buffer-local-value 'drover-view-p (window-buffer window)))))

(defun drover-other-window (window &optional buffer)
  "Return a window other than WINDOW in which to show a session.
It is a window of WINDOW's frame showing BUFFER, the session's buffer,
if one does, else the one of them used most recently, else a new
window split from WINDOW.  Side windows, windows dedicated to their
buffer and those showing one of drover's views are never chosen.
Signal a `user-error' when WINDOW cannot be split either."
  (let ((candidates (seq-filter (lambda (other)
                                  (and (not (eq other window)) (drover--session-window-p other)))
                                (window-list (window-frame window) 'nomini))))
    (or (and buffer (seq-find (lambda (other) (eq (window-buffer other) buffer)) candidates))
        (car (sort candidates (lambda (a b) (> (window-use-time a) (window-use-time b)))))
        (split-window-sensibly window)
        (ignore-errors (split-window window))
        (user-error "No window to show the session in"))))

(defun drover-session-window ()
  "Return the window `drover-open' shows a session in, from the current buffer.
It is the window the current buffer's `drover-main-window-function'
returns, such as the window where the user works beside a list in a
side window, when live, else the selected window."
  (let ((main (and drover-main-window-function (funcall drover-main-window-function))))
    (if (window-live-p main) main (selected-window))))

(defun drover-open (session &optional other-window)
  "Display SESSION and select its window; with OTHER-WINDOW, in another one.
SESSION shows where the current buffer sends sessions: in the window
its `drover-main-window-function' returns, such as the window where the
user works beside a list in a side window, else in the selected window.
With OTHER-WINDOW, it shows in another window than that one, chosen by
`drover-other-window', never in a list.  The window is chosen here and
selected before the backend's :open runs, given no OTHER-WINDOW, so
that sessions of every backend show in the same windows."
  (if (not (drover-supports-p session :open))
      (drover-backend-call session :open nil)
    (let ((window (drover-session-window)))
      (when other-window
        (setq window (drover-other-window window (drover-session-buffer session))))
      (unless (eq window (selected-window))
        (select-window window))
      (drover-backend-call session :open nil))))

(defun drover-session-to-answer (session)
  "Return the session whose request answering SESSION answers, or nil.
That is SESSION when it has requests, else the subagent below it, at
any depth, waiting the longest for the user, so that a parent answers
its subagents' requests from its own row or buffer, whether they run
in the foreground or in the background.  Only sessions whose backend
answers requests count; nil when none of the tree has requests."
  (if (and (drover-session-requests session) (drover-supports-p session :respond))
      session
    (let ((seen (make-hash-table :test #'equal))
          (stack (drover-index-children (drover-session-key session)))
          (oldest nil))
      (while stack
        (let ((key (pop stack)))
          (unless (gethash key seen)
            (puthash key t seen)
            (when-let* ((record (drover-index-session key))
                        ((drover-session-requests record))
                        ((drover-supports-p record :respond)))
              (when (or (null oldest)
                        (< (drover--time (drover-session-since record))
                           (drover--time (drover-session-since oldest))))
                (setq oldest record)))
            (setq stack (append (drover-index-children key) stack)))))
      oldest)))

(defun drover-respond (session)
  "Answer the oldest request of SESSION, else of its subagents.
SESSION without a request of its own answers the subagent below it
waiting the longest, at any depth: see `drover-session-to-answer'.
Interactively, SESSION is the session at point."
  (interactive (list (drover-session-at-point)))
  (drover-backend-call (or (and session (drover-session-to-answer session)) session) :respond))

;;;; Turns handed back

(defvar drover-handed-off-functions nil
  "Functions called with (SESSION BUFFERS HOW ORIGIN) once SESSION has its turn.
The user gave SESSION what it waited for: nothing is left to do in its
buffers until its turn ends, so that they may be buried, for one.  A
prompt sent to wait on a request SESSION awaits gives it nothing (see
:waits in `drover-register-backend').

HOW is `prompt' for a prompt sent to SESSION, `start' for a session a
prompt started, `build' for `drover-build-and-go', `wrap-up' for an
accepted wrap-up, or `answer' for a permission or a question answered.
ORIGIN is `drover' when drover's prompt or commands gave it, `front-end'
when the session's front end tells it was given there, including an answer
given in the front end's own menu that `drover-respond' opened.

BUFFERS are the live buffers here of SESSION and, for an answer, of the
sessions above it, a parent's whose subagent asked, and the buffer the
user acted from when it is another; nil for a session of another host.
They run from a timer, once the command ended and its windows settled,
once per session however many reported it meanwhile, each function on
its own (see `drover-run-hook-reporting').")

(defvar drover--handed-off nil
  "Sessions handed their turns, for `drover-handed-off-functions', latest first.
Each entry is (KEY SESSION BUFFERS HOW ORIGIN), as the first report of
SESSION gave it, BUFFERS those the reports named.")

(defvar drover--handed-off-timer nil
  "Timer telling `drover-handed-off-functions' of `drover--handed-off', or nil.")

(defvar drover--handed-off-holds (make-hash-table :test #'equal)
  "Handoffs waiting for a backend to confirm a send, by session key.
Each value is (PENDING . GO): PENDING the holds not released yet, GO
non-nil once one of them let the handoff go (see
`drover-hold-handed-off').")

(defvar drover-input-peer nil
  "The name of the peer whose user typed the input applied now, or nil.
Drover's remote layer binds it while it applies to a buffer of this
host the input a peer's mirror of the buffer sends.  A handoff noted
meanwhile is that peer's user's (see `drover-note-handed-off').  A
backend noting a handoff later, from what such input did, binds it
again to the peer it noted with the input.")

(defvar drover-peer-input-functions nil
  "Functions called with (KIND VALUE) before a peer's input applies here.
Called in the buffer the input goes to, with `drover-input-peer' bound:
KIND `string' and VALUE the text typed, or KIND `key' and VALUE a key
in `key-description' form, such as \"RET\".  A front end telling its
handoffs from the keys typed, as claude-code-ide's terminals, notes
them here, keys a peer types running no command of this host's.")

(defvar drover-handed-off-relay-function nil
  "Function telling a peer of a handoff its user gave here, or nil.
Called with (PEER SESSION HOW): PEER the name of the peer whose user
typed (see `drover-input-peer'), SESSION this host's and HOW as
`drover-handed-off-functions' gets it.  Drover's remote layer sets it.")

(defun drover--tell-handed-off-soon ()
  "Tell of the handoffs noted once the current command ended."
  (unless (timerp drover--handed-off-timer)
    (setq drover--handed-off-timer (run-at-time 0 nil #'drover--tell-handed-off))))

(defun drover-note-handed-off (session how origin &optional buffer)
  "Note that SESSION has its turn back, given as HOW from ORIGIN.
HOW and ORIGIN are as `drover-handed-off-functions' gets them; BUFFER is
the buffer the user acted from, when it may be other than SESSION's.
The functions run once the current command ended; a session reported
again before is told of once, as first reported, with BUFFER added.
Front ends call this for what the user gives a session in its own
buffers.  While `drover-input-peer' names a peer, the user who gave it
is that peer's, which is told instead, through
`drover-handed-off-relay-function': nothing is noted here."
  (cond
   ((null session))
   (drover-input-peer
    (when drover-handed-off-relay-function
      (drover-with-reporting "telling a peer of a turn handed back"
        (funcall drover-handed-off-relay-function drover-input-peer session how))))
   (t
    (let* ((key (drover-session-key session))
           (entry (assoc key drover--handed-off))
           (buffers (and (buffer-live-p buffer) (list buffer))))
      (if entry
          (setf (nth 2 entry) (seq-uniq (append (nth 2 entry) buffers)))
        (push (list key session buffers how origin) drover--handed-off))
      (drover--tell-handed-off-soon)))))

(defun drover-hold-handed-off (session)
  "Hold the handoff of SESSION until the function returned is called.
A backend whose sends are confirmed later, as another host confirms
them, calls this as it sends: a handoff of SESSION noted meanwhile (see
`drover-note-handed-off') is told only once the function is called with
non-nil, and dropped when it is called with nil, the prompt refused, or
waiting on a request SESSION awaits.  With several holds, the handoff
waits for them all, and goes when one of them let it.  The function
acts once."
  (let* ((key (drover-session-key session))
         (hold (or (gethash key drover--handed-off-holds) (cons 0 nil)))
         (released nil))
    (cl-incf (car hold))
    (puthash key hold drover--handed-off-holds)
    (lambda (go)
      (unless released
        (setq released t)
        (when (eq (gethash key drover--handed-off-holds) hold)
          (cl-decf (car hold))
          (when go
            (setcdr hold t))
          ;; Told or dropped once the command ended, a note coming after in it.
          (when (<= (car hold) 0)
            (drover--tell-handed-off-soon)))))))

(defun drover--tell-handed-off ()
  "Run `drover-handed-off-functions' for the sessions `drover--handed-off' holds.
A session whose handoff a backend holds waits for it; one whose holds
were all released without letting it go is dropped (see
`drover-hold-handed-off').  Each session told of has its buffers buried
then, as `drover-bury-handed-off' says."
  (drover-with-reporting "turn handed back"
    (let ((entries (reverse drover--handed-off))
          (held nil))
      (setq drover--handed-off nil
            drover--handed-off-timer nil)
      (pcase-dolist ((and entry `(,key ,session ,buffers ,how ,origin)) entries)
        (let ((hold (gethash key drover--handed-off-holds)))
          (cond
           ((and hold (> (car hold) 0)) (push entry held))
           ((and hold (not (cdr hold))))
           (t
            (let ((found (drover--handed-off-buffers session key buffers how)))
              (drover-run-hook-reporting 'drover-handed-off-functions session found how origin)
              (drover-with-reporting "burying a session handed its turn"
                (drover--bury-handed-off session found)))))))
      (let ((settled nil))
        (maphash (lambda (key hold) (when (<= (car hold) 0) (push key settled)))
                 drover--handed-off-holds)
        (dolist (key settled)
          (remhash key drover--handed-off-holds)))
      ;; Noted while the functions ran: after these, in order.
      (setq drover--handed-off (append drover--handed-off held)))))

(defun drover--handed-off-buffers (session key buffers how)
  "Return the live buffers of SESSION, whose key is KEY, then BUFFERS.
For HOW `answer', the buffers of the sessions above SESSION follow its
own: their turns wait on it."
  (let ((found (list (drover-session-buffer session)))
        (parent key))
    (when (eq how 'answer)
      (while (setq parent (drover-index-parent parent))
        (when-let* ((record (drover-index-session parent)))
          (push (drover-session-buffer record) found))))
    (seq-uniq (seq-filter #'buffer-live-p (append (nreverse found) buffers)))))

;;;; Choices kept by conversation

;; Some choices of the user's are a session's own, remembered for its
;; conversation across Emacs sessions: whether its buffers are buried as
;; it has its turn, and whether the user is notified of it.  Each is a
;; table of the conversations it was made for, read from a file of
;; `drover-state-directory' the first time, and written whole, the
;; newest kept, whenever it changes.  A choice is described by a plist:
;; :variable, the variable holding its table, nil until read; :file, a
;; function returning its file; :key-p, the predicate its keys satisfy;
;; :what, what its file holds, for warnings; :description, for the
;; file's comment; :limit, how many conversations are kept.  Every
;; record listed looks its session up in some tables, so describing a
;; choice must cost nothing: its file, which `expand-file-name' makes,
;; is made only to be read, written or named in a warning.

(defconst drover--choices-version 1
  "Version of the format of the files of choices kept by conversation.")

(defvar drover--choices-warned nil
  "The files of choices a problem with was reported, once per Emacs session.")

(defun drover--conversation-key (session)
  "Return the key of SESSION's conversation: its engine key, else its own.
Its conversation's names it in any front end, and after its buffer
closes; a session of another host's is that host's conversation (see
`drover-session-engine-key')."
  (or (drover-session-engine-key session) (drover-session-key session)))

(defun drover--choice-file (choice)
  "Return the file of CHOICE, which its :file function makes."
  (funcall (plist-get choice :file)))

(defun drover--choices-warn (choice format-string &rest args)
  "Report a problem with the file of CHOICE, once per Emacs session.
FORMAT-STRING and ARGS are as for `format-message'."
  (let ((file (drover--choice-file choice)))
    (unless (member file drover--choices-warned)
      (push file drover--choices-warned)
      (apply #'drover-warn format-string args))))

(defun drover--choices-table (choice)
  "Return the table of the conversations CHOICE was made for, read the first time.
A file that does not read is reported once, and the table starts empty."
  (let ((variable (plist-get choice :variable)))
    (or (symbol-value variable)
        (let ((table (make-hash-table :test #'equal))
              (file (drover--choice-file choice))
              (key-p (plist-get choice :key-p)))
          (condition-case err
              (dolist (entry (drover-read-data file drover--choices-version :sessions))
                (pcase entry
                  (`(,key ,(and time (pred numberp)))
                   (when (funcall key-p key)
                     (puthash key time table)))))
            (error (drover--choices-warn choice "Ignoring %s in %s: %s" (plist-get choice :what)
                                         (abbreviate-file-name file) (drover-error-message err))))
          (set variable table)))))

(defun drover--choices-save (choice)
  "Write the conversations CHOICE was made for, the newest of its limit."
  (let ((file (drover--choice-file choice))
        (entries nil))
    (maphash (lambda (key time) (push (list key time) entries)) (drover--choices-table choice))
    (setq entries (seq-take (sort entries :key #'cadr :reverse t) (plist-get choice :limit)))
    (condition-case err
        (drover-write-data file (plist-get choice :description) drover--choices-version :sessions entries)
      (error (drover--choices-warn choice "Could not remember %s in %s: %s" (plist-get choice :what)
                                   (abbreviate-file-name file) (drover-error-message err))))))

(defun drover--choices-set (choice key made)
  "Note that CHOICE was MADE for the conversation KEY, or not.
Write its file when that changed it, and return non-nil then."
  (let ((table (drover--choices-table choice)))
    (unless (eq (not made) (not (gethash key table)))
      (if made
          (puthash key (float-time) table)
        (remhash key table))
      (drover--choices-save choice)
      t)))

;;;; Burying sessions handed their turn

(defcustom drover-bury-handed-off nil
  "Non-nil to bury the buffers of a session once it has its turn.
A session given what it waited for, a prompt or the answer to a request
\(see `drover-handed-off-functions'), leaves nothing to do in its
buffers until its turn ends.  Each window of the selected frame showing
one of them then shows what it showed before, and the buffer goes to
the end of the buffer list, as `bury-buffer' puts it.  A session whose
auto-bury is off keeps its buffers shown (see `drover-toggle-auto-bury'),
and so does a prompt left waiting on a request the session awaits."
  :type 'boolean
  :group 'drover)

(defconst drover-auto-bury-limit 1000
  "How many conversations with auto-bury off are remembered, the newest.")

(defvar drover--auto-bury-off nil
  "Conversations whose buffers stay shown once handed their turns, or nil.
A hash table of their keys (see `drover--auto-bury-key') to when auto-bury
was turned off, read from `drover-auto-bury-file' the first time.")

(defun drover-auto-bury-file ()
  "Return the file of the sessions kept shown, in `drover-state-directory'."
  (expand-file-name "auto-bury.eld" drover-state-directory))

(defun drover--auto-bury-key (session)
  "Return the key of SESSION's auto-bury: its conversation's, printed.
See `drover--conversation-key'."
  (format "%S" (drover--conversation-key session)))

(defun drover--auto-bury-choice ()
  "Return the description of auto-bury's choices, for `drover--choices-table'."
  (list :variable 'drover--auto-bury-off :file #'drover-auto-bury-file :key-p #'stringp
        :what "the sessions kept shown" :description "Sessions whose buffers stay shown"
        :limit drover-auto-bury-limit))

(defun drover-auto-bury-p (session)
  "Return non-nil when SESSION's buffers are buried once it has its turn.
That is unless the user turned its auto-bury off (see
`drover-toggle-auto-bury'), whether `drover-bury-handed-off' is on or
not."
  (not (gethash (drover--auto-bury-key session) (drover--choices-table (drover--auto-bury-choice)))))

(defun drover-set-auto-bury (session on)
  "Bury SESSION's buffers once it has its turn when ON, else keep them shown.
The choice is remembered for SESSION's conversation, across Emacs
sessions."
  (drover--choices-set (drover--auto-bury-choice) (drover--auto-bury-key session) (not on)))

(defun drover-toggle-auto-bury (session)
  "Toggle whether SESSION's buffers are buried once it has its turn.
With auto-bury on, the default, a prompt sent to SESSION or a request of
it answered puts its buffers away (see `drover-bury-handed-off'); off,
they stay, to go on talking with SESSION.  The choice is SESSION's
conversation's, remembered across Emacs sessions.  Interactively,
SESSION is the session at point."
  (interactive (list (drover-session-at-point)))
  (let ((on (not (drover-auto-bury-p session))))
    (drover-set-auto-bury session on)
    (message "%s: auto-bury %s%s" (drover-session-display-title session) (if on "on" "off")
             (if drover-bury-handed-off "" " (`drover-bury-handed-off' is off)"))))

(defun drover--bury-handed-off (session buffers)
  "Bury BUFFERS of SESSION, handed its turn, as `drover-bury-handed-off' says.
Nothing is buried when it is off, or SESSION's auto-bury is (see
`drover-auto-bury-p'), and a buffer of another session whose auto-bury
is off is left, such as a parent's whose subagent's request was
answered.  Each window of the selected frame showing one of BUFFERS
shows what it showed before, and the buffer goes to the end of the
buffer list."
  (when (and drover-bury-handed-off (drover-auto-bury-p session))
    (dolist (buffer buffers)
      (when (and (buffer-live-p buffer)
                 (let ((own (drover-buffer-session buffer)))
                   (or (null own) (drover-auto-bury-p own))))
        (dolist (window (get-buffer-window-list buffer 'nomini))
          (with-selected-window window
            ;; Without an argument, it leaves the selected window too.
            (bury-buffer)))
        (bury-buffer buffer)))))

;;;; Notifications

;; The user chooses which sessions notify them as they come to need
;; them, on this host's desktop (`drover-notify-mode') and on the phones
;; it pushes to (`drover-remote-push'): none by default, since the count
;; of the mode line and the list tell already.  The choice is a tree's,
;; made at its top, its subagents going with it, and remembered for its
;; conversation.  A session of another host is notified by its owner, who
;; keeps the choice: a record carries it (the slot `notify'), and turning
;; it on or off is an action the owner performs (`:set-notify').

(defconst drover-notify-limit 1000
  "How many conversations notifying the user are remembered, the newest.")

(defvar drover--notify-on nil
  "Conversations notifying the user as they come to need the user, or nil.
A hash table of their keys (see `drover--conversation-key') to when
notifications were turned on, read from `drover-notify-file' the first
time.")

(defvar drover--notify-copies (make-hash-table :test #'eq :weakness 'key)
  "Records given the choice of their notifications, each mapped to (ON . COPY).
The same record and choice give the same copy, so that records listed
again compare alike.")

(defun drover-notify-file ()
  "Return the file of the sessions notifying you, in `drover-state-directory'."
  (expand-file-name "notify.eld" drover-state-directory))

(defun drover--notify-key-p (value)
  "Return non-nil when VALUE, read from `drover-notify-file', is a key."
  (and (consp value) (symbolp (car value))
       (or (stringp (cdr value)) (integerp (cdr value)))))

(defun drover--notify-choice ()
  "Return the description of notifications' choices, see `drover--choices-table'."
  (list :variable 'drover--notify-on :file #'drover-notify-file :key-p #'drover--notify-key-p
        :what "the sessions notifying you" :description "Sessions notifying the user as they need the user"
        :limit drover-notify-limit))

(defun drover--notify-root (session)
  "Return the session at the top of SESSION's tree, whose notifications it follows.
SESSION itself when the index does not hold it."
  (let ((key (drover-session-key session)))
    (if (drover-index-session key)
        (let ((seen nil)
              (parent nil))
          ;; Guarded: a cycle of parents would never end.
          (while (and (setq parent (drover-index-parent key)) (not (member parent seen)))
            (push key seen)
            (setq key parent))
          (or (drover-index-session key) session))
      session)))

;; A choice another host keeps is asked of it, which tells it back in
;; the session's record a moment later.  Until then, the choice asked
;; stands, so that a menu showing it shows it at once.

(defconst drover--asked-choice-wait 60
  "Seconds a choice asked of another host stands without its owner telling it.
Once the owner's record of the session tells it, or after this long,
the record tells the choice again, whatever another device chose.")

(defvar drover--asked-choices (make-hash-table :test #'equal)
  "Choices asked of the hosts owning sessions, not told back yet.
Keyed by (CHOICE . KEY), CHOICE a symbol such as `notify' and KEY a
session's key; each value is (ON . TIME), ON the choice, a boolean, and
TIME when it was asked.")

(defun drover--told-choice (choice session told)
  "Return CHOICE for SESSION, of another host: as asked, else TOLD.
TOLD is the choice its record tells, a boolean.  A choice asked stands
until the record tells it, or for `drover--asked-choice-wait' seconds."
  (let* ((key (cons choice (drover-session-key session)))
         (asked (gethash key drover--asked-choices)))
    (cond ((null asked) told)
          ((or (eq (car asked) told)
               (> (- (float-time) (cdr asked)) drover--asked-choice-wait))
           (remhash key drover--asked-choices)
           told)
          (t (car asked)))))

(defun drover--ask-choice (choice session on operation then else)
  "Ask the host owning SESSION to make CHOICE ON, through OPERATION.
OPERATION is the backend's keyword, given ON, THEN and ELSE as
`drover-set-notify' calls it.  The choice stands at once (see
`drover--told-choice'), until refused or failed: then ELSE is called
with a line, or, without ELSE, the user-error signalled first, a
warning tells it."
  (let ((key (cons choice (drover-session-key session)))
        (on (and on t)))
    (puthash key (cons on (float-time)) drover--asked-choices)
    (condition-case err
        ;; It tells why its owner takes no such action now.
        (drover-backend-call session operation on (or then #'ignore)
                             (lambda (message)
                               (remhash key drover--asked-choices)
                               (if else
                                   (funcall else message)
                                 (drover-warn "Could not choose for %s: %s"
                                              (drover-session-display-title session) message))))
      (user-error
       (remhash key drover--asked-choices)
       (if else
           (funcall else (drover-error-message err))
         (signal (car err) (cdr err)))))))

(defun drover-notify-chosen-p (session)
  "Return non-nil when the user chose to be notified of SESSION's conversation.
As kept for this host's sessions (see `drover-set-notify'); a session of
another host tells its owner's choice (see `drover-session-notify')."
  (if (drover-session-host session)
      (drover--told-choice 'notify session (and (drover-session-notify session) t))
    (and (gethash (drover--conversation-key session) (drover--choices-table (drover--notify-choice))) t)))

(defun drover-notify-p (session)
  "Return non-nil when SESSION notifies the user as it comes to need the user.
That is when the user chose so for the top of its tree, a subagent
going with its parent (see `drover-toggle-notify'): none does by
default.  The desktop of each host listing it tells
\(`drover-notify-mode'), and the phones its owner pushes to
\(`drover-remote-push')."
  (drover-notify-chosen-p (drover--notify-root session)))

(defcustom drover-prompt-new-targets
  '((:backend opencode :engine opencode :feature opencode :label "OpenCode session")
    (:backend claude-code-ide :engine claude-code :feature claude-code-ide
              :label "Claude Code IDE session")
    (:backend agent-shell :engine opencode :feature agent-shell :label "agent-shell session (OpenCode)")
    (:backend agent-shell :engine claude-code :feature agent-shell
              :label "agent-shell session (Claude Code)")
    (:backend agent-shell :engine codex :feature agent-shell :label "agent-shell session (Codex)"))
  "New sessions the prompt offers to send to, after the running ones.
Each entry is a plist: :backend, the backend starting the session with
its :create operation; :engine, the engine it runs, one of the
backend's :engines; :feature, the feature to require first; :label,
the candidate's text.  An entry shows when FEATURE is installed, as
`locate-library' finds it; picking it requires FEATURE, after which the
backend must be registered and run ENGINE.  Their order is the user's
preference, whatever starts a session: the first installed is the
default of the prompt, of tasks, of agents starting sessions through
Anvil and of peers starting sessions here (see
`drover-installed-new-targets' and `drover-preferred-backends')."
  :type '(repeat (plist :options ((:backend symbol) (:engine symbol)
                                  (:feature symbol) (:label string))))
  :group 'drover)

(defun drover-installed-new-targets ()
  "Return the entries of `drover-prompt-new-targets' whose feature is installed.
In its order, the user's preference: the first is the default new
session, whatever starts it."
  (seq-filter (lambda (entry)
                (let ((feature (plist-get entry :feature)))
                  (or (null feature) (featurep feature) (locate-library (symbol-name feature)))))
              drover-prompt-new-targets))

(defun drover-preferred-backends (backends)
  "Return BACKENDS, those of `drover-prompt-new-targets' first, in its order.
The others follow as they come: the default harness of what starts a
session without naming one is the first."
  (let* ((order (delete-dups (mapcar (lambda (entry) (plist-get entry :backend))
                                     (drover-installed-new-targets))))
         (preferred (seq-filter (lambda (backend) (memq backend backends)) order)))
    (append preferred (seq-remove (lambda (backend) (memq backend preferred)) backends))))

(defcustom drover-show-program-sessions nil
  "Whether drover lists the conversations a program ran, not a user.
Such as \"claude -p\", Claude's Python SDK and \"codex exec\": their
replies went to the program, and drover's own cheap model runs so.
Each engine tells which of its conversations a program ran; nil leaves
them out, as Codex's picker does."
  :type 'boolean
  :group 'drover)

;;;; Buffers named after their sessions' titles

(defcustom drover-name-buffers-after-titles t
  "Whether a session's buffer is named after the session's title.
Non-nil names it after the title drover lists the session under, as the
title changes, cut to `drover-buffer-name-limit' characters, in the
front end's way: a Claude terminal keeps its *claude* prefix.  It does
until the user names the buffer.  Nil leaves the names the front ends
give their buffers."
  :type 'boolean
  :group 'drover)

(defcustom drover-buffer-name-limit 60
  "Characters at most of a buffer name taken from its session's title.
A longer title, such as a first prompt, is cut, ending in an ellipsis
\(see `drover-name-buffers-after-titles')."
  :type 'natnum
  :group 'drover)

(defvar-local drover--given-buffer-name nil
  "The name drover last gave this buffer after its session's title, or nil.")
(put 'drover--given-buffer-name 'permanent-local t)

(defun drover-follow-title (session)
  "Name the buffer of SESSION after its title, unless the user named it.
As `drover-name-buffers-after-titles' says, while the buffer keeps the
name drover gave it, or before drover named it, the name its front end
gives its buffers (the backend's :default-buffer-name-p): a name the
user gave it stays.  The backend tells the name a title gives
\(:buffer-name) and names the buffer (:name-buffer).  A title that is
the buffer's name, as a session telling no other has, names nothing."
  (when-let* ((drover-name-buffers-after-titles)
              ((null (drover-session-host session)))
              (buffer (drover-session-buffer session))
              ((buffer-live-p buffer))
              (name-for (drover-backend-property session :buffer-name))
              (namer (drover-backend-property session :name-buffer))
              (title (drover-session-title session))
              ((not (string-blank-p title)))
              ((not (equal title (buffer-name buffer))))
              ((with-current-buffer buffer
                 (if drover--given-buffer-name
                     (equal (buffer-name) drover--given-buffer-name)
                   (when-let* ((default-p (drover-backend-property session :default-buffer-name-p)))
                     (funcall default-p buffer)))))
              (name (funcall name-for (substring-no-properties
                                       (drover-bound-line title drover-buffer-name-limit))))
              ;; Named so already, or uniquely so.
              ((not (equal (generate-new-buffer-name name (buffer-name buffer)) (buffer-name buffer)))))
    (funcall namer buffer name)
    (with-current-buffer buffer
      (setq drover--given-buffer-name (buffer-name)))
    (drover-backend-changed (drover-session-backend session) (drover-session-id session))))

(defun drover--follow-titles ()
  "Name the buffers of the sessions that changed after their titles.
For `drover-changed-hook' (see `drover-follow-title')."
  (when drover-name-buffers-after-titles
    (drover-with-reporting "naming buffers"
      (dolist (session (if (eq drover-changed-sessions t)
                           (drover-index-sessions)
                         ;; A conversation's title changed: the front ends following it.
                         (let ((keys drover-changed-sessions))
                           (seq-keep #'drover-index-session
                                     (delete-dups (append keys (drover--index-followers
                                                                (drover-index) keys)))))))
        (drover-follow-title session)))))

;;;; Seen as the user looks

(defconst drover--seen-again-wait 2
  "Seconds before a session asked to be marked seen is asked again.
A session of another host tells it seen once its owner answers.")

(defvar drover--seen-asked (make-hash-table :test #'equal)
  "When each session was last asked to be marked seen, by key, a float time.")

(defun drover-looked-at-sessions ()
  "Return the sessions the user looks at.
Those the selected windows of the frames that have the focus show (see
`drover-shown-session'): a session's buffer, the view of a session of
another host, or the viewport of a shell."
  (delete-dups
   (seq-keep (lambda (frame)
               (and (eq (frame-focus-state frame) t)
                    (drover-shown-session (window-buffer (frame-selected-window frame)))))
             (frame-list))))

(defun drover-looking-at-p (session)
  "Return non-nil when the user looks at SESSION.
A session the user looks at (see `drover-looked-at-sessions') is
SESSION, or runs its conversation in another front end."
  (let ((key (drover-session-key session))
        (engine (drover-session-engine-key session)))
    (seq-some (lambda (shown)
                (or (equal (drover-session-key shown) key)
                    (and engine (equal (drover-session-engine-key shown) engine))))
              (drover-looked-at-sessions))))

(defun drover--see-looked-at (&rest _)
  "Mark seen the ended turns of the sessions the user looks at.
Whatever runs them: a turn the user sees end, or comes back to, is
seen, its front end told through its backend's :mark-seen.  For
`window-selection-change-functions', `window-buffer-change-functions',
`after-focus-change-function' and `drover-changed-hook': a turn ending
in front of the user is seen as it ends.  A session is asked again only
after `drover--seen-again-wait' seconds."
  (drover-with-reporting "sessions seen"
    (when drover--running
      (let ((now (float-time)))
        ;; The record of the front end shown, not the index's, which may
        ;; be another backend's record of the same conversation.
        (dolist (shown (drover-looked-at-sessions))
          (let ((key (drover-session-key shown)))
            (when (and (memq (drover-session-status shown) '(done failed))
                       (drover-supports-p shown :mark-seen)
                       (> (- now (gethash key drover--seen-asked 0)) drover--seen-again-wait))
              (puthash key now drover--seen-asked)
              (drover-backend-call shown :mark-seen))))))))

(defvar drover--interrupted (make-hash-table :test #'equal)
  "When the user interrupted each session through drover, by key, a float time.")

(defconst drover--interrupted-wait 60
  "Seconds within which a turn ending after an interrupt is the interrupted one.")

(defun drover--see-interrupted (&rest _)
  "Mark seen the turns the user interrupted through drover, once they ended.
The user stopped them, so their end is no news, whatever front end ran
them; their front end is told through :mark-seen.  For
`drover-changed-hook'."
  (drover-with-reporting "turns interrupted"
    (let ((now (float-time)))
      (maphash (lambda (key time)
                 (let ((record (drover-index-session key)))
                   (cond
                    ((or (null record) (> (- now time) drover--interrupted-wait))
                     (remhash key drover--interrupted))
                    ((memq (drover-session-status record) '(done failed))
                     (remhash key drover--interrupted)
                     (when (drover-supports-p record :mark-seen)
                       (drover-backend-call record :mark-seen)))
                    ((eq (drover-session-status record) 'idle)
                     (remhash key drover--interrupted)))))
               (copy-hash-table drover--interrupted)))))

(defun drover--watch-looking ()
  "Follow what the user looks at, to mark seen the ended turns there.
See `drover--see-looked-at'."
  (add-hook 'window-selection-change-functions #'drover--see-looked-at)
  (add-hook 'window-buffer-change-functions #'drover--see-looked-at)
  (add-hook 'drover-changed-hook #'drover--see-looked-at)
  (add-hook 'drover-changed-hook #'drover--see-interrupted)
  (add-hook 'drover-changed-hook #'drover--follow-titles)
  (unless (advice-function-member-p #'drover--see-looked-at after-focus-change-function)
    (add-function :after after-focus-change-function #'drover--see-looked-at)))

;;;; Agents that crashed

;; An agent whose process died under its front end, as an ACP adapter
;; gone or a CLI that exited with an error, needs the user once: the
;; session's turn did not end as its records tell.  Whatever its front
;; end, its conversation shows failed, what ended it its detail, until
;; the user sees it; then it is as its records tell, and the front end
;; lists it no longer, nothing being left to do there.  A front end
;; tells the crash (`drover-agent-crashed'), drover keeps it, by
;; conversation, and every record of that conversation of this host
;; shows it, the front end's own while it lists one, else the record of
;; the backend recording the conversation, as for a terminal killed with
;; its CLI.  An agent that ended normally, as a CLI the user quit, is no
;; crash: its front end lists it no longer, at once.

(defvar drover--crashes (make-hash-table :test #'equal)
  "The conversations whose agent crashed, not seen since, by engine key.
Each value is (TIME . MESSAGE), when it crashed and what ended it.")

(defconst drover--crash-slack 5
  "Seconds of activity after a crash that still belong to the crashed turn.")

(defun drover-agent-crashed (engine engine-id message &optional time)
  "Tell drover that the agent of ENGINE's conversation ENGINE-ID crashed.
MESSAGE tells what ended it, a line; TIME is when, a float time, now by
default.  Every record of the conversation of this host then shows it
failed until the user sees it (see `drover--with-crash'), the backends
recording it reporting it changed."
  (when (and engine engine-id)
    (let ((time (or time (float-time))))
      (puthash (cons engine engine-id) (cons time (drover-bound-line (or message "its agent ended")))
               drover--crashes)
      (dolist (backend (drover--recording-backends engine))
        (drover-backend-changed backend engine-id)))))

(defun drover-crash (session)
  "Return (TIME . MESSAGE) of the crash of SESSION's agent not seen, or nil.
See `drover-agent-crashed'."
  (and (null (drover-session-host session))
       (when-let* ((key (drover-session-engine-key session)))
         (gethash key drover--crashes))))

(defun drover--forget-crash (session)
  "Forget the crash of SESSION's agent: the user saw it.
The backends recording its conversation report it changed."
  (when-let* ((key (and (null (drover-session-host session)) (drover-session-engine-key session)))
              ((gethash key drover--crashes)))
    (remhash key drover--crashes)
    (dolist (backend (drover--recording-backends (car key)))
      (drover-backend-changed backend (cdr key)))))

(defun drover--with-crash (record)
  "Return RECORD, or a copy telling its agent crashed, failed, until seen.
Unless a turn ran since, which forgets the crash (see
`drover-agent-crashed'): the conversation went on, in this front end or
another."
  (if-let* (((drover-session-p record))
            (crash (drover-crash record)))
      (cond
       ((> (or (drover-session-updated record) 0) (+ (car crash) drover--crash-slack))
        (remhash (drover-session-engine-key record) drover--crashes)
        record)
       ((drover-session-active-p record) record)
       (t (let ((copy (drover-copy-record record)))
            (setf (drover-session-status copy) 'failed
                  (drover-session-since copy) (car crash)
                  (drover-session-detail copy) (cdr crash))
            copy)))
    record))

(defun drover--with-notify (record)
  "Return RECORD, or a copy telling whether its conversation notifies the user.
The slot `notify' of a record of this host follows the choice kept (see
`drover-notify-chosen-p'), in a copy made once per record and choice;
a record of another host tells its owner's."
  (if (or (not (drover-session-p record)) (drover-session-host record))
      record
    (let ((on (drover-notify-chosen-p record)))
      (if (eq on (and (drover-session-notify record) t))
          record
        (let ((made (gethash record drover--notify-copies)))
          (if (and made (eq (car made) on))
              (cdr made)
            (let ((copy (drover-copy-record record)))
              (setf (drover-session-notify copy) on)
              (puthash record (cons on copy) drover--notify-copies)
              copy)))))))

(defun drover-notify-settable-p (session)
  "Return non-nil when the user may choose whether SESSION notifies them.
Always for a session of this host; for one of another host, when its
owner performs the action for this host now (see `drover-supports-p')."
  (let ((root (drover--notify-root session)))
    (or (null (drover-session-host root))
        (drover-supports-p root :set-notify))))

(defun drover--notify-conversation-keys (session)
  "Return the keys of the live sessions showing SESSION's conversation.
Its own, and those of the other front ends showing it."
  (let ((engine-key (drover-session-engine-key session)))
    (or (and engine-key (gethash engine-key (drover--index-engines (drover-index))))
        (list (drover-session-key session)))))

(defun drover-set-notify (session on &optional then else)
  "Have SESSION notify the user as it comes to need the user when ON, else not.
The choice is the top of SESSION's tree's, whose subagents go with it,
remembered for its conversation across Emacs sessions.  Of a session of
another host, its owner keeps the choice and is asked to make it: THEN
is called with no argument once it did, ELSE with a line once it
refused or failed.  Of a session of this host, THEN is called at once."
  (let ((root (drover--notify-root session)))
    (cond
     ((null (drover-session-host root))
      (when (drover--choices-set (drover--notify-choice) (drover--conversation-key root) on)
        ;; Records take the choice in, served to peers; the tree's
        ;; subagents, whose records do not change, follow it too.
        (drover-take-in-again (drover--notify-conversation-keys root))
        (when (drover-index-session (drover-session-key root))
          (drover-views-changed (mapcar #'drover-session-key
                                        (drover-index-tree-sessions (drover-session-key root))))))
      (when then (funcall then)))
     (t
      (drover--ask-choice 'notify root on :set-notify then
                          (or else (lambda (message)
                                     (drover-warn "Could not turn notifications %s for %s: %s"
                                                  (if on "on" "off") (drover-session-display-title root)
                                                  message))))))))

(defun drover-toggle-notify (session)
  "Toggle whether SESSION notifies you as it comes to need you.
Notified, a session waiting on a request, whose turn failed or ended
unseen tells you on the desktop (see `drover-notify-mode') and on the
phones this host pushes to; off, the default, only the list and the
count of the mode line tell.  The choice is the top of SESSION's
tree's, its subagents going with it, remembered for its conversation
across Emacs sessions; a session of another host's owner keeps it.
Interactively, SESSION is the session at point."
  (interactive (list (drover-session-at-point)))
  (let* ((root (drover--notify-root session))
         (on (not (drover-notify-chosen-p root)))
         (title (drover-session-display-title root)))
    (drover-set-notify root on
                       (lambda () (message "%s: notifications %s" title (if on "on" "off")))
                       (lambda (why)
                         (message "%s: notifications not turned %s: %s" title (if on "on" "off") why)))))

;;;; Work left running, working or not

;; Once a turn ended with work left running in the background, the
;; session is done, then idle, as any turn (see `drover-session-status').
;; The user may choose otherwise for a conversation: its work then keeps
;; it working, until the work ended.  The host owning the session keeps
;; the choice, as it tells the session's status, desktop and phones
;; alike; a record carries it (the slot `background-work'), and changing
;; it is an action the owner performs (`:set-background-work').

(defconst drover-background-work-limit 1000
  "How many conversations whose work left running keeps them working are kept.")

(defvar drover--background-work-on nil
  "Conversations whose work left running keeps them working, or nil.
A hash table of their keys to when the choice was made, read from
`drover-background-work-file' the first time.")

(defvar drover--background-work-copies (make-hash-table :test #'eq :weakness 'key)
  "The copies of records the choice of their work left running made, by record.")

(defun drover-background-work-file ()
  "Return the file of the sessions their background work keeps working."
  (expand-file-name "background-work.eld" drover-state-directory))

(defun drover--background-work-choice ()
  "Return the description of the choices of work left running.
For `drover--choices-table'."
  (list :variable 'drover--background-work-on :file #'drover-background-work-file
        :key-p #'drover--notify-key-p
        :what "the sessions their background work keeps working"
        :description "Sessions their work left running keeps working"
        :limit drover-background-work-limit))

(defun drover-background-work-chosen-p (session)
  "Return non-nil when work SESSION's ended turn left running keeps it working.
As the user chose for its conversation (see
`drover-toggle-background-work'), off by default; a session of another
host tells its owner's choice (see `drover-session-background-work')."
  (if (drover-session-host session)
      (drover--told-choice 'background-work session (and (drover-session-background-work session) t))
    (and (gethash (drover--conversation-key session)
                  (drover--choices-table (drover--background-work-choice)))
         t)))

(defun drover--with-background-work (record)
  "Return RECORD, or a copy following the choice of its work left running.
A record of this host tells the choice (the slot `background-work'),
and, chosen, its ended turn with work left running (see
`drover-session-background') shows as working until the work ended,
the work its detail still, the status of its turn kept beside (see
`drover-session-turn-status').  A copy is made once per record and
choice; a record of another host tells its owner's."
  (if (or (not (drover-session-p record)) (drover-session-host record))
      record
    (let* ((on (drover-background-work-chosen-p record))
           (working (and on (drover-session-background record)
                         (memq (drover-session-status record) '(done idle)))))
      (if (and (eq on (and (drover-session-background-work record) t)) (not working))
          record
        (let ((made (gethash record drover--background-work-copies)))
          (if (and made (eq (car made) on))
              (cdr made)
            (let ((copy (drover-copy-record record)))
              (setf (drover-session-background-work copy) on)
              (when working
                ;; What waits for the turn reads it there.
                (setf (drover-session-turn copy) (drover-session-status record)
                      (drover-session-status copy) 'working))
              (puthash record (cons on copy) drover--background-work-copies)
              copy)))))))

(defun drover-background-work-settable-p (session)
  "Return non-nil when the user may choose of SESSION's background work.
Whether it keeps SESSION working (see `drover-toggle-background-work'):
always for a session of this host; for one of another host, when its
owner performs the action for this host now (see `drover-supports-p')."
  (or (null (drover-session-host session))
      (drover-supports-p session :set-background-work)))

(defun drover-set-background-work (session on &optional then else)
  "Have work SESSION's ended turn left running keep it working when ON, else not.
The choice is remembered for SESSION's conversation across Emacs
sessions.  Of a session of another host, its owner keeps the choice and
is asked to make it: THEN is called with no argument once it did, ELSE
with a line once it refused or failed.  Of a session of this host,
THEN is called at once."
  (cond
   ((null (drover-session-host session))
    (when (drover--choices-set (drover--background-work-choice) (drover--conversation-key session) on)
      (drover-take-in-again (drover--notify-conversation-keys session)))
    (when then (funcall then)))
   (t
    (drover--ask-choice 'background-work session on :set-background-work then else))))

(defun drover-toggle-background-work (session)
  "Toggle whether work SESSION's ended turn left running keeps it working.
Off, the default, a turn that ended with a subagent or a shell running
in the background is done, then idle, as any turn: its reply waits for
you, the work for its report.  On, the session shows as working until
that work ended, as its agent goes on with the report.  The choice is
SESSION's conversation's, remembered across Emacs sessions; a session
of another host's owner keeps it.  Interactively, SESSION is the
session at point."
  (interactive (list (drover-session-at-point)))
  (let ((on (not (drover-background-work-chosen-p session)))
        (title (drover-session-display-title session)))
    (drover-set-background-work session on
                                (lambda () (message "%s: background work %s" title
                                                    (if on "keeps it working" "leaves it idle")))
                                (lambda (why)
                                  (message "%s: background work unchanged: %s" title why)))))

;;;; Notices

;; A notice tells a session a fact, such as that the user handed an
;; item of its list off to another session.  It is no prompt: it never
;; starts a turn, and nothing waiting for the session waits for it.  It
;; is kept pending for the session's conversation, in a file of
;; `drover-state-directory', until it reaches the agent: with the next
;; prompt drover sends the session, whoever sends it (see
;; `drover--sending-prompts'), or through the session's front end, when
;; it delivers notices itself (:notice of `drover-register-backend'), as
;; OpenCode's joins a running turn.  A notice is never sent alone.
;;
;; A session whose conversation is not known yet, as a terminal of
;; Claude Code before the CLI records it or a shell before its agent
;; started, keeps its notices under its own key: they move to its
;; conversation's once it is known (`drover--notices-rekey'), as drover
;; looks at the session's notices, as its backend reports a change, and
;; as Emacs exits.  Such a key is no session after a restart: the
;; terminals and shells it names went with Emacs, and backends number
;; their sessions anew, so its notices are dropped as the file is read,
;; told of, rather than given to another session.

(defconst drover-notices--version 1
  "Version of the format of the file of the notices pending.")

(defconst drover-notice-limit 600
  "Characters at most of a notice.")

(defconst drover-notice-lines 4
  "Lines at most of a notice.")

(defconst drover-notices-conversation-limit 12
  "Notices pending for one conversation at most, the newest.
Together they stay within the 10,000 characters one hook of Claude Code
may add to a prompt.  Past them the oldest is dropped, warned of, and
the agent told how many went (see `drover-notice-text').")

(defconst drover-notices-limit 500
  "Notices pending at most, the newest.")

(cl-defstruct (drover--notices (:constructor drover--notices-make)
                               (:copier nil))
  "The notices pending for the sessions of this host."
  (stamp (drover-layout 'drover--notices)
         :documentation "The layout it was made of, see `drover-layout'.")
  (pending (make-hash-table :test #'equal)
           :documentation "The notices of each conversation, oldest first, by its key.
Each a plist of :id, :text, :at, :held and :dropped (see `drover-notice'),
and, for a session whose conversation is not known yet, keyed by its
own key, :instance and :title (see `drover--notices-instance').")
  (loaded nil :documentation "Non-nil once the file was read.")
  (unreadable nil :documentation "Non-nil when the file did not read, and is never written over."))

(drover-note-layout 'drover--notices)

(defvar drover--notices nil
  "The notices pending, a `drover--notices', or nil before they are read.")

(defvar drover--notices-instance (format "%x-%x" (emacs-pid) (floor (* 1000 (float-time))))
  "What tells this Emacs from those before it, in the notices kept.
The notices of a session whose conversation is not known yet carry it:
its key names that session in this Emacs alone.")

(defvar drover--notice-carriers (make-hash-table :test #'eq :weakness 'key)
  "The operations `drover--sending-prompts' made, to the operation each wraps.
They are not wrapped again.")

(defun drover-notice-carried (operation)
  "Return the operation a backend registered that OPERATION carries notices for.
OPERATION is a backend's :send or :submit, as `drover-backend-property'
returns it; itself when it carries none."
  (gethash operation drover--notice-carriers operation))

(defun drover-notices-file ()
  "Return the file keeping the notices pending, in `drover-state-directory'."
  (expand-file-name "notices.eld" drover-state-directory))

(defun drover--notice-p (notice)
  "Return non-nil when NOTICE is a notice, as the file keeps one."
  (and (plistp notice)
       (stringp (plist-get notice :id))
       (stringp (plist-get notice :text))
       (numberp (plist-get notice :at))))

(defun drover--notices-table ()
  "Return the notices pending by conversation, read from their file the first time.
A file that does not read is told of, and never written over."
  (unless (drover-layout-current-p drover--notices 'drover--notices)
    (when drover--notices
      (drover-stale-layout "the notices pending"))
    (setq drover--notices (drover--notices-make)))
  (let ((notices drover--notices))
    (unless (drover--notices-loaded notices)
      (setf (drover--notices-loaded notices) t)
      (condition-case err
          (dolist (entry (drover-read-data (drover-notices-file) drover-notices--version :conversations))
            (pcase entry
              (`(,(and key (pred drover--notify-key-p)) . ,(and kept (pred proper-list-p)))
               (when-let* ((kept (drover--notices-trim key (seq-filter #'drover--notice-p kept) nil)))
                 (puthash key
                          (mapcar (lambda (notice)
                                    (append
                                     (list :id (drover-bound-line (plist-get notice :id) 80)
                                           :text (drover-bound-text (plist-get notice :text) drover-notice-lines
                                                                    drover-notice-limit)
                                           :at (plist-get notice :at)
                                           :held (and (plist-get notice :held) t)
                                           :dropped (let ((dropped (plist-get notice :dropped)))
                                                      (and (natnump dropped) (> dropped 0) dropped)))
                                     ;; Waiting for its session's conversation.
                                     (when-let* ((instance (plist-get notice :instance))
                                                 ((stringp instance)))
                                       (list :instance (drover-bound-line instance 80)
                                             :title (let ((title (plist-get notice :title)))
                                                      (and (stringp title) (drover-bound-line title 80)))))))
                                  kept)
                          (drover--notices-pending notices))))))
        (error (setf (drover--notices-unreadable notices) t)
               (drover-warn "The notices pending were not read, and are not written over: %s"
                            (drover-error-message err))))
      (unless (drover--notices-unreadable notices)
        (drover--notices-drop-strays)))
    (drover--notices-pending notices)))

(defun drover--notices-stray-p (notice)
  "Return non-nil when an Emacs before this one gave NOTICE to a session.
To one not knowing its conversation, which kept it by its own key."
  (let ((instance (plist-get notice :instance)))
    (and instance (not (equal instance drover--notices-instance)))))

(defun drover--notices-drop-strays ()
  "Drop the notices waiting for a conversation in an Emacs before this one.
Those it gave sessions not knowing their conversation yet.  Their keys
name sessions of that Emacs, gone with it, which backends may give
sessions of this one: those notices could only reach another session.
Each session's are told of, by its title."
  (let ((table (drover--notices-pending drover--notices))
        (strays nil))
    (maphash (lambda (key notices)
               (when-let* ((gone (seq-filter #'drover--notices-stray-p notices)))
                 (push (cons key gone) strays)))
             table)
    (when strays
      (pcase-dolist (`(,key . ,gone) strays)
        (let ((kept (seq-remove #'drover--notices-stray-p (gethash key table))))
          (if kept (puthash key kept table) (remhash key table)))
        (drover-warn "Drover dropped the %s given %s before Emacs restarted: it ended before drover knew its conversation: %s"
                     (if (length= gone 1) "notice" (format "%d notices" (length gone)))
                     (if-let* ((title (seq-some (lambda (notice) (plist-get notice :title)) gone)))
                         (format "\"%s\"" title)
                       (format "%s" key))
                     (drover-dropped-names (mapcar (lambda (notice) (plist-get notice :text)) gone))))
      (drover--notices-save))))

(defun drover--notices-save ()
  "Write the notices pending, the newest, warning when they cannot be."
  (let ((table (drover--notices-table))
        (entries nil)
        (count 0))
    (if (drover--notices-unreadable drover--notices)
        (drover-warn "The file of the notices pending did not read: not writing over it")
      (maphash (lambda (key notices) (push (cons key notices) entries)) table)
      (setq entries (sort entries :key (lambda (entry) (plist-get (car (last (cdr entry))) :at)) :reverse t))
      ;; The conversations given a notice longest ago go first.
      (setq entries (seq-take-while (lambda (entry)
                                      (<= (cl-incf count (length (cdr entry))) drover-notices-limit))
                                    entries))
      (maphash (lambda (key _notices)
                 (unless (assoc key entries)
                   (remhash key table)))
               (copy-hash-table table))
      (condition-case err
          (drover-write-data (drover-notices-file) "Notices pending for sessions" drover-notices--version
                             :conversations entries)
        (error (drover-warn "The notices pending were not kept: %s" (drover-error-message err)))))))

(defun drover-notices-pending (key)
  "Return the notices pending for the conversation KEY, oldest first.
KEY is the key of a conversation of this host (see
`drover--conversation-key').  Each is a plist of :id, :text, :at, when
it was given, :held, non-nil while a front end holds it, to deliver it
itself, and :dropped, how many older notices were dropped before it
\(see `drover-notice-text', which front ends deliver).  The list is a
copy."
  (copy-tree (gethash key (drover--notices-table))))

(defun drover-notice-text (notice)
  "Return the text of NOTICE as it reaches the agent.
After a line telling how many older notices were dropped before it,
when some were (its :dropped): the agent learns that it missed some."
  (let ((dropped (plist-get notice :dropped)))
    (if (and (natnump dropped) (> dropped 0))
        (format "(%d older notice%s went unsent: drover keeps %d pending at most.)\n%s"
                dropped (if (= dropped 1) "" "s") drover-notices-conversation-limit
                (plist-get notice :text))
      (plist-get notice :text))))

(defun drover--notices-trim (key notices title)
  "Return NOTICES, those pending for the conversation KEY, the newest kept.
`drover-notices-conversation-limit' at most: the oldest past it are
dropped, warned of, naming the conversation by TITLE, else KEY, and
the oldest kept counts them in its :dropped, with those they counted."
  (let ((cut (- (length notices) drover-notices-conversation-limit)))
    (if (<= cut 0)
        notices
      (let* ((dropped (seq-take notices cut))
             (kept (mapcar #'copy-sequence (nthcdr cut notices)))
             (count (apply #'+ cut (mapcar (lambda (notice) (or (plist-get notice :dropped) 0)) dropped))))
        (setcar kept (plist-put (car kept) :dropped (+ count (or (plist-get (car kept) :dropped) 0))))
        (drover-warn-dropped
         (list 'notices key)
         "Drover dropped the %s pending for %s, past %d: %s"
         (if (= cut 1) "oldest notice" (format "%d oldest notices" cut))
         (if title (format "\"%s\"" (drover-bound-line (format "%s" title) 60)) (format "%s" key))
         drover-notices-conversation-limit
         (drover-dropped-names (mapcar (lambda (notice) (plist-get notice :text)) dropped)))
        kept))))

(defun drover--notices-put (key notices)
  "Keep NOTICES as those pending for the conversation KEY, and write the file."
  (if notices
      (puthash key notices (drover--notices-table))
    (remhash key (drover--notices-table)))
  (drover--notices-save))

(defun drover-notices-delivered (key ids)
  "Note that the notices IDS of the conversation KEY reached its agent.
They are pending no longer.  For the front ends delivering notices
themselves (see :notice in `drover-register-backend')."
  (let ((notices (gethash key (drover--notices-table))))
    (when (seq-some (lambda (notice) (member (plist-get notice :id) ids)) notices)
      (drover--notices-put key (seq-remove (lambda (notice) (member (plist-get notice :id) ids)) notices)))))

(defun drover-notices-release (key ids)
  "Note that no front end holds the notices IDS of the conversation KEY any longer.
They go with the next prompt drover sends a session of KEY.  For the
front ends delivering notices themselves, when they cannot."
  (drover--notices-hold key (seq-keep (lambda (notice)
                                        (and (plist-get notice :held)
                                             (not (member (plist-get notice :id) ids))
                                             (plist-get notice :id)))
                                      (gethash key (drover--notices-table)))))

(defun drover--notices-hold (key ids)
  "Mark the notices IDS of the conversation KEY held, and those alone."
  (let ((notices (gethash key (drover--notices-table)))
        (changed nil))
    (dolist (notice notices)
      (let ((held (and (member (plist-get notice :id) ids) t)))
        (unless (eq held (and (plist-get notice :held) t))
          (plist-put notice :held held)
          (setq changed t))))
    (when changed
      (drover--notices-save))))

(defun drover--notices-offer (session)
  "Give the front end of SESSION the notices pending for its conversation.
When it delivers notices itself (:notice of `drover-register-backend'):
those it says it holds are held, the others not.  A front end that does
not leaves them as they are, for the prompts drover sends."
  (let* ((key (drover--notices-key session))
         (notices (drover-notices-pending key))
         (function (and notices (drover-backend-property session :notice))))
    (when (functionp function)
      (let ((held (drover-with-reporting "notices"
                    (funcall function session notices))))
        (drover--notices-hold key (and (proper-list-p held) held))))))

(defun drover-notice (session text)
  "Tell SESSION, of this host, the notice TEXT, without starting a turn.
TEXT, a line or two, tells a fact, such as that the user handed an item
off.  It is kept pending for SESSION's conversation, across restarts,
the newest `drover-notices-conversation-limit', and reaches its agent
through its front end, when that delivers notices itself (see :notice
in `drover-register-backend'), else with the next prompt drover sends
SESSION, whoever sends it: it never goes alone, and nothing waits for
it.  A SESSION not knowing its conversation yet keeps it until it does
\(see `drover--notices-rekey').  Return its identifier.  The notices of
a session of another host are its host's to keep: signal an error (see
`drover-notice-give')."
  (when (or (drover-session-host session) (drover-backend-property session :remote))
    (error "The notices of %s are kept on its host" (drover-session-display-title session)))
  (let* ((key (drover--notices-key session))
         (text (or (drover-bound-text (string-trim (substring-no-properties text))
                                      drover-notice-lines drover-notice-limit)
                   ""))
         (id (format "%x-%x" (floor (* 1000 (float-time))) (random #x10000000)))
         (notices (gethash key (drover--notices-table)))
         (title (drover-session-display-title session))
         ;; Kept by the session's own key until its conversation is known.
         (waiting (and (not (drover-session-engine-key session))
                       (list :instance drover--notices-instance
                             :title (drover-bound-line (format "%s" title) 80)))))
    (when (string-empty-p text)
      (error "An empty notice tells nothing"))
    (drover--notices-put key (drover--notices-trim
                              key (append notices (list (append (list :id id :text text :at (float-time) :held nil)
                                                                waiting)))
                              title))
    (when waiting
      (add-hook 'kill-emacs-hook #'drover--notices-rekey-waiting))
    (drover--notices-offer session)
    id))

(defun drover-notice-give (session text callback)
  "Tell SESSION, of this host or another, the notice TEXT.
Its host keeps and gives it, as `drover-notice' does here.  Nothing is
waited for: CALLBACK is called once, at once or later, with nil when the
notice is kept, else with why it is not, a line."
  (cond
   ((not (or (drover-session-host session) (drover-backend-property session :remote)))
    (funcall callback (condition-case err
                          (progn (drover-notice session text) nil)
                        (error (or (drover-bound-line (drover-error-message err)) "failed")))))
   ((not (and (featurep 'drover-remote) (require 'drover-remote-notice nil t)))
    (funcall callback (format "it runs on %s, and `drover-remote-mode' is off"
                              (drover-host-label (drover-session-host session)))))
   (t (drover-remote-notice-give session text callback))))

(defun drover--notices-key (session)
  "Return the key of the notices of SESSION, the notices waiting moved there.
Its conversation's key, as `drover--conversation-key' tells it; the
notices given SESSION before its conversation was known move to it
once it is (see `drover--notices-rekey')."
  (drover--notices-rekey session)
  (drover--conversation-key session))

(defun drover--notices-rekey (session)
  "Move the notices given SESSION before its conversation was known to it.
Once SESSION's conversation is known (`drover-session-engine-key'), the
notices this Emacs kept by SESSION's own key join those of the
conversation, oldest first, the newest
`drover-notices-conversation-limit' kept, those dropped warned of.
Each moves once: none stays by the own key.  Return non-nil when some
moved."
  (when-let* ((engine-key (drover-session-engine-key session))
              (own (drover-session-key session))
              ((not (equal own engine-key)))
              (table (drover--notices-table))
              (waiting (seq-filter (lambda (notice) (equal (plist-get notice :instance) drover--notices-instance))
                                   (gethash own table))))
    (let ((kept (seq-remove (lambda (notice) (memq notice waiting)) (gethash own table)))
          (moved (mapcar (lambda (notice)
                           (let ((notice (copy-sequence notice)))
                             (cl-remf notice :instance)
                             (cl-remf notice :title)
                             notice))
                         waiting)))
      (if kept (puthash own kept table) (remhash own table))
      (puthash engine-key
               (drover--notices-trim engine-key
                                     (sort (append (gethash engine-key table) moved)
                                           :key (lambda (notice) (plist-get notice :at)))
                                     (drover-session-display-title session))
               table)
      (drover--notices-save)
      t)))

(defun drover--notices-waiting ()
  "Return the keys of this Emacs's sessions whose notices wait for a conversation.
Nil before the notices were read: none was given since."
  (when (and (drover-layout-current-p drover--notices 'drover--notices)
             (drover--notices-loaded drover--notices))
    (let ((keys nil))
      (maphash (lambda (key notices)
                 (when (seq-some (lambda (notice) (equal (plist-get notice :instance) drover--notices-instance))
                                 notices)
                   (push key keys)))
               (drover--notices-pending drover--notices))
      keys)))

(defun drover--notices-rekey-waiting ()
  "Move the notices of the sessions that learnt their conversation to it.
As backends report changes, and as Emacs exits, while the terminals and
shells live: a session whose conversation is known gets the notices
given it before, through its front end when that delivers notices
itself (see `drover--notices-offer').  A session gone, or not knowing
its conversation yet, keeps them waiting."
  (dolist (key (drover--notices-waiting))
    (drover-with-reporting "notices"
      (when-let* ((session (drover-find (car key) (cdr key)))
                  ((drover--notices-rekey session)))
        (drover--notices-offer session)))))

(defun drover--notices-claim (session text)
  "Return TEXT, a prompt going to SESSION, with the notices riding with it.
As (TEXT . RESTORE): the notices pending for SESSION's conversation that
no front end holds follow TEXT, a blank line before each, and are
pending no longer; RESTORE, a function of no argument, makes them
pending again, for a prompt that did not go, nil when none rides.  The
front end is given the notices first (see `drover--notices-offer').  A
prompt that begins with a slash carries none: a command of its front
end would read them as its argument.  They wait for the next prompt."
  (if (or (not (stringp text))
          (string-prefix-p "/" (string-trim-left text))
          (not (drover-session-p session)))
      (cons text nil)
    (let ((key (drover--notices-key session)))
      (if (null (gethash key (drover--notices-table)))
          (cons text nil)
        (drover--notices-offer session)
        (let* ((notices (gethash key (drover--notices-table)))
               (riding (seq-remove (lambda (notice) (plist-get notice :held)) notices)))
          (if (null riding)
              (cons text nil)
            (drover--notices-put key (seq-filter (lambda (notice) (plist-get notice :held)) notices))
            (cons (concat (string-trim-right text) "\n\n"
                          (mapconcat #'drover-notice-text riding "\n\n"))
                  (lambda ()
                    (drover--notices-put
                     key (drover--notices-trim key (append riding (gethash key (drover--notices-table)))
                                               (drover-session-display-title session)))))))))))

;;;;; Commands

;; A prompt that begins with /NAME names a slash command of its session's
;; front end.  A terminal or a shell runs it from the text typed.  A
;; front end running commands through a request of their own, as
;; OpenCode's service, takes a prompt as text, whatever it begins with:
;; the command would reach the model as its name.  So drover asks such a
;; front end which commands the session offers (:commands) and has it
;; run the one named (:command), in the operations every prompt goes
;; through, :send and :submit, as it adds notices there: the prompt, the
;; queue of scheduled prompts, the tools of agents and other hosts all
;; send through them.

(defconst drover-prompt-own-commands '("handoff")
  "Names following a slash that are drover's own, never a front end's command.
A line /handoff of a prompt is replaced before the prompt goes (see
`drover-handoff-expand'); one left as written, under no quote, is text.")

(defvar drover-prompt-commands-timeout 30
  "Seconds a front end may take to tell the commands of a session.
Past them, a prompt that begins with a slash, waiting to know whether
it names a command, fails, and is told as a prompt that did not go:
sent as text, a command would reach the model as its name.")

(defun drover-prompt-command (text)
  "Return the slash command TEXT, a prompt, begins with, or nil.
As (NAME . ARGUMENTS): NAME follows the slash TEXT begins with, blanks
aside, up to a blank or the end, and ARGUMENTS is what follows, trimmed,
perhaps empty and of several lines.  Nil for a text that begins
otherwise, for a path, as /usr/bin, whose name holds a slash, and for
drover's own lines (see `drover-prompt-own-commands').  Whether NAME is
a command is its session's front end's to tell."
  (when (and (stringp text)
             (string-match "\\`[ \t\n]*/\\([[:alnum:]][[:alnum:]_.:-]*\\)\\(?:[ \t\n]+\\([^z-a]*\\)\\)?\\'"
                           text))
    (let ((name (match-string 1 text))
          (arguments (string-trim (or (match-string 2 text) ""))))
      (unless (member name drover-prompt-own-commands)
        (cons name arguments)))))

(defun drover--command-or-text (session text command prompt fail)
  "Run the command TEXT begins with in SESSION, else send TEXT as a prompt.
COMMAND is called with a name and its arguments when TEXT begins with
/NAME (see `drover-prompt-command') and the backend of SESSION, which
runs commands itself (its :commands and :command), tells NAME among the
commands SESSION offers; PROMPT is called with no argument otherwise,
at once for a backend running no command and for a text naming none.
The backend may answer later: what COMMAND or PROMPT signals then goes
to FAIL, a function of the error, rather than to nobody; what they
signal before this returns is signaled.  One that has not answered
after `drover-prompt-commands-timeout' seconds fails so too, and its
answer counts no more."
  (let* ((named (drover-prompt-command text))
         (commands (and named (drover-backend-property session :commands)))
         (run (and named (drover-backend-property session :command))))
    (if (not (and (functionp commands) (functionp run)))
        (funcall prompt)
      (let* ((inside t)
             (answered nil)
             (timer nil)
             (answer (lambda (names)
                       (unless answered
                         (setq answered t)
                         (when (timerp timer)
                           (cancel-timer timer))
                         (let ((go (lambda ()
                                     (if (and (proper-list-p names) (member (car named) names))
                                         (funcall command (car named) (cdr named))
                                       (funcall prompt)))))
                           (if inside
                               (funcall go)
                             (condition-case err
                                 (funcall go)
                               (error (funcall fail err)))))))))
        (condition-case err
            (funcall commands session answer)
          (error
           ;; A backend that cannot tell its commands sends the text.
           (if answered
               (signal (car err) (cdr err))
             (funcall answer nil))))
        (setq inside nil)
        (unless answered
          (setq timer
                (run-at-time drover-prompt-commands-timeout nil
                             (lambda ()
                               (drover-with-reporting "prompt command"
                                 (unless answered
                                   (setq answered t)
                                   (funcall fail (list 'error
                                                       (format "its commands were not told within %d s"
                                                               drover-prompt-commands-timeout)))))))))))))

(defvar drover-submitted-text-functions nil
  "Functions called with (SESSION TEXT) as drover submits TEXT to SESSION.
Through a backend's :submit: a prompt of an agent, a schedule or
another host, never one the user typed, as what decides on the user's
behalf must tell (see `drover-sent-text-functions').")

(defun drover--sending-prompts (properties)
  "Return PROPERTIES, a backend's, its :send and :submit as every prompt goes.
Each runs the command its prompt begins with, when the backend runs
commands itself and its session offers that one (see
`drover--command-or-text'), for every caller.  Otherwise it adds the
notices pending for its session to the prompt (see
`drover--notices-claim'), and makes them pending again when the prompt
did not go: :send signaling, :submit calling its ELSE.  A command
carries no notice.  A proxy of another host's sessions (:remote) is
left as it is: the commands and the notices of its sessions are their
owner's."
  (if (plist-get properties :remote)
      properties
    (let ((properties (copy-sequence properties))
          (send (plist-get properties :send))
          (submit (plist-get properties :submit)))
      (when (and (functionp send) (not (gethash send drover--notice-carriers)))
        (let ((carrier
               (lambda (session text &rest more)
                 (drover--command-or-text
                  session text
                  (lambda (name arguments)
                    (funcall (drover-backend-property session :command) session name arguments
                             (list :token (car more) :attachments (cadr more))))
                  (lambda ()
                    (pcase-let ((`(,text . ,restore) (drover--notices-claim session text)))
                      (condition-case err
                          (apply send session text more)
                        (error (when restore (funcall restore))
                               (signal (car err) (cdr err))))))
                  (lambda (err)
                    (drover-warn "%s did not take the prompt: %s; it is in the kill ring"
                                 (drover-session-display-title session) (drover-error-message err)))))))
          (puthash carrier send drover--notice-carriers)
          (setq properties (plist-put properties :send carrier))))
      (when (and (functionp submit) (not (gethash submit drover--notice-carriers)))
        (let ((carrier
               (lambda (session text then else &optional attachments)
                 (drover-run-hook-reporting 'drover-submitted-text-functions session text)
                 (drover--command-or-text
                  session text
                  (lambda (name arguments)
                    (funcall (drover-backend-property session :command) session name arguments
                             (append (list :then then :else else)
                                     (and attachments (list :attachments attachments)))))
                  (lambda ()
                    (pcase-let ((`(,text . ,restore) (drover--notices-claim session text)))
                      (condition-case err
                          (apply submit session text then
                                 (if (and restore else)
                                     (lambda (&rest why)
                                       (drover-with-reporting "notices"
                                         (funcall restore))
                                       (apply else why))
                                   else)
                                 (and attachments (list attachments)))
                        (error (when restore (funcall restore))
                               (signal (car err) (cdr err))))))
                  (lambda (err)
                    (if (functionp else)
                        (funcall else (drover-error-message err))
                      (drover-warn "%s did not take the prompt: %s"
                                   (drover-session-display-title session) (drover-error-message err))))))))
          (puthash carrier submit drover--notice-carriers)
          (setq properties (plist-put properties :submit carrier))))
      properties)))

;;;; Text the user sent

(defvar drover-sent-text-functions nil
  "Functions called with (SESSION TEXT BUFFER START) as the user sends TEXT.
TEXT is what the user wrote and sent to SESSION, from drover's prompt
or the session's front end; BUFFER is SESSION's buffer, or nil, and
START where TEXT begins in it, nil when unknown.  SESSION is nil for a
session TEXT starts, not known yet: a function may then return a
function, called with the session once it started.

They run in the command that sent TEXT, so that they may ask the user;
a quit stops the functions left, never the send, and an error of one
does not stop the others.  Nothing runs while `inhibit-interaction' is
non-nil, as for another host or an agent: TEXT is not the user's.
Scheduled prompts read it to offer watching what TEXT names (see
`drover-schedule-define-trigger').")

(defun drover-note-sent-text (session text &optional buffer start)
  "Run `drover-sent-text-functions' for TEXT the user sent to SESSION.
BUFFER and START are as the functions get them.  Front ends call this,
in the command that sent TEXT, for what the user sends in their own
buffers, and drover's prompt for what it sends.  TEXT going to a
session of this host is told to `drover-user-prompt-functions' too,
unless its backend tells them itself (:prompts-told).  Return a function
of one argument, the session started, which calls what the functions
returned for SESSION nil; for another SESSION, it does nothing."
  (let ((later nil))
    (when (and (stringp text) (not (string-blank-p text)) (not inhibit-interaction))
      (condition-case nil
          (run-hook-wrapped 'drover-sent-text-functions
                            (lambda (function)
                              (let ((result (drover-with-reporting (if (symbolp function)
                                                                       (symbol-name function)
                                                                     "sent text")
                                              (funcall function session text buffer start))))
                                (when (and (null session) (functionp result))
                                  (push result later)))
                              nil))
        ;; The text is sent: a question quit answers no.
        (quit nil)))
    (setq later (nreverse later))
    (when (and (drover-session-p session) (stringp text) (not (string-blank-p text)) (not inhibit-interaction)
               (not (drover-session-host session))
               (not (drover-backend-property session :prompts-told)))
      (drover-note-user-prompt (drover--conversation-key session) text))
    (lambda (started)
      (dolist (function later)
        (drover-with-reporting "sent text"
          (funcall function started))))))

;;;; Prompts the user sent, wherever written

(defvar drover-user-prompt-functions nil
  "Functions called with (KEY TEXT TIME ID) for a prompt the user sent.
KEY is the key of the conversation of this host it went to (see
`drover--conversation-key'), TEXT what the user wrote, TIME when it was
sent, a float time, and ID what names it where its source does, a
string, else nil: a source catching up may tell a prompt again, with
its ID.  They are told of every prompt the user sends a session of this
host, wherever written: drover's prompt and the front ends' buffers
here (see `drover-note-sent-text'), the mirror of a terminal or a shell
on another host or a phone, the prompt another host's user sent there,
and, for a backend telling them (:prompts-told in
`drover-register-backend'), what its sessions' other clients sent.
Never a prompt drover submits for an agent or a schedule.  They run
outside the command and never ask.  Each returns a plist of what it did,
or nil.")

(defvar drover-sending-user-prompt nil
  "Non-nil while a prompt the user wrote goes to a backend's :send.
Bound by drover's prompt as it sends what the user wrote, so that a
backend of another host's sessions tells that host whose prompt it is.")

(defun drover-note-user-prompt (key text &optional time id)
  "Tell `drover-user-prompt-functions' of TEXT, a prompt the user sent.
To the conversation KEY, at TIME, now by default; ID is as the
functions get it.  Return what they did, their plists appended."
  (let ((done nil))
    (when (and key (stringp text) (not (string-blank-p text)))
      (run-hook-wrapped 'drover-user-prompt-functions
                        (lambda (function)
                          (let ((result (drover-with-reporting "prompt of the user"
                                          (funcall function key text (or time (float-time)) id))))
                            (when (and result (plistp result))
                              (setq done (append done result))))
                          nil)))
    done))

(defun drover-pending-prompts (session)
  "Return how many pending prompts of SESSION its backend can withdraw, maybe 0.
They are prompts sent to SESSION that it has not taken yet, as those
sent while a turn runs (see the backend properties :pending-prompts and
:edit-pending).  It costs what the backend's count costs, little."
  (let ((count (and (drover-supports-p session :edit-pending)
                    (functionp (drover-backend-property session :pending-prompts))
                    (drover-with-reporting "pending prompts"
                      (drover-backend-call session :pending-prompts)))))
    (if (natnump count) count 0)))

(defun drover-edit-pending-prompt (session)
  "Withdraw a pending prompt of SESSION to edit it and send it again.
A pending prompt is one sent to SESSION that it has not taken yet, as
one sent while a turn runs; with several, which one is read.  Its
backend withdraws it, and its text, attachments included, goes where
the backend puts a prompt to edit: for OpenCode sessions, drover's
prompt, set to go to SESSION (see `drover-opencode-edit-old-input').
The session needs no buffer shown.  Interactively, SESSION is the
session at point."
  (interactive (list (drover-session-at-point)))
  (when (zerop (drover-pending-prompts session))
    (user-error "No prompt of %s is pending" (drover-session-display-title session)))
  (drover-backend-call session :edit-pending))

(defun drover-interrupt (sessions)
  "Stop the running turns of SESSIONS, a session or a list of sessions.
Interactively, SESSIONS are the selected sessions running a turn, or
the session at point (see `drover--selected-for'), after confirmation."
  (interactive (let ((sessions (drover--selected-for :interrupt #'drover--running-p "runs a turn")))
                 (drover--confirm "Interrupt" sessions)
                 (list sessions)))
  (let ((now (float-time)))
    (dolist (session (if (drover-session-p sessions) (list sessions) sessions))
      (puthash (drover-session-key session) now drover--interrupted)))
  (drover--act sessions :interrupt "Interrupted %s" :verb "Interrupting"))

(defun drover-archive (sessions)
  "Archive SESSIONS, a session or a list of sessions, and close their buffers.
Each is archived by its backend, else by drover, then its buffer closes,
without asking, at once or, for a buffer running its agent, once its
turn ends (see `drover-archive-session').  Interactively, SESSIONS are
the selected sessions that may be archived, or the session at point, as
`drover--selected-for' tells, without confirmation: the conversations
stay, and what a buffer holds unsent goes to the kill ring."
  (interactive (list (drover--selected-for nil #'drover-archivable-p "can be archived")))
  (drover--act sessions #'drover-archive-session "Archived %s"
               :note #'drover--archive-note :verb "Archiving" :step #'drover--archive-step
               :kind #'drover--archive-kind :finish #'drover--archive-finish
               :notes #'drover--archive-notes))

(defun drover-unarchive (sessions)
  "Restore SESSIONS from the archive, a session or a list of sessions.
Each comes back from its backend's archive or drover's (see
`drover-unarchive-session').  Interactively, SESSIONS are the selected
sessions that are archived, or the session at point (see
`drover--selected-for'); archived sessions show while
`drover-show-archived' is set."
  (interactive (list (drover--selected-for nil #'drover-unarchivable-p "is archived")))
  (drover--act sessions #'drover-unarchive-session "Unarchived %s"
               :verb "Restoring" :step #'drover--unarchive-step :kind #'drover--unarchive-kind))

(defun drover--toggle-restores-p (sessions)
  "Return non-nil when toggling the archive of SESSIONS restores them.
SESSIONS is a session or a list: a session alone is restored when
archived; of several, all must be, else those not archived are archived."
  (if (drover-session-p sessions)
      (drover-session-archived-p sessions)
    (and sessions (seq-every-p #'drover-unarchivable-p sessions))))

(defun drover-archive-toggle (sessions)
  "Archive SESSIONS, or restore them when they are archived.
SESSIONS is a session or a list of sessions.  A session alone is
restored when archived (see `drover-unarchive'), else archived (see
`drover-archive').  Of several, the archived ones are restored when
all are; otherwise those that may be archived are, the archived ones
left as they are.  Interactively, SESSIONS are the selected sessions,
or the session at point (see `drover--selected-for')."
  (interactive (list (let ((sessions (drover-selected-sessions)))
                       (cond ((null (cdr sessions)) (car sessions))
                             ((seq-every-p #'drover-unarchivable-p sessions) sessions)
                             (t (or (seq-filter #'drover-archivable-p sessions)
                                    (user-error "None of the %d selected sessions can be archived"
                                                (length sessions))))))))
  (if (drover--toggle-restores-p sessions)
      (drover-unarchive sessions)
    (drover-archive sessions)))

(defun drover-mark-seen (sessions)
  "Mark the ended turns of SESSIONS seen, a session or a list of sessions.
Interactively, SESSIONS are the selected sessions whose turn ended
unseen, or the session at point (see `drover--selected-for')."
  (interactive (list (drover--selected-for :mark-seen #'drover--ended-unseen-p
                                           "ended a turn unseen")))
  (drover--act sessions :mark-seen "Marked %s seen" :verb "Marking seen"))

(defun drover-preview (session callback)
  "Call CALLBACK with a string showing where SESSION stands, or nil.
The string is bounded, its end kept (see `drover-bound-text');
CALLBACK is called at most once, reporting its error briefly when it is
called back out of a command."
  (let ((called nil))
    (drover-backend-call session :preview
                         (lambda (text)
                           (unless called
                             (setq called t)
                             (drover-with-reporting "preview"
                               (funcall callback (drover-bound-text text nil nil t))))))))

(defun drover--bound-changes (changes)
  "Return CHANGES, files a session changed, bounded.
A list of (FILE ADDITIONS DELETIONS), cut to a hundred, each name to a
line (see `drover-bound-line')."
  (mapcar (lambda (change)
            (if (consp change)
                (cons (drover-bound-line (car change)) (cdr change))
              change))
          (seq-take (and (listp changes) changes) 100)))

(defun drover--bound-recap (recap)
  "Return RECAP, as `drover-recap' tells it, its texts bounded.
Its prompt, reply and error to `drover-text-lines' lines and
`drover-text-limit' characters, its command to a line, its files to a
hundred, each name to a line (see `drover-bound-text',
`drover-bound-line')."
  (if (not (listp recap))
      (list :failure "Malformed recap")
    (let ((bounded nil))
      (while recap
        (let ((key (pop recap))
              (value (pop recap)))
          (push key bounded)
          (push (pcase key
                  ((or :prompt :reply :error) (drover-bound-text value))
                  ((or :failure :command) (drover-bound-line value))
                  ((or :changes :files) (drover--bound-changes value))
                  (_ value))
                bounded)))
      (nreverse bounded))))

(defvar drover-changes-files-function nil
  "Function of a session of this host returning the files it changed, or nil.
The files all its turns changed, as `drover-changes' read them, a list
of (FILE ADDITIONS DELETIONS) as `drover-recap' tells them; nil while
unknown, or when it changed none.  It must cost a lookup.")

(defun drover--recap-files (session recap)
  "Return RECAP, the recap of SESSION, with the files all its turns changed.
Those `drover-changes-files-function' knows of a session of this host,
as :files; RECAP itself when it knows none.  Another host's recaps come
with the files their owner knows."
  (if-let* (((and drover-changes-files-function (listp recap)))
            ((null (drover-session-host session)))
            (files (drover-with-reporting "session changes"
                     (funcall drover-changes-files-function session)))
            ((consp files)))
      (append recap (list :files files))
    recap))

(defun drover-recap (session callback)
  "Fetch a recap of the last turn of SESSION, and call CALLBACK with it.
The recap is a plist; each member is nil when unknown or empty:

 :prompt   The user's last prompt, as text.
 :command  The command line that made the prompt, such as \"/turns\",
           when a command did: the prompt is then what it expanded to.
 :reply    The agent's newest reply to it, as text: what it said last.
 :changes  The files the turn changed, a list of (FILE ADDITIONS
           DELETIONS): FILE a name, absolute or relative to the
           session's directory, ADDITIONS and DELETIONS counts of lines,
           or nil when the backend does not know them.
 :error    The error that ended the turn, in full.
 :files    The files all the session's turns changed, as :changes,
           when known (see `drover-changes-files-function').

When nothing could be fetched, the recap is (:failure MESSAGE), with
:files all the same when known.  Its texts are bounded (see
`drover--bound-recap').  The backend's :recap fetches it in the
background; CALLBACK is called once, possibly before this returns, an
error it signals reported briefly.  A backend without :recap, or
failing from the start, calls CALLBACK with a failure at once."
  (let ((called nil))
    (cl-flet ((deliver (recap)
                (unless called
                  (setq called t)
                  ;; Often called back from a process or a timer.
                  (drover-with-reporting "recap"
                    (funcall callback (drover--bound-recap (drover--recap-files session recap)))))))
      (if-let* ((function (drover-backend-property session :recap))
                ((functionp function)))
          (condition-case err
              (funcall function session #'deliver)
            (error (deliver (list :failure (drover-error-message err)))))
        (deliver (list :failure (format "%s sessions tell no recap"
                                        (drover-backend-label session))))))))

(defun drover-last-reply (session callback &optional limit)
  "Fetch the last reply of SESSION, whole, and call CALLBACK with it.
The agent's newest reply of the session's last turn, what it said last
to the user, as `drover-recap' reads it; but LIMIT characters of it,
`drover-reply-limit' by default, where a recap tells its first lines.
CALLBACK gets a plist:

 :reply    The reply, as text, cut to LIMIT characters when it holds
           more; nil when the session replied nothing yet.
 :length   The characters the whole reply holds, when :reply is cut.
 :cut      Non-nil when :reply is cut and nothing tells its whole
           length, as what a host of an older drover tells.
 :failure  Why nothing could be read, a line, instead of the others.

A backend with :last-reply reads it itself, as the proxy of another
host asks that host; otherwise the reply is its :recap's (see
`drover-register-backend').  CALLBACK is called once, possibly before
this returns, an error it signals reported briefly; nothing is waited
for."
  (let ((limit (or limit drover-reply-limit))
        (called nil))
    (cl-flet ((deliver (told)
                (unless called
                  (setq called t)
                  ;; Often called back from a process or a timer.
                  (drover-with-reporting "last reply"
                    (funcall
                     callback
                     (let* ((failure (and (listp told) (plist-get told :failure)))
                            (reply (and (listp told) (not failure) (plist-get told :reply)))
                            (reply (and (stringp reply) (string-trim (substring-no-properties reply))))
                            (reply (and reply (not (string-empty-p reply)) reply))
                            (length (and (listp told) (plist-get told :length))))
                       (cond
                        ((not (listp told)) (list :failure "Malformed reply"))
                        (failure (list :failure (or (drover-bound-line (format "%s" failure)) "failed")))
                        ((null reply) nil)
                        ((length> reply limit)
                         (list :reply (string-trim-right (string-limit reply limit))
                               :length (if (and (natnump length) (length< reply length))
                                           length
                                         (length reply))))
                        ((and (natnump length) (length< reply length))
                         (list :reply reply :length length))
                        ((plist-get told :cut) (list :reply reply :cut t))
                        (t (list :reply reply)))))))))
      (let ((whole (drover-backend-property session :last-reply))
            (recap (drover-backend-property session :recap)))
        (condition-case err
            (cond
             ((functionp whole) (funcall whole session limit #'deliver))
             ((functionp recap) (funcall recap session #'deliver))
             (t (deliver (list :failure (format "%s sessions tell no reply"
                                                (drover-backend-label session))))))
          (error (deliver (list :failure (drover-error-message err)))))))))

(defun drover-rename (session title)
  "Rename SESSION to TITLE.
Interactively, SESSION is the session at point, and TITLE is read with
its current title as the default."
  (interactive (let* ((session (drover-session-at-point))
                      (current (drover-session-title session))
                      (title (string-trim (read-string (format-prompt "Rename to" current)
                                                       nil nil current))))
                 (when (string-empty-p title)
                   (user-error "A session needs a title"))
                 (list session title)))
  (drover-backend-call session :rename title))

(defvar drover-conversation-deleted-functions nil
  "Abnormal hook run with the key of a conversation deleted for good.
The key of the conversation of a session of this host (see
`drover--conversation-key'), or the key here of a session of another
host, which its host deleted.  For what drover keeps of a conversation
beside its session, to let it go with it, as the list of its items.
Run by `drover-note-deleted'.")

(defun drover-note-deleted (key)
  "Note that the conversation KEY was deleted for good, whatever deleted it.
KEY is as `drover-conversation-deleted-functions' takes it.  Drover's
own deletion of a session notes it (see `drover-delete-session'); a
backend whose engine tells that something else deleted a conversation
notes it too, as OpenCode's service tells of a session any of its
clients deleted.  Noted twice, a deletion does nothing the second time."
  (drover-run-hook-reporting 'drover-conversation-deleted-functions key))

(defun drover-delete-session (session &optional then else)
  "Delete SESSION for good through its backend, without asking.
Drover then forgets it: the records of it fetched as older or archived,
its conversation in drover's own archive, and what its modules keep of
the conversation (see `drover-conversation-deleted-functions').  THEN,
if any, is called with no argument once SESSION is deleted; ELSE with a
message, if the
backend refused, which is otherwise told as a warning.  A backend
confirming deletions (:delete-confirms) tells later.  Once deleted, what
its engine leaves of the conversation is too (see
`drover-recorded-deleted'), by its host for a session of another."
  (let ((title (drover-session-display-title session)))
    (drover--call-confirming
     session :delete
     (lambda ()
       (drover-with-reporting "delete"
         (unless (drover-session-host session)
           (drover-recorded-deleted (drover-session-engine session) (drover-session-engine-id session) title))
         (drover--forget-fetched session)
         (drover--archive-forget session)
         (drover--close-cancel session)
         (drover--archive-changed session)
         (drover-note-deleted (if (drover-session-host session)
                                  (drover-session-key session)
                                (drover--conversation-key session)))
         (when then
           (funcall then))))
     (lambda (message)
       (drover-with-reporting "delete"
         (if else
             (funcall else message)
           (drover-warn "Could not delete %s: %s" title message)))))))

(defun drover-delete (sessions)
  "Delete SESSIONS for good, a session or a list of sessions.
Interactively, SESSIONS are the selected sessions, or the session at
point (see `drover--selected-for'), after a confirmation naming them,
typed in full."
  (interactive (let ((sessions (drover--selected-for :delete nil "can be deleted")))
                 (drover--confirm "Delete" sessions " for good" t)
                 (list sessions)))
  (drover--act sessions #'drover-delete-session "Deleted %s"
               :verb "Deleting" :step #'drover--delete-step :kind #'drover--delete-kind))

(defun drover-fork (&optional session)
  "Fork SESSION whole into a new session, which its backend displays.
Interactively, or when SESSION is nil, fork from where the user is: the
prompt action `fork' of the buffer `drover-prompt-target' finds, which
forks the conversation up to point, else in a list the whole session
at point."
  (interactive)
  (if session
      (drover-backend-call session :fork)
    (drover--prompt-or-backend 'fork)))

(defun drover-fork-shown (session)
  "Fork SESSION whole into a new session in no window, then open the copy.
The fork goes through the backend's :fork-hidden, and the copy opens as
`drover-open' opens a session once it exists.  For the :fork of a
backend forking only in no window, as another host's proxy, whose
owner forks the session and sends the copy's record."
  (let ((title (drover-session-display-title session)))
    (drover-backend-call session :fork-hidden
                         (lambda (fork)
                           (drover-with-reporting "fork"
                             (drover-open fork)))
                         (lambda (message)
                           (drover-with-reporting "fork"
                             (drover-warn "Could not fork %s: %s" title message))))))

(defun drover-fork-refusal (session)
  "Return why SESSION cannot be forked in no window, or nil when it can.
A line naming its harness: its backend has no :fork-hidden, or does not
fork that session, as an agent that cannot; a session of another host is
forked by its host, when its drover forks sessions for other hosts."
  (let ((harness (drover-harness-name (drover-session-harness session))))
    (cond
     ((drover-supports-p session :fork-hidden) nil)
     ((drover-session-host session)
      (format "its harness, %s, runs on %s: %s"
              harness (drover-host-label (drover-session-host session))
              (or (drover-unsupported-reason session :fork-hidden)
                  "it forks no session for another host")))
     ((not (functionp (drover-backend-property session :fork-hidden)))
      (format "its harness, %s, forks no session" harness))
     (t (format "its harness, %s, cannot fork this session: its agent does not fork, or its conversation is not known yet"
                harness)))))

(defun drover-compact (&optional session)
  "Compact the conversation of SESSION.
Interactively, or when SESSION is nil, compact from where the user is:
through the prompt action `compact' of the buffer `drover-prompt-target'
finds, else in a list the session at point."
  (interactive)
  (if session
      (drover-backend-call session :compact)
    (drover--prompt-or-backend 'compact)))

;;;; Cloning to another host

(defvar drover-clone-function nil
  "Function cloning the conversation of a session to another host, or nil.
It takes a SESSION and CHECK: with CHECK non-nil, it returns non-nil
when SESSION may be cloned to some host now, otherwise it clones it,
asking where.  The remote layer (`drover-remote') sets it.")

(defun drover-clone-p (session)
  "Return non-nil when the conversation of SESSION may be cloned to another host."
  (and drover-clone-function
       (drover-with-reporting "clone"
         (funcall drover-clone-function session t))))

(defvar drover-recorded-functions nil
  "Abnormal hook run with an ENGINE and a FILE drover placed where it records.
As a clone from another host arrives: the backends listing what ENGINE
recorded look at FILE at once, rather than at their next look.")

(defun drover-clone (session)
  "Clone the conversation of SESSION to another host, to go on there.
The clone is a conversation of that host, which owns it, carrying the
conversation's history; the original stays as it is.  Interactively,
SESSION is the session at point; the host and the directory there are
asked for.  Needs `drover-remote-mode'."
  (interactive (list (drover-session-at-point)))
  (unless drover-clone-function
    (user-error "Cloning to another host needs `drover-remote-mode'"))
  (funcall drover-clone-function session nil))

(defconst drover--recorded-cwd-limit 1048576
  "Bytes at the start of a file of records `drover-recorded-cwd' reads.")

(defun drover-recorded-cwd (file)
  "Return how the records of FILE spell their working directory, or nil.
The text of the first \"cwd\" member's JSON string, escapes as written,
among the first `drover--recorded-cwd-limit' bytes of FILE, as the
records of Claude Code's transcripts and Codex's rollouts carry it."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil 0 drover--recorded-cwd-limit)
    (goto-char (point-min))
    (when (re-search-forward "\"cwd\":\"\\(\\(?:[^\"\\\\\n]\\|\\\\.\\)\\{1,4096\\}\\)\"" nil t)
      (decode-coding-string (match-string 1) 'utf-8))))

(defun drover-lines-size (file)
  "Return the size of FILE, of lines, up to its last line's end.
A line being written as FILE is read is left out, so that a copy of
those bytes holds whole records."
  (let ((size (file-attribute-size (file-attributes file))))
    (if (or (null size) (zerop size))
        0
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (let ((start (max 0 (- size 1048576))))
          (insert-file-contents-literally file nil start size)
          (goto-char (point-max))
          (if (search-backward "\n" nil t)
              (+ start (point))
            ;; A line longer than what was read: the file whole, as written.
            size))))))

;;;; Resuming conversations

(declare-function drover-engine-label "drover-model" (engine))

;; A backend listing conversations as their engine records them shows
;; none itself: opening one resumes it in a front end able to, which
;; registers how (`drover-register-resumer').  Org links and scheduled
;; prompts resume conversations the same way, in a front end chosen.

(defvar drover--resumers nil
  "Front ends resuming conversations, an alist ((ENGINE . FRONT-END) . FUNCTION).
In the order they registered.")

(defvar drover--resumer-properties nil
  "Properties of the resumers, an alist ((ENGINE . FRONT-END) . PLIST).")

(defcustom drover-resume-front-ends nil
  "The front ends conversations of each engine resume in, by preference.
An alist (ENGINE . FRONT-ENDS): ENGINE a symbol such as `claude-code',
FRONT-ENDS a list of front ends such as `claude-code-ide' and
`agent-shell', the first one loaded resuming.  Without an entry, a
conversation resumes in the front end it ran in, when its engine tells
it and that front end is loaded, else in the one loaded first."
  :type '(alist :key-type (symbol :tag "Engine")
                :value-type (repeat (symbol :tag "Front end")))
  :group 'drover)

(defun drover-register-resumer (engine front-end function &rest properties)
  "Let FRONT-END resume the conversations of ENGINE with FUNCTION.
FRONT-END is the name of the backend showing what it resumes.  FUNCTION
takes the engine's identifier of a conversation and the directory it
ran in, starts a session of FRONT-END continuing it, displays it in the
selected window and returns its buffer.  PROPERTIES is a plist of:

 :by-id   Non-nil when FUNCTION finds the conversation by its
          identifier alone: it may be given nil for the directory.
 :async   Non-nil when the buffer comes later: FUNCTION then takes
          THEN and ELSE after the directory, calls THEN with the buffer
          once the session is loaded, or ELSE with a message, at most
          one of them once, and reports a failure itself when ELSE is
          nil.  What it returns is not its buffer.

Registering again replaces FUNCTION and its properties and keeps its
place."
  (let ((key (cons engine front-end)))
    (setf (alist-get key drover--resumers nil nil #'equal) function)
    (setf (alist-get key drover--resumer-properties nil nil #'equal) properties)))

(defun drover-unregister-resumer (engine front-end)
  "Forget how FRONT-END resumes the conversations of ENGINE."
  (let ((key (cons engine front-end)))
    (setq drover--resumers (seq-remove (lambda (entry) (equal (car entry) key)) drover--resumers)
          drover--resumer-properties (seq-remove (lambda (entry) (equal (car entry) key))
                                                 drover--resumer-properties))))

(defun drover-resumer-property (engine front-end property)
  "Return PROPERTY of the resumer of FRONT-END for ENGINE, or nil.
See `drover-register-resumer' for the properties."
  (plist-get (alist-get (cons engine front-end) drover--resumer-properties nil nil #'equal)
             property))

(defun drover-resumer-front-ends (engine)
  "Return the front ends resuming conversations of ENGINE, as registered.
In the order they registered."
  (delq nil (mapcar (lambda (entry) (and (eq (caar entry) engine) (cdar entry)))
                    (reverse drover--resumers))))

(defun drover-resumer (engine &optional front-end)
  "Return (FRONT-END . FUNCTION) resuming conversations of ENGINE, or nil.
It is the first registered of the front ends `drover-resume-front-ends'
names for ENGINE, then FRONT-END, the one the conversation ran in, if
known, then those registered, in the order they registered."
  (let ((registered (seq-filter (lambda (entry) (eq (caar entry) engine))
                                (reverse drover--resumers))))
    (seq-some (lambda (candidate)
                (when-let* ((entry (assoc (cons engine candidate) registered)))
                  (cons candidate (cdr entry))))
              (append (alist-get engine drover-resume-front-ends)
                      (and front-end (list front-end))
                      (mapcar #'cdar registered)))))

(defun drover--call-resumer (engine front-end function id directory then else)
  "Resume conversation ID of ENGINE in DIRECTORY through FUNCTION, FRONT-END's.
Return what FUNCTION returns.  THEN, when non-nil, gets the buffer once
there is one, ELSE a message otherwise, at most one of them once; an
asynchronous resumer gets them, a synchronous one has THEN called with
the buffer it returned."
  (if (drover-resumer-property engine front-end :async)
      (funcall function id directory then else)
    (let ((buffer (funcall function id directory)))
      (cond ((buffer-live-p buffer) (when then (funcall then buffer)))
            (else (funcall else (format "%s did not open the conversation"
                                        (drover-backend-label front-end)))))
      buffer)))

(defun drover--engine-name (engine)
  "Return the display name of ENGINE, its label once its engine is loaded."
  (or (and (fboundp 'drover-engine-label) (drover-engine-label engine)) engine))

(defvar drover--front-end-backends
  '((claude-code-ide drover-claude-code-ide claude-code)
    (agent-shell drover-agent-shell claude-code codex))
  "Optional front ends resuming conversations, as (FRONT-END FILE . ENGINES).
FILE is drover's backend of FRONT-END: loading it loads FRONT-END and
registers how it resumes the conversations of ENGINES.  Drover lists
the conversations of those engines without them (see
`drover-transcript-engines'), and loads one to resume a conversation.")

(defun drover--load-front-end (front-end engine)
  "Load FRONT-END, through drover's backend, to resume ENGINE's conversations.
Only a front end of `drover--front-end-backends' resuming ENGINE, not
loaded yet and installed, is loaded; one failing to load is reported.
Return non-nil when its backend loaded."
  (when-let* ((entry (assq front-end drover--front-end-backends))
              ((memq engine (cddr entry)))
              ((not (featurep (cadr entry))))
              ((locate-library (symbol-name front-end))))
    (condition-case err
        (progn (require (cadr entry)) t)
      (error (drover-warn "Could not load %s: %s" front-end (drover-error-message err))
             nil))))

(defun drover-load-resumer (engine &optional front-end)
  "Return (FRONT-END . FUNCTION) resuming ENGINE's conversations, loading one.
As `drover-resumer' with FRONT-END, the one the conversation ran in, if
known; when no front end loaded resumes them, the first installed of
the front ends `drover-resume-front-ends' names for ENGINE, FRONT-END
and those of `drover--front-end-backends' is loaded first.  Nil when
none resumes them."
  (or (drover-resumer engine front-end)
      (seq-some (lambda (candidate)
                  (and (drover--load-front-end candidate engine)
                       (drover-resumer engine front-end)))
                (delete-dups (append (alist-get engine drover-resume-front-ends)
                                     (and front-end (list front-end))
                                     (mapcar #'car drover--front-end-backends))))))

(defun drover--no-resumer-message (engine)
  "Return the line telling that no front end installed resumes ENGINE.
It names those of `drover--front-end-backends' that would."
  (let ((front-ends (seq-keep (lambda (entry) (and (memq engine (cddr entry)) (car entry)))
                              drover--front-end-backends)))
    (format "No front end installed resumes %s conversations%s"
            (drover--engine-name engine)
            (if front-ends
                (format ": install %s" (mapconcat #'symbol-name front-ends " or "))
              ""))))

(defun drover-resume (engine id directory &optional front-end)
  "Resume conversation ID of ENGINE, run in DIRECTORY, and return its buffer.
FRONT-END is the front end it ran in, when known; the one resuming it
is chosen by `drover-resumer', a front end installed but not loaded
loaded first when none loaded can (see `drover-load-resumer').  Signal
a `user-error' when none can resume it.  A front end showing it later,
as one asking a service does, returns nil."
  (pcase-let ((`(,chosen . ,function)
               (or (drover-load-resumer engine front-end)
                   (user-error "%s" (drover--no-resumer-message engine)))))
    (drover--call-resumer engine chosen function id directory nil nil)))

(defun drover-resume-with (front-end engine id directory &optional then else)
  "Resume conversation ID of ENGINE, run in DIRECTORY, in FRONT-END.
Return its buffer, or nil when FRONT-END shows it later.  THEN, when
non-nil, gets the buffer once there is one, ELSE a message when the
conversation did not open; at most one of them is called, once,
possibly before this returns.  DIRECTORY may be nil when FRONT-END
finds conversations by their identifier (see `drover-register-resumer').
Signal a `user-error' when FRONT-END does not resume ENGINE's
conversations.  FRONT-END, one of `drover--front-end-backends',
installed but not loaded, is loaded first."
  (unless (alist-get (cons engine front-end) drover--resumers nil nil #'equal)
    (drover--load-front-end front-end engine))
  (let ((function (or (alist-get (cons engine front-end) drover--resumers nil nil #'equal)
                      (user-error "%s does not resume %s conversations"
                                  (drover-backend-label front-end) (drover--engine-name engine)))))
    (unless (or directory (drover-resumer-property engine front-end :by-id))
      (user-error "%s needs the directory of the conversation to resume it"
                  (drover-backend-label front-end)))
    (drover--call-resumer engine front-end function id directory then else)))

(provide 'drover-core)
;;; drover-core.el ends here
