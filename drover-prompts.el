;;; drover-prompts.el --- The prompts the user sent, from what engines record  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: tools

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

;; The prompts the user sent to agents over a period, of every engine
;; and host, for a review of how the user works with them: what the
;; user asks again and again, and corrects.  Each host reads its own
;; engines, as for usage, and sends its prompts to its peers as they
;; ask (`drover-remote'):
;;
;; - OpenCode keeps each message of the user in its service's database
;;   (`drover-opencode-database'), read only, by time of creation;
;; - Claude Code's transcripts and Codex's rollouts are read backward
;;   from their ends, as `drover-conversation' reads them, until a
;;   record older than the period, only the lines that may hold a
;;   prompt parsed: a look at a line's text leaves out the others, the
;;   tools' results and the agent's replies, most of a file's bytes.
;;
;; Each reads in slices from timers, `drover-slice-delay' apart, so
;; that Emacs reads its connections meanwhile: a month of prompts takes
;; half a minute on a host of many conversations.
;;
;; Only the user's prompts count: not those of subagents, nor what the
;; engines add as the user, nor the conversations a program ran
;; (\"claude -p\", \"codex exec\").  Those the engines record as the
;; user's that others sent are left out, and counted by reason
;; (`drover-prompts-left-out-reasons'): an automation's, as OpenCode's
;; metadata names it; drover's queue's, as its ledger and the queue
;; tell its deliveries (`drover-schedule-deliveries'), found in their
;; conversations as the routines find a run's turn; other agents' sent
;; through drover's tools, which name their sender first; drover's own,
;; such as the prompt waking a stalled session; and those the
;; configuration leaves out (`drover-prompts-ignore-regexps',
;; `drover-prompts-ignore-directories').  Every text is bounded
;; as it is read.  `drover-prompts-gather' asks every host; agents ask
;; through `drover-anvil''s tool drover-prompts.  This file loads with
;; drover's core alone, as a host answering does.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)
(require 'drover-links)
(require 'drover-transcript)
(require 'drover-conversation)
(require 'drover-claude-code)
(require 'drover-codex)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 45))
  (load "drover-core" nil t))

(defvar drover-opencode-database)
(declare-function drover-remote-hosts "drover-remote" ())
(declare-function drover-remote-ask-prompts "drover-remote" (name request callback seconds))

;;;; Options

(defcustom drover-prompts-engines '(opencode claude-code codex)
  "The engines whose prompts are read, among `opencode', `claude-code' and `codex'."
  :type '(set (const opencode) (const claude-code) (const codex))
  :group 'drover)

(defcustom drover-prompts-ignore-regexps nil
  "Regexps matching the prompts left out, such as those an automation sends.
A prompt matching one of them, its text trimmed, is not read, such as
\"\\\\`Automated notice: \"."
  :type '(repeat regexp)
  :group 'drover)

(defcustom drover-prompts-ignore-directories nil
  "Directories whose sessions' prompts are left out, those below them too.
As this host spells them, such as \"~/work/automation/\"."
  :type '(repeat directory)
  :group 'drover)

(defcustom drover-prompts-text-limit 4000
  "Characters at most of a prompt read; a longer one is cut, its length told."
  :type 'natnum
  :group 'drover)

(defcustom drover-prompts-limit 5000
  "Prompts at most a host reads for one period; past it, the oldest are left out."
  :type 'natnum
  :group 'drover)

(defcustom drover-prompts-days-limit 31
  "Days at most a period of prompts spans."
  :type 'natnum
  :group 'drover)

(defcustom drover-prompts-timeout 240
  "Seconds `drover-prompts-gather' waits for a host at most."
  :type 'natnum
  :group 'drover)

(defconst drover-prompts-opencode-page 500
  "Messages of OpenCode read in one query.")

(defconst drover-prompts-file-page 100
  "Prompts of a transcript or rollout read in one page.")

(defconst drover-prompts-remote-bytes (* 2 1024 1024)
  "Bytes at most of the prompts a host sends a peer, encoded.")

(defconst drover-prompts--injected-regexp
  (concat "\\`[ \t\n]*\\(?:<[a-z_-]+\\|# AGENTS\\.md instructions\\|Base directory for this skill"
          "\\|This session is being continued\\|Your response above was stopped"
          "\\|Another Claude session sent a message:\\)")
  "Regexp matching the start of a text engines add as the user's.
Context such as a <system-reminder>, a skill's body, the summary a
compaction left, or a message another session of an agent team sent:
no prompt of the user's.  For Claude Code's records that tell who
wrote them, their fields decide (see `drover-prompts--claude-added-p').")

(defconst drover-prompts--pasted-regexp "</?pasted_content\\(?: [^>\n]*\\)?>\n?"
  "Regexp matching the tags Claude Code wraps around text pasted into its prompt.")

(defconst drover-prompts-left-out-reasons
  '((automation . "an automation of an agent service, such as OpenCode's, sent it")
    (queue . "drover's queue sent it: a run of a recurring prompt or a watch, a prompt an agent scheduled, or a goal's")
    (agent . "another agent sent it through drover's tools")
    (drover . "drover sent it of its own accord")
    (configured . "the configuration leaves it out"))
  "Why a prompt an engine records as the user's is left out, by reason.")

;;;; Matching a prompt sent with its record

;; A prompt drover sent a session, as its queue does, is recorded by
;; the session's engine as the user's, at about the time it went, with
;; its text: the same prompt.

(defconst drover-prompts-match-before 120
  "Seconds a prompt's record may come before the time it was told it went.")

(defconst drover-prompts-match-after 900
  "Seconds a prompt's record may come after the time it was told it went.
The time a scheduled prompt went is when its front end took it, or when
its conversation tells it got it.")

(defun drover-prompts--flat (text)
  "Return TEXT, a prompt, its blanks collapsed, without the tags of pastes."
  (string-trim
   (replace-regexp-in-string
    "[ \t\n\r]+" " "
    (replace-regexp-in-string "</?pasted_content\\(?: [^>\n]*\\)?>" "" text))))

(defun drover-prompts-normal (text)
  "Return the opening of TEXT, a prompt, its blanks collapsed, or nil."
  (when (stringp text)
    (let ((text (drover-prompts--flat text)))
      (unless (string-empty-p text)
        (string-limit text 80)))))

(defun drover-prompts-same-p (wanted text)
  "Return non-nil when TEXT, a prompt recorded, is the prompt WANTED.
They open alike: a prompt may come cut, or followed by what an event
told.  Of a short one, the whole."
  (let ((a (drover-prompts-normal wanted))
        (b (drover-prompts-normal text)))
    (and a b
         (let ((length (min (length a) (length b))))
           (if (< length 20)
               (string= a b)
             (string= (substring a 0 length) (substring b 0 length)))))))

(defun drover-prompts-match (wanted text)
  "Return how TEXT, a prompt recorded, is the whole prompt WANTED, or nil.
`same' when it is all of it, or WANTED followed by the notices that rode
with it, after a blank line (see `drover-notice-text').  `alike' when
only their openings are the same (see `drover-prompts-same-p'): agents
and events begin their prompts alike, so it may be another."
  (let ((a (drover-prompts--flat wanted))
        (b (drover-prompts--flat text)))
    (cond ((string= a b) 'same)
          ((and (string-prefix-p a b)
                (string-prefix-p (concat (string-trim wanted) "\n\n")
                                 (string-trim-left (replace-regexp-in-string drover-prompts--pasted-regexp "" text t t))))
           'same)
          ((drover-prompts-same-p wanted text) 'alike))))

;;;; Prompts

;; A prompt is a plist: :engine, a symbol; :id, the engine's identifier
;; of its conversation; :time, a float time; :text, bounded, and :cut,
;; its whole length when cut; :directory and :title of its conversation,
;; when known; :host, the name of the host it is of, nil for this one;
;; while read, :left, why it is left out, among
;; `drover-prompts-left-out-reasons', or nil.

(defun drover-prompts--bound (text)
  "Return TEXT, a prompt's, trimmed and bounded, as (TEXT . LENGTH), or nil.
LENGTH is its whole length when cut, else nil."
  (when (stringp text)
    (let ((text (string-trim (substring-no-properties text))))
      (unless (string-empty-p text)
        (if (length> text drover-prompts-text-limit)
            (cons (concat (substring text 0 drover-prompts-text-limit) "…") (length text))
          (cons text nil))))))

(defvar drover-prompts--truenames (make-hash-table :test #'equal)
  "The true names of the directories looked at, by name as given.
Made anew as each reading starts, so that each directory is resolved
once a reading.")

(defun drover-prompts--names (directory)
  "Return the names of DIRECTORY, as given and as its true name, as directories.
An engine may record a directory by its true name, past a symbolic
link, or as it was given."
  (let* ((given (file-name-as-directory (expand-file-name directory)))
         (true (with-memoization (gethash given drover-prompts--truenames)
                 (file-name-as-directory (file-truename given)))))
    (if (equal given true) (list given) (list given true))))

(defun drover-prompts--under-p (directory roots)
  "Return non-nil when DIRECTORY is one of ROOTS or below one.
Names compare as this host compares them, ignoring case on Windows,
by the names as given and by their true names."
  (and (stringp directory)
       (let ((names (drover-prompts--names directory))
             (ignore-case (memq system-type '(windows-nt ms-dos cygwin))))
         (seq-some (lambda (root)
                     (and (stringp root)
                          (seq-some (lambda (prefix)
                                      (seq-some (lambda (name) (string-prefix-p prefix name ignore-case)) names))
                                    (drover-prompts--names root))))
                   roots))))

(defconst drover-prompts--agent-regexp
  "\\`From agent session \\(?:\\[\\[[^]\n]+\\]\\(?:\\[[^]\n]*\\]\\)?\\]\\|\"[^\"\n]*\"\\), not the user:"
  "The line beginning a prompt an agent sent through drover's tools.
See `drover-anvil--signature'.")

(defconst drover-prompts--own
  '(drover-subagent-notice-prompt-p drover-wrap-up-prompt-p drover-stall-prompt-p)
  "Predicates of the prompts drover sends of its own accord, left out.
A predicate whose file is not loaded is skipped.")

(defun drover-prompts--left-reason (text directory)
  "Return why the prompt TEXT, of a session in DIRECTORY, is left out, or nil.
A prompt another agent sent, which names its sender first, is, `agent';
one drover sent of its own accord (see `drover-prompts--own'),
`drover'; one the configuration leaves out, `configured'."
  (cond ((string-match-p drover-prompts--agent-regexp text) 'agent)
        ((seq-some (lambda (own) (and (fboundp own) (funcall own text))) drover-prompts--own) 'drover)
        ((or (drover-prompts--under-p directory drover-prompts-ignore-directories)
             (seq-some (lambda (regexp) (and (stringp regexp) (string-match-p regexp text)))
                       drover-prompts-ignore-regexps))
         'configured)))

(defun drover-prompts--make (engine id time text cut directory title &optional left)
  "Return the prompt TEXT of ENGINE's conversation ID at TIME.
CUT is TEXT's whole length when cut; DIRECTORY and TITLE are its
conversation's, or nil.  A prompt left out tells why, as :left: LEFT,
else what `drover-prompts--left-reason' tells."
  (list :engine engine :id id :time time :text text :cut cut
        :directory (and (stringp directory) (not (string-empty-p directory))
                        (drover-bound-line directory 1024))
        :title (drover-bound-line title 300)
        :left (or left (drover-prompts--left-reason text directory))))

(defun drover-prompts--queued-p (delivery)
  "Return non-nil when DELIVERY, a prompt the queue sent, is not the user's.
A run of a recurring prompt or a watch, a prompt an agent scheduled,
and a goal's, are not; a prompt the user scheduled, or typed while its
session was busy, or sent from another host, is the user's."
  (let ((origin (plist-get delivery :origin))
        (by (plist-get delivery :by)))
    (or (equal (plist-get delivery :kind) "copy")
        (and (stringp origin) (string-prefix-p "goal " origin))
        (and (null origin) (stringp by) (string-prefix-p "agent" by)))))

(defun drover-prompts--deliveries (since until)
  "Return what drover's queue sent from SINCE to UNTIL that is not the user's.
As (ENGINE ID TIME TEXT), the conversation's engine and identifier,
when the prompt went and its text.  Those of the moments around the
period too, whose records may fall in it.  Nil where drover's queue
cannot be read."
  (when (and (require 'drover-schedule nil t) (fboundp 'drover-schedule-deliveries))
    (let ((prefix (concat drover-links-type ":")))
      (seq-keep (lambda (delivery)
                  (when-let* (((drover-prompts--queued-p delivery))
                              (link (plist-get delivery :link))
                              ((string-prefix-p prefix link))
                              (conversation (drover-links-parse (substring link (length prefix))))
                              ((null (plist-get conversation :host))))
                    (list (plist-get conversation :engine) (plist-get conversation :id)
                          (plist-get delivery :time) (plist-get delivery :prompt))))
                (drover-schedule-deliveries (- since drover-prompts-match-after)
                                            (+ until drover-prompts-match-before))))))

(defun drover-prompts--match-deliveries (prompts deliveries)
  "Mark the PROMPTS DELIVERIES sent as left out, by the queue.
PROMPTS are plists, oldest first; DELIVERIES as
`drover-prompts--deliveries' gives them.  Each delivery is the first
prompt not left out of its conversation recorded in its window with
its text: one typed with the same text at another time stays."
  (dolist (delivery deliveries)
    (pcase-let ((`(,engine ,id ,time ,text) delivery))
      (when-let* ((prompt (seq-find (lambda (prompt)
                                      (and (null (plist-get prompt :left))
                                           (eq (plist-get prompt :engine) engine)
                                           (equal (plist-get prompt :id) id)
                                           (<= (- time drover-prompts-match-before) (plist-get prompt :time)
                                               (+ time drover-prompts-match-after))
                                           (drover-prompts-same-p text (plist-get prompt :text))))
                                    prompts)))
        (plist-put prompt :left 'queue)))))

(defun drover-prompts--finish (prompts &optional deliveries)
  "Return PROMPTS, without those read twice, oldest first, within the limit.
A plist of :prompts, those kept; :cut, how many of the oldest were left
out past the limit; :left, an alist (REASON . COUNT) of those left out
for a reason of `drover-prompts-left-out-reasons', DELIVERIES, as
`drover-prompts--deliveries' gives them, telling those drover's queue
sent.  A conversation forked or resumed into another file copies its
history: a prompt of an engine at one time with one text is the same
prompt."
  (let ((seen (make-hash-table :test #'equal))
        (unique nil))
    (dolist (prompt prompts)
      (let ((key (list (plist-get prompt :engine) (round (* 1000 (plist-get prompt :time)))
                       (plist-get prompt :text))))
        (unless (gethash key seen)
          (puthash key t seen)
          (push prompt unique))))
    (setq unique (sort unique :key (lambda (prompt) (plist-get prompt :time)) :in-place t))
    (drover-prompts--match-deliveries unique deliveries)
    (let* ((kept (seq-remove (lambda (prompt) (plist-get prompt :left)) unique))
           (cut (max 0 (- (length kept) drover-prompts-limit))))
      (list :prompts (mapcar (lambda (prompt) (plist-put prompt :left nil)) (nthcdr cut kept))
            :cut cut
            :left (seq-keep (lambda (entry)
                              (let ((count (seq-count (lambda (prompt) (eq (plist-get prompt :left) (car entry)))
                                                      unique)))
                                (and (> count 0) (cons (car entry) count))))
                            drover-prompts-left-out-reasons)))))

;;;; OpenCode

(defun drover-prompts--opencode-database ()
  "Return OpenCode's database, when it can be read here, else nil."
  (and (boundp 'drover-opencode-database)
       (stringp drover-opencode-database)
       (file-readable-p drover-opencode-database)
       drover-opencode-database))

(defun drover-prompts--opencode-query (db from until)
  "Return a page of the user's messages of DB after FROM, before UNTIL.
FROM is (MILLISECONDS . ID), UNTIL in milliseconds.  Each row is (ID
SESSION CREATED TEXT LENGTH DIRECTORY TITLE PARENT AUTOMATION), TEXT
cut past `drover-prompts-text-limit', AUTOMATION the automation that
sent the message, as its metadata names it, or nil."
  (sqlite-select
   db
   (format (concat "SELECT m.id, m.session_id, m.time_created, "
                   "substr(json_extract(m.data, '$.text'), 1, %d), length(json_extract(m.data, '$.text')), "
                   "s.directory, s.title, s.parent_id, json_extract(m.data, '$.metadata.automation.id') "
                   "FROM session_message m LEFT JOIN session_v2 s ON s.id = m.session_id "
                   "WHERE m.type = 'user' AND (m.time_created > ?1 OR (m.time_created = ?1 AND m.id > ?2)) "
                   "AND m.time_created < ?3 ORDER BY m.time_created, m.id LIMIT %d")
           (1+ drover-prompts-text-limit) drover-prompts-opencode-page)
   (list (car from) (cdr from) until)))

(defun drover-prompts--opencode-row (row)
  "Return the prompt of ROW, a message of the user read, or nil.
Messages of subagents are none; one an automation sent is left out."
  (pcase-let ((`(,_id ,session ,created ,text ,length ,directory ,title ,parent ,automation) row))
    (when-let* (((stringp session))
                ((numberp created))
                ((not (and (stringp parent) (not (string-empty-p parent)))))
                (bounded (drover-prompts--bound text)))
      (drover-prompts--make 'opencode session (/ created 1000.0) (car bounded)
                            (and (or (cdr bounded) (and (numberp length) (> length drover-prompts-text-limit)))
                                 (if (numberp length) length (cdr bounded)))
                            directory title (and automation 'automation)))))

(defun drover-prompts--opencode (since until add done)
  "Read OpenCode's prompts between SINCE and UNTIL, in slices from timers.
ADD is called with each prompt, then DONE with nil or why they could
not be read.  Return a function stopping the reading."
  (let ((file (drover-prompts--opencode-database))
        (from (cons (floor (* 1000 since)) ""))
        (until (floor (* 1000 until)))
        (stopped nil))
    (cl-labels
        ((step ()
           (unless stopped
             (let ((rows nil)
                   (failure nil))
               (condition-case err
                   (let ((db (sqlite-open file t)))
                     (unwind-protect
                         (setq rows (drover-prompts--opencode-query db from until))
                       (sqlite-close db)))
                 (error (setq failure (drover-error-message err))))
               (dolist (row rows)
                 (setq from (cons (nth 2 row) (nth 0 row)))
                 (when-let* ((prompt (drover-prompts--opencode-row row)))
                   (funcall add prompt)))
               (cond
                (failure (setq stopped t) (funcall done failure))
                ((length< rows drover-prompts-opencode-page) (setq stopped t) (funcall done nil))
                (t (run-at-time drover-slice-delay nil
                                (lambda () (drover-with-reporting "prompts of OpenCode" (step))))))))))
      (cond
       ((not (and (fboundp 'sqlite-available-p) (sqlite-available-p)))
        (funcall done "this Emacs has no SQLite"))
       ((not file) (funcall done nil))
       (t (step)))
      (lambda () (setq stopped t)))))

;;;; Claude Code and Codex

(defun drover-prompts--claude-prompt (record since until)
  "Return what Claude Code's RECORD tells of the prompts from SINCE to UNTIL.
A list of entries: one of kind \"user\" for a prompt of the period,
with its text :x and time :t, its cut length :c and directory :d; one
of kind \"old\" for a record older than the period, after which nothing
of the period comes; or nil."
  (when-let* ((time (drover-transcript-time (alist-get 'timestamp record))))
    (cond
     ((< time since) (list (list :y "old")))
     ((>= time until) nil)
     ((alist-get 'isSidechain record) nil)
     ((member (alist-get 'entrypoint record) '("sdk-cli" "sdk-py")) nil)
     (t
      (when-let* ((typed (drover-claude-code--prompt-p record))
                  ;; Text pasted is the user's: what it opens with tells.
                  (text (replace-regexp-in-string drover-prompts--pasted-regexp "" typed t t))
                  ((not (drover-prompts--claude-added-p record text)))
                  (bounded (drover-prompts--bound text)))
        (list (list :y "user" :x (car bounded) :c (cdr bounded) :t time
                    :d (alist-get 'cwd record))))))))

(defun drover-prompts--claude-added-p (record text)
  "Return non-nil when Claude Code added RECORD, of TEXT, as the user's.
By its fields, when it has them: a turn the host made up (turnOrigin
host_synthetic), one of the system (promptSource system), or one of
another origin than the user's, such as a task's notification or a
peer's message (origin's kind); a record whose origin is the user's
is the user's, whatever its text begins with, such as text pasted.
Otherwise by the opening of TEXT (`drover-prompts--injected-regexp'):
the messages of an agent team's teammates come without these fields."
  (let ((origin (alist-get 'origin record)))
    (cond
     ((equal (alist-get 'turnOrigin record) "host_synthetic") t)
     ((equal (alist-get 'promptSource record) "system") t)
     ((and (consp origin) (stringp (alist-get 'kind origin)))
      (not (equal (alist-get 'kind origin) "human")))
     (t (string-match-p drover-prompts--injected-regexp text)))))

(defun drover-prompts--codex-prompt (record since until)
  "Return what Codex's RECORD tells of the prompts from SINCE to UNTIL.
As `drover-prompts--claude-prompt'."
  (when-let* ((time (drover-transcript-time (alist-get 'timestamp record))))
    (cond
     ((< time since) (list (list :y "old")))
     ((>= time until) nil)
     (t
      (let ((payload (alist-get 'payload record)))
        (when-let* (((equal (alist-get 'type record) "event_msg"))
                    ((drover-json-object-p payload))
                    ((equal (alist-get 'type payload) "user_message"))
                    (text (alist-get 'message payload))
                    ((stringp text))
                    ((not (string-match-p drover-prompts--injected-regexp text)))
                    (bounded (drover-prompts--bound text)))
          (list (list :y "user" :x (car bounded) :c (cdr bounded) :t time))))))))

(defvar drover-prompts--skip-lines t
  "Non-nil leaves out unparsed the lines of transcripts that hold no prompt.
See `drover-prompts--claude-candidate-p'; nil parses every line, as to
compare.")

;; JSON escapes every quote within a string: an unescaped "key": is a
;; key.  Before the first brace or bracket past the line's own, it is
;; one of the record's: a line where something else comes first is
;; parsed.
(defconst drover-prompts--claude-not-prompt-regexp
  (concat "\\`{[^][{}]*"
          "\\(?:\"is\\(?:Meta\\|Sidechain\\)\":[ \t]*true"
          "\\|\"message\":[ \t]*{\"role\":[ \t]*\"user\",[ \t]*\"content\":[ \t]*"
          "\\[{\"tool_use_id\":[ \t]*\"[^\"\\\\]*\",[ \t]*\"type\":[ \t]*\"tool_result\"\\)")
  "Regexp matching a line of Claude Code that holds no prompt of the user, surely.
A note Claude Code adds as the user, a subagent's record, or a tool's
result: its record's message begins with one.")

(defun drover-prompts--claude-candidate-p (bytes)
  "Return non-nil when the line BYTES of a transcript may hold a prompt.
Of the user's, as `drover-prompts--claude-prompt' reads it: a record of
type user, but for those that surely hold none, as
`drover-prompts--claude-not-prompt-regexp' tells.  Doubt parses."
  (let ((case-fold-search nil))
    (and (string-match-p "\"type\":[ \t]*\"user\"" bytes)
         (not (string-match-p drover-prompts--claude-not-prompt-regexp bytes)))))

(defun drover-prompts--codex-candidate-p (bytes)
  "Return non-nil when the line BYTES of a rollout may hold a prompt.
Only an event of type user_message does (see
`drover-prompts--codex-prompt')."
  (let ((case-fold-search nil))
    (string-match-p "\"user_message\"" bytes)))

(defun drover-prompts--codex-head (file)
  "Return what the first record of the rollout FILE tells, as (DIRECTORY . LISTED).
LISTED is nil for a conversation the user did not have: a subagent's,
one `codex exec' or an MCP client ran."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents file nil 0 65536))
    (goto-char (point-min))
    (let* ((end (line-end-position))
           (sniff (lambda (key) (save-excursion (goto-char (point-min)) (drover-transcript-sniff key nil end))))
           (source (funcall sniff "source")))
      (cons (funcall sniff "cwd")
            (not (or (member source '("exec" "mcp"))
                     (funcall sniff "parent_thread_id")
                     (save-excursion
                       (goto-char (point-min))
                       (re-search-forward "\"source\":[ \t]*{" end t))))))))

(defun drover-prompts--recent-files (roots since)
  "Return the files of ROOTS changed since SINCE, the newest first.
Each root is (DIRECTORY DEPTH REGEXP): the files matching REGEXP DEPTH
levels below DIRECTORY."
  (let ((files nil))
    (pcase-dolist (`(,directory ,depth ,regexp) roots)
      (let ((directories (list directory)))
        (dotimes (_ depth)
          (setq directories
                (mapcan (lambda (parent)
                          (and (file-directory-p parent)
                               (seq-filter #'file-directory-p
                                           (directory-files parent t directory-files-no-dot-files-regexp t))))
                        directories)))
        (dolist (parent directories)
          (when (file-directory-p parent)
            (dolist (entry (directory-files-and-attributes parent t regexp t))
              (let ((attributes (cdr entry)))
                (when (and (null (file-attribute-type attributes))
                           (>= (float-time (file-attribute-modification-time attributes)) since))
                  (push (cons (car entry) (float-time (file-attribute-modification-time attributes)))
                        files))))))))
    (mapcar #'car (sort files :key #'cdr :reverse t :in-place t))))

(defun drover-prompts--conversations (since)
  "Return the conversations of Claude Code and Codex changed since SINCE.
Each is a plist: :engine, :id, :file, :directory, :reader, the
function of a record and the period telling its prompts, and :keep, the
function of a line's bytes telling whether it may hold one."
  (append
   (and (memq 'claude-code drover-prompts-engines)
        (mapcar (lambda (file)
                  (list :engine 'claude-code :id (file-name-base file) :file file
                        :reader #'drover-prompts--claude-prompt :keep #'drover-prompts--claude-candidate-p))
                (drover-prompts--recent-files
                 (list (list (drover-claude-code-projects-directory) 1 "\\.jsonl\\'"))
                 since)))
   (and (memq 'codex drover-prompts-engines)
        (seq-keep (lambda (file)
                    (let ((base (file-name-base file))
                          (head (ignore-errors (drover-prompts--codex-head file))))
                      (when (and (cdr head) (length> base 36))
                        (list :engine 'codex :id (substring base -36) :file file :directory (car head)
                              :reader #'drover-prompts--codex-prompt :keep #'drover-prompts--codex-candidate-p))))
                  (drover-prompts--recent-files
                   (let ((regexp "\\`rollout-.*\\.jsonl\\'"))
                     (list (list (expand-file-name "sessions" drover-codex-home) 3 regexp)
                           (list (expand-file-name "archived_sessions" drover-codex-home) 0 regexp)))
                   since)))))

(defun drover-prompts--conversation (conversation since until add done)
  "Read the prompts of CONVERSATION from SINCE to UNTIL, a page at a time.
Its file is read backward, from its end, only the lines its :keep
takes parsed, unless `drover-prompts--skip-lines' is nil.  CONVERSATION
is as `drover-prompts--conversations' makes it.  ADD is called with each
prompt, then DONE with nil or why they could not be read.  Return a
function stopping the reading."
  (let* ((engine (plist-get conversation :engine))
         (id (plist-get conversation :id))
         (reader (plist-get conversation :reader))
         (title (when-let* ((session (drover-find-engine-session engine id)))
                  (drover-session-title session)))
         (function (lambda (record _directory) (funcall reader record since until)))
         (stop nil)
         (stopped nil))
    (cl-labels
        ((page (before)
           (setq stop (drover-conversation-page-file
                       (plist-get conversation :file) function nil before drover-prompts-file-page
                       (lambda (result)
                         (unless stopped
                           (if-let* ((failure (plist-get result :failure)))
                               (progn (setq stopped t) (funcall done failure))
                             (let ((old nil))
                               (seq-doseq (entry (plist-get result :e))
                                 (pcase (plist-get entry :y)
                                   ("old" (setq old t))
                                   ("user"
                                    (funcall add (drover-prompts--make
                                                  engine id (plist-get entry :t) (plist-get entry :x)
                                                  (plist-get entry :c)
                                                  (or (plist-get entry :d) (plist-get conversation :directory))
                                                  title)))))
                               (if (or old (not (plist-get result :more)))
                                   (progn (setq stopped t) (funcall done nil))
                                 (page (plist-get result :from)))))))
                       (and drover-prompts--skip-lines (plist-get conversation :keep))))))
      (page nil)
      (lambda ()
        (setq stopped t)
        (when stop (funcall stop))))))

;;;; Whether a conversation got a prompt

;; A prompt drover's queue may have sent, the connection lost or the
;; machine asleep meanwhile, is looked for in what the engine recorded
;; since it began to go, whoever the record says sent it.

(defconst drover-prompts--received-margin 60
  "Seconds before a period a record must be for the reading to stop there.
Records of one moment may not come in the order of their times.")

(defconst drover-prompts--untraced-regexps
  `((claude-code . ,(rx bos (or "!" (seq "/" (or "clear" "new" "reset" "resume" "continue" "exit" "quit") word-end))))
    (codex . ,(rx bos "/")))
  "Regexps of the prompts an engine may take without recording them, by engine.
Claude Code records the commands it runs, but those leaving the
conversation, and what it gives a shell otherwise than as sent.  Codex
records what a command expands to, if that.")

(defun drover-prompts--received-entry (text time)
  "Return the entries telling that a conversation got TEXT, whole, at TIME."
  (let ((drover-prompts-text-limit most-positive-fixnum))
    (when-let* ((bounded (drover-prompts--bound text)))
      (list (list :y "user" :x (car bounded) :t time)))))

(defun drover-prompts--claude-command (record)
  "Return the command line Claude Code's RECORD tells, all its arguments, or nil.
As `drover-claude-code--command', which stops at a <."
  (when-let* ((command (drover-claude-code--command record))
              (text (drover-claude-code--texts (alist-get 'content (alist-get 'message record)))))
    (if (string-match "<command-args>\\(\\(?:.\\|\n\\)*\\)</command-args>" text)
        (concat (car (split-string command)) " " (match-string 1 text))
      command)))

(defun drover-prompts--claude-received (record since)
  "Return what Claude Code's RECORD tells its conversation got from SINCE on.
As `drover-prompts--claude-prompt': a prompt, a command, or a prompt
queued behind the running turn, which the transcript first tells in a
record of its queue, then where the turn read it."
  (let ((time (drover-transcript-time (alist-get 'timestamp record)))
        (type (alist-get 'type record)))
    (cond
     ((null time) nil)
     ;; What was attached to a turn keeps the time it was queued at.
     ((and (< time (- since drover-prompts--received-margin)) (not (equal type "attachment")))
      (list (list :y "old")))
     ((or (< time since) (alist-get 'isSidechain record)) nil)
     (t
      (drover-prompts--received-entry
       (pcase type
         ("user" (or (drover-claude-code--prompt-p record) (drover-prompts--claude-command record)))
         ("queue-operation"
          (and (equal (alist-get 'operation record) "enqueue") (alist-get 'content record)))
         ("attachment"
          (let ((attachment (alist-get 'attachment record)))
            (and (drover-json-object-p attachment)
                 (equal (alist-get 'type attachment) "queued_command")
                 (alist-get 'prompt attachment)))))
       time)))))

(defun drover-prompts--codex-received (record since)
  "Return what Codex's RECORD tells its conversation got from SINCE on.
As `drover-prompts--claude-received'."
  (let ((time (drover-transcript-time (alist-get 'timestamp record)))
        (payload (alist-get 'payload record)))
    (cond
     ((null time) nil)
     ((< time (- since drover-prompts--received-margin)) (list (list :y "old")))
     ((< time since) nil)
     ((and (equal (alist-get 'type record) "event_msg")
           (drover-json-object-p payload)
           (equal (alist-get 'type payload) "user_message"))
      (drover-prompts--received-entry (alist-get 'message payload) time)))))

(defun drover-prompts--claude-received-candidate-p (bytes)
  "Return non-nil when the line BYTES may tell what a conversation got.
As `drover-prompts--claude-received' reads it."
  (or (drover-prompts--claude-candidate-p bytes)
      (let ((case-fold-search nil))
        (string-match-p "\"\\(?:queue-operation\\|queued_command\\)\"" bytes))))

(defun drover-prompts--claude-file (id)
  "Return the transcript of Claude Code conversation ID, or nil.
The one written last, for a conversation several directories hold."
  (let ((root (drover-claude-code-projects-directory))
        (name (concat id ".jsonl"))
        (found nil))
    (dolist (bucket (and (file-directory-p root) (directory-files root t "\\`[^.]")))
      (when-let* ((file (expand-file-name name bucket))
                  (attributes (file-attributes file)))
        (push (cons file (file-attribute-modification-time attributes)) found)))
    (car (seq-reduce (lambda (last entry) (if (and last (time-less-p (cdr entry) (cdr last))) last entry))
                     found nil))))

(defun drover-prompts-received (engine query callback)
  "Tell CALLBACK whether a conversation of ENGINE got the prompt QUERY tells.
ENGINE is `claude-code' or `codex', whose records are read backward
until those older than QUERY's :since, in slices from timers.  The
prompt is found by its text (see `drover-prompts-match'); one that only
begins as another there cannot be told.  The engine's :received (see
`drover-register-engine')."
  (let* ((id (plist-get query :id))
         (text (plist-get query :text))
         (since (plist-get query :since))
         (named (and (stringp id) (string-match-p "\\`[[:alnum:]-]+\\'" id)))
         (file (and named (pcase engine
                            ('claude-code (drover-prompts--claude-file id))
                            ('codex (drover-codex-rollout-file id)))))
         (reader (pcase engine
                   ('claude-code #'drover-prompts--claude-received)
                   ('codex #'drover-prompts--codex-received)))
         (received nil)
         (alike nil))
    (cond
     ((not file) (funcall callback 'gone))
     ((null (drover-prompts-normal text)) (funcall callback 'untold "the prompt has no text to look for"))
     ;; A record's text is quoted, and a line past the limit is not read.
     ((> (* 2 (string-bytes text)) drover-conversation-parse-limit)
      (funcall callback 'untold "the prompt is too long to be found in its conversation"))
     (t
      (drover-prompts--conversation
       (list :engine engine :id id :file file
             :reader (lambda (record since _until) (funcall reader record since))
             :keep (pcase engine
                     ('claude-code #'drover-prompts--claude-received-candidate-p)
                     ('codex #'drover-prompts--codex-candidate-p)))
       since nil
       (lambda (prompt)
         (pcase (drover-prompts-match text (plist-get prompt :text))
           ('same (setq received (min (plist-get prompt :time) (or received (plist-get prompt :time)))))
           ('alike (setq alike t))))
       (lambda (failure)
         (cond (received (funcall callback 'received received))
               (failure (funcall callback nil failure))
               (alike (funcall callback 'untold "its conversation got a prompt that begins as it does, but differs"))
               ((string-match-p (alist-get engine drover-prompts--untraced-regexps) (string-trim-left text))
                (funcall callback 'untold "its conversation may not record such a command"))
               (t (funcall callback 'absent)))))))))

;;;; Reading this host's

(defun drover-prompts--check-period (since until)
  "Signal an error unless SINCE and UNTIL, float times, make a period read."
  (unless (and (numberp since) (numberp until) (< since until))
    (error "No period from %s to %s" since until))
  (when (> (- until since) (* 86400 drover-prompts-days-limit))
    (error "A period of prompts spans %d days at most" drover-prompts-days-limit)))

(defun drover-prompts-collect (since until callback)
  "Read the prompts the user sent this host's sessions from SINCE to UNTIL.
SINCE and UNTIL are float times, the period at most
`drover-prompts-days-limit' days long.  CALLBACK gets, once, a plist:
:prompts, oldest first, as described above; :cut, how many of the
oldest were left out past `drover-prompts-limit'; :left, an alist
\(REASON . COUNT) of the prompts the engines record as the user's
that were left out, by a reason of `drover-prompts-left-out-reasons';
:failures, a list of (ENGINE . MESSAGE) for the engines or
conversations that could not be read.  The files and the database are
read in slices from timers, `drover-slice-delay' apart.  Return a
function stopping the reading."
  (drover-prompts--check-period since until)
  (setq drover-prompts--truenames (make-hash-table :test #'equal))
  (let* ((deliveries (condition-case err
                         (drover-prompts--deliveries since until)
                       (error (drover-warn "Prompts drover's queue sent are not told apart: %s"
                                           (drover-error-message err))
                              nil)))
         (prompts nil)
         (failures nil)
         (stop nil)
         (stopped nil)
         (sources
          (append
           (and (memq 'opencode drover-prompts-engines)
                (list (cons 'opencode (lambda (add done) (drover-prompts--opencode since until add done)))))
           (mapcar (lambda (conversation)
                     (cons (plist-get conversation :engine)
                           (lambda (add done)
                             (drover-prompts--conversation conversation since until add done))))
                   (drover-prompts--conversations since))))
         (add (lambda (prompt) (push prompt prompts))))
    (cl-labels
        ((next ()
           (unless stopped
             (if (null sources)
                 (progn (setq stopped t)
                        (funcall callback (append (drover-prompts--finish prompts deliveries)
                                                  (list :failures (nreverse failures)))))
               (pcase-let ((`(,engine . ,source) (pop sources)))
                 (let ((ended nil))
                   (setq stop (condition-case err
                                  (funcall source add
                                           (lambda (failure)
                                             (unless ended
                                               (setq ended t)
                                               (when failure
                                                 (push (cons engine failure) failures))
                                               (run-at-time drover-slice-delay nil
                                                            (lambda () (drover-with-reporting "prompts" (next)))))))
                                (error (push (cons engine (drover-error-message err)) failures)
                                       (setq ended t)
                                       (run-at-time drover-slice-delay nil
                                                    (lambda () (drover-with-reporting "prompts" (next))))
                                       nil)))))))))
      (run-at-time drover-slice-delay nil (lambda () (drover-with-reporting "prompts" (next))))
      (lambda ()
        (setq stopped t)
        (when stop (funcall stop))))))

;;;; Between hosts

(defun drover-prompts--wire (prompt)
  "Return PROMPT as it travels to a peer."
  (append (list :g (symbol-name (plist-get prompt :engine)) :id (plist-get prompt :id)
                :t (plist-get prompt :time) :x (plist-get prompt :text))
          (and (plist-get prompt :cut) (list :c (plist-get prompt :cut)))
          (and (plist-get prompt :directory) (list :d (plist-get prompt :directory)))
          (and (plist-get prompt :title) (list :ti (plist-get prompt :title)))))

(defun drover-prompts--encode (result)
  "Return RESULT, as `drover-prompts-collect' gives it, as it travels.
Within `drover-prompts-remote-bytes', the oldest prompts left out
first, counted with those cut already."
  (let* ((wires (mapcar #'drover-prompts--wire (plist-get result :prompts)))
         (sizes (mapcar (lambda (wire) (+ 2 (string-bytes (json-serialize wire)))) wires))
         (total (apply #'+ sizes))
         (cut (plist-get result :cut)))
    (while (and wires (> total drover-prompts-remote-bytes))
      (setq total (- total (pop sizes))
            cut (1+ cut))
      (pop wires))
    (append
     (list :p (vconcat wires) :cut cut
           :f (vconcat (mapcar (lambda (failure)
                                 (list :g (symbol-name (car failure)) :m (drover-bound-line (cdr failure) 300)))
                               (plist-get result :failures))))
     ;; An older drover reads none of it.
     (and (plist-get result :left)
          (list :lo (mapcan (lambda (entry) (list (intern (concat ":" (symbol-name (car entry)))) (cdr entry)))
                            (plist-get result :left)))))))

(defun drover-prompts--name (value limit)
  "Return VALUE when a string, a line of LIMIT characters at most, else nil."
  (and (stringp value) (drover-bound-line value limit)))

(defun drover-prompts--decode-engine (value)
  "Return the engine VALUE names, a symbol, or nil when it names none known here.
Nothing is interned."
  (and (stringp value)
       (string-match-p "\\`[a-z][a-z0-9-]\\{0,30\\}\\'" value)
       (intern-soft value)))

(defun drover-prompts--decode-prompt (wire host)
  "Return the prompt WIRE, as a peer HOST sent it, checked and bounded, or nil."
  (when (listp wire)
    (let ((engine (drover-prompts--decode-engine (plist-get wire :g)))
          (id (drover-prompts--name (plist-get wire :id) 200))
          (time (plist-get wire :t))
          (bounded (drover-prompts--bound (plist-get wire :x)))
          (cut (plist-get wire :c)))
      (when (and engine id (numberp time) (< 0 time 1e11) bounded)
        (list :engine engine :id id :time (float time) :text (car bounded)
              :cut (or (cdr bounded) (and (natnump cut) cut))
              :directory (drover-prompts--name (plist-get wire :d) 1024)
              :title (drover-prompts--name (plist-get wire :ti) 300)
              :host host)))))

(defun drover-prompts--decode-left (told)
  "Return TOLD, the counts of prompts left out a peer sent, as an alist, or nil.
Of the reasons of `drover-prompts-left-out-reasons' alone, each a
natural number; nil when the peer, an older drover, told none."
  (when (and (consp told) (keywordp (car told)))
    (seq-keep (lambda (entry)
                (let ((count (plist-get told (intern (concat ":" (symbol-name (car entry)))))))
                  (and (natnump count) (> count 0) (cons (car entry) count))))
              drover-prompts-left-out-reasons)))

(defun drover-prompts--decode (reply host)
  "Return REPLY, the prompts a peer HOST sent, checked and bounded, as a plist.
Of :prompts, :cut, :left and :failures, as `drover-prompts-collect'
gives them."
  (let ((prompts nil)
        (failures nil)
        (wires (plist-get reply :p))
        (told (plist-get reply :f)))
    (when (vectorp wires)
      (seq-doseq (wire (seq-take wires drover-prompts-limit))
        (when-let* ((prompt (drover-prompts--decode-prompt wire host)))
          (push prompt prompts))))
    (when (vectorp told)
      (seq-doseq (failure (seq-take told 50))
        (when (listp failure)
          (when-let* ((engine (drover-prompts--decode-engine (plist-get failure :g))))
            (push (cons engine (or (drover-prompts--name (plist-get failure :m) 300) "failed")) failures)))))
    (list :prompts (nreverse prompts)
          :cut (let ((cut (plist-get reply :cut))) (if (natnump cut) cut 0))
          :left (drover-prompts--decode-left (plist-get reply :lo))
          :failures (nreverse failures))))

(defun drover-prompts-remote-answer (message reply)
  "Answer a peer's MESSAGE asking this host's prompts, through REPLY, once read.
MESSAGE tells the period, :since and :until, float times.  Return a
function stopping the reading, after which REPLY is not called, or nil
when it answered already."
  (let ((since (plist-get message :since))
        (until (plist-get message :until)))
    (condition-case err
        (drover-prompts-collect
         since until
         (lambda (result) (funcall reply (drover-prompts--encode result))))
      (error (funcall reply nil (drover-error-message err)) nil))))

;;;; Every host's

(declare-function drover-remote-hosts "drover-remote" ())
(declare-function drover-remote-ask-prompts "drover-remote" (name request callback seconds))

(defun drover-prompts-gather (since until callback &optional seconds)
  "Read the prompts the user sent from SINCE to UNTIL, of this host and its peers.
Each host reads its own; a peer has SECONDS, by default
`drover-prompts-timeout', to answer.  CALLBACK gets, once, a plist:
:prompts, every host's, oldest first, each with its :host, nil for
this one; :hosts, a list of plists telling how each host answered: its
:host, :label, :status (`ok', `failed', `offline' for a peer not
connected), :count, :cut, :left, the prompts left out by reason, as
`drover-prompts-collect' tells them, nil from an older drover, which
tells none, :failures and :message.  Return a function stopping the
reading, after which CALLBACK is not called."
  (drover-prompts--check-period since until)
  (drover-prompts-gather-hosts
   :prompts #'drover-prompts-collect
   (and (fboundp 'drover-remote-hosts) #'drover-remote-hosts)
   #'drover-remote-ask-prompts #'drover-prompts--decode
   since until callback seconds))

(defun drover-prompts-gather-hosts (key collect hosts ask decode since until callback &optional seconds)
  "Read what COLLECT reads from SINCE to UNTIL, on this host and its peers.
KEY names the list read, such as :prompts.  COLLECT is called with
SINCE, UNTIL and a callback of a plist holding KEY's list, :cut,
:failures and maybe :left, and returns a function stopping it.  HOSTS, nil or a
function, returns the peers as (NAME LABEL STATE), STATE `ready' for
one to ask; ASK, called with a peer's NAME, a plist of :since and
:until, a callback of (REPLY ERROR) and SECONDS, asks it, and may
return a function telling the peer to stop, called once this ends,
whether the peer answered or not; DECODE turns
its REPLY and NAME into the plist COLLECT gives.  A peer has SECONDS,
by default `drover-prompts-timeout', to answer.  CALLBACK gets, once, a
plist of KEY, every host's list, oldest by :time first, each item with
its :host, nil for this one, and :hosts, as `drover-prompts-gather'
tells.  Return a function stopping the reading, after which CALLBACK
is not called."
  (let* ((seconds (or seconds drover-prompts-timeout))
         (what (substring (symbol-name key) 1))
         ;; By host, nil for this one: (STATUS . PROPERTIES), in order.
         (entries (list (list nil 'pending :label (drover-host-label nil))))
         (stops nil)
         (finished nil)
         (timer nil))
    (cl-labels
        ((stop ()
           (unless finished
             (setq finished t)
             (when timer (cancel-timer timer))
             (dolist (function stops)
               (drover-with-reporting what (funcall function)))))
         (settle (host status &rest properties)
           (when-let* ((entry (assoc host entries))
                       ((eq (nth 1 entry) 'pending)))
             (setcdr entry (cons status (append properties (cddr entry))))
             (unless (seq-some (lambda (entry) (eq (nth 1 entry) 'pending)) entries)
               (finish))))
         (settle-result (host result)
           (settle host 'ok :items (plist-get result key) :cut (plist-get result :cut)
                   :left (plist-get result :left) :failures (plist-get result :failures)))
         (finish ()
           (unless finished
             (stop)
             (let ((items nil)
                   (told nil))
               (pcase-dolist (`(,host ,status . ,properties) entries)
                 (let ((late (eq status 'pending)))
                   (setq items (append (plist-get properties :items) items))
                   (push (list :host host :label (plist-get properties :label)
                               :status (if late 'failed status)
                               :count (length (plist-get properties :items))
                               :cut (or (plist-get properties :cut) 0)
                               :left (plist-get properties :left)
                               :failures (plist-get properties :failures)
                               :message (or (plist-get properties :message)
                                            (and late (format "did not answer within %d seconds" seconds))))
                         told)))
               (drover-with-reporting what
                 (funcall callback
                          (list key (sort items :key (lambda (item) (plist-get item :time)) :in-place t)
                                :hosts (nreverse told))))))))
      (when hosts
        (pcase-dolist (`(,name ,label ,state) (funcall hosts))
          (setq entries (append entries (list (list name (if (eq state 'ready) 'pending state) :label label))))))
      (setq timer (run-at-time seconds nil (lambda () (drover-with-reporting what (finish)))))
      (condition-case err
          (push (funcall collect since until (lambda (result) (settle-result nil result)))
                stops)
        (error (settle nil 'failed :message (drover-error-message err))))
      (pcase-dolist (`(,name ,status . ,_) entries)
        (when (and name (eq status 'pending))
          (let ((cancel (funcall ask
                                 name (list :since since :until until)
                                 (lambda (reply error)
                                   (drover-with-reporting what
                                     (if error
                                         (settle name 'failed :message error)
                                       (settle-result name (funcall decode reply name)))))
                                 seconds)))
            (when (functionp cancel)
              (push cancel stops)))))
      #'stop)))

(provide 'drover-prompts)
;;; drover-prompts.el ends here
