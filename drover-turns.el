;;; drover-turns.el --- What the turns prompts started did and cost  -*- lexical-binding: t; -*-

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

;; A prompt that went to a session started a turn there, or joined the
;; one running.  `drover-turns-read' finds the turns given prompts
;; started in one conversation and tells, for each, what its steps
;; cost, priced as `drover-usage' prices them, when it ended, the reply
;; it ended with, the tools it called, the files it changed, and the
;; subagents it started, whose cost is told apart: what a turn costs
;; itself is that of waking the agent, what its subagents cost the work
;; it set going.  Each engine records a turn its own way:
;;
;; - OpenCode: the prompt is a message of the user, found by its
;;   identifier, as an automation names it, or by its time and text;
;;   the turn ends with the next message `idle', and its steps are the
;;   assistant's messages before.  A child session an automation's run
;;   started is the run's whole.
;; - Claude Code: the prompt is a record of the user, found by its time
;;   and text; the turn ends with the next record `turn_duration', or
;;   the next prompt; its steps are the replies before, each message
;;   once; its subagents' transcripts are those begun meanwhile.
;; - Codex: the prompt is an event `user_message'; the turn ends with
;;   the next `task_complete', or the next prompt; its steps are the
;;   counts of tokens before.
;;
;; A prompt sent while a turn ran joins it (:joined), whose steps it
;; shares; a turn without an end yet is :open.  Files are read in
;; slices from timers, from a point found by halving the file down to
;; the first prompt's time, so that a long conversation costs a few
;; reads before its period.  This file loads with drover's core and its
;; usage, as a host answering its peers does.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)
(require 'drover-transcript)
(require 'drover-claude-code)
(require 'drover-codex)
(require 'drover-usage)

(defvar drover-opencode-database)

(defcustom drover-turns-reply-limit 4000
  "Characters of a turn's reply `drover-turns-read' keeps, its end."
  :type 'natnum
  :group 'drover)

(defconst drover-turns-match-before 120
  "Seconds a prompt's record may come before the time it was told it went.")

(defconst drover-turns-match-after 900
  "Seconds a prompt's record may come after the time it was told it went.
A scheduled prompt waits up to `drover-schedule-wait-seconds' for its
session; the time it went is when it was submitted.")

(defconst drover-turns-slice 0.01
  "Seconds of reading a slice of `drover-turns-read' takes at most.")

(defconst drover-turns-seek-window (* 256 1024)
  "Bytes past which a file is halved to find where a period begins.")

;;;; Turns

;; A turn is read into a plist, its counts kept by provider and model
;; in a hash table of vectors [INPUT OUTPUT READ WRITE HOUR COST], COST
;; nil while no step recorded one, then made into the answer.

(defun drover-turns--new (start time)
  "Return a turn START began, its prompt recorded at TIME."
  (list :start start :time time :steps 0 :counts (make-hash-table :test #'equal)
        :work (make-hash-table :test #'equal) :tools (make-hash-table :test #'equal)
        :files (make-hash-table :test #'equal) :subagents 0))

(defun drover-turns--count (counts provider model input output read write hour cost)
  "Add to COUNTS what a step through PROVIDER and MODEL used.
INPUT, OUTPUT, READ, WRITE and HOUR are its tokens, COST what its
engine recorded, or nil."
  (let ((vector (or (gethash (cons provider model) counts)
                    (puthash (cons provider model) (vector 0 0 0 0 0 nil) counts))))
    (cl-incf (aref vector 0) input)
    (cl-incf (aref vector 1) output)
    (cl-incf (aref vector 2) read)
    (cl-incf (aref vector 3) write)
    (cl-incf (aref vector 4) hour)
    (when cost
      (aset vector 5 (+ (or (aref vector 5) 0) cost)))))

(defun drover-turns--sum (harness counts)
  "Return the totals of COUNTS, of HARNESS, priced, as a `drover-usage-sum'.
Nil when COUNTS holds nothing."
  (unless (zerop (hash-table-count counts))
    (let ((pricer (drover-usage--pricer))
          (sum (drover-usage-sum-make)))
      (maphash (lambda (key vector)
                 (drover-usage--add
                  sum (drover-usage--fact-sum
                       (drover-usage--fact-make :harness harness :provider (car key) :model (cdr key)
                                                :input (aref vector 0) :output (aref vector 1)
                                                :read (aref vector 2) :write (aref vector 3)
                                                :hour (aref vector 4) :cost (aref vector 5))
                       pricer)))
               counts)
      sum)))

(defun drover-turns--answer (harness turn)
  "Return TURN, of HARNESS, as `drover-turns-read' tells it."
  (let ((tools nil)
        (model nil)
        (most 0))
    (maphash (lambda (name count) (push (cons name count) tools)) (plist-get turn :tools))
    (maphash (lambda (key vector)
               (let ((tokens (+ (aref vector 0) (aref vector 1) (aref vector 2) (aref vector 3))))
                 (when (>= tokens most)
                   (setq most tokens model (cdr key)))))
             (plist-get turn :counts))
    (list :found t :time (plist-get turn :time) :end (plist-get turn :end)
          :open (null (plist-get turn :end)) :joined (plist-get turn :joined)
          :steps (plist-get turn :steps) :model model
          :sum (drover-turns--sum harness (plist-get turn :counts))
          :work (drover-turns--sum harness (plist-get turn :work))
          :subagents (plist-get turn :subagents)
          :reply (and (plist-get turn :reply)
                      (drover-bound-text (plist-get turn :reply) 200 drover-turns-reply-limit t))
          :files (hash-table-count (plist-get turn :files))
          :tools (sort tools :lessp (lambda (a b)
                                      (or (> (cdr a) (cdr b))
                                          (and (= (cdr a) (cdr b)) (string< (car a) (car b)))))))))

(defun drover-turns--normal (text)
  "Return the opening of TEXT, a prompt, its blanks collapsed, or nil."
  (when (stringp text)
    (let ((text (string-trim
                 (replace-regexp-in-string
                  "[ \t\n\r]+" " "
                  (replace-regexp-in-string "</?pasted_content\\(?: [^>\n]*\\)?>" "" text)))))
      (unless (string-empty-p text)
        (string-limit text 80)))))

(defun drover-turns--same-p (wanted text)
  "Return non-nil when TEXT, a prompt recorded, is the prompt WANTED.
They open alike: a prompt may come cut, or followed by what an event
told.  Of a short one, the whole."
  (let ((a (drover-turns--normal wanted))
        (b (drover-turns--normal text)))
    (and a b
         (let ((length (min (length a) (length b))))
           (if (< length 20)
               (string= a b)
             (string= (substring a 0 length) (substring b 0 length)))))))

(defun drover-turns--match (pending time text)
  "Return the start of PENDING a prompt TEXT recorded at TIME began, or nil.
PENDING are starts, plists of :time and :text: the first whose window
holds TIME and whose text TEXT is, else the first whose window holds
TIME closely when it tells no text, or TEXT is not known."
  (or (seq-find (lambda (start)
                  (and (<= (- (plist-get start :time) drover-turns-match-before) time
                           (+ (plist-get start :time) drover-turns-match-after))
                       (drover-turns--same-p (plist-get start :text) text)))
                pending)
      (seq-find (lambda (start)
                  (and (or (null (plist-get start :text)) (null text))
                       (<= (- (plist-get start :time) drover-turns-match-before) time
                           (+ (plist-get start :time) drover-turns-match-before))))
                pending)))

;;;; Slices

(defun drover-turns--slices (step done)
  "Call STEP from timers until it returns non-nil, then DONE.
STEP is called with the time its slice ends; each call does a part of
the work.  Return a function stopping the work, after which DONE is
not called."
  (let ((stopped nil))
    (cl-labels ((next ()
                  (unless stopped
                    (drover-with-reporting "turns"
                      (if (condition-case err
                              (funcall step (+ (float-time) drover-turns-slice))
                            (error (setq stopped t)
                                   (funcall done (drover-error-message err))
                                   nil))
                          (progn (setq stopped t) (funcall done nil))
                        (unless stopped
                          (run-at-time drover-slice-delay nil #'next)))))))
      (run-at-time 0 nil #'next))
    (lambda () (setq stopped t))))

;;;; OpenCode

(defun drover-turns--oc-step-counts (counts json)
  "Add to COUNTS what the step JSON, a message's members read, used.
JSON is the array of its provider, model, tokens and cost."
  (pcase-let ((`(,provider ,model ,tokens ,cost . ,_)
               (and (stringp json)
                    (ignore-errors (json-parse-string json :object-type 'alist :array-type 'list
                                                      :null-object nil :false-object nil)))))
    (let ((cache (and (drover-json-object-p tokens) (alist-get 'cache tokens))))
      (drover-turns--count
       counts (or (drover-usage--name provider) "unknown") (or (drover-usage--name model) "unknown")
       (if (drover-json-object-p tokens) (drover-usage--count (alist-get 'input tokens)) 0)
       (if (drover-json-object-p tokens)
           (+ (drover-usage--count (alist-get 'output tokens)) (drover-usage--count (alist-get 'reasoning tokens)))
         0)
       (if (drover-json-object-p cache) (drover-usage--count (alist-get 'read cache)) 0)
       (if (drover-json-object-p cache) (drover-usage--count (alist-get 'write cache)) 0)
       0 (drover-usage--money cost)))))

(defun drover-turns--oc-find (db session start)
  "Return the message START tells in DB's SESSION, or nil.
As (ID SEQ TIME SESSION), found by its identifier, :message, else by
its :time and :text."
  (if-let* ((message (plist-get start :message)))
      (car (sqlite-select db "SELECT id, seq, time_created, session_id FROM session_message WHERE id = ?1"
                          (list message)))
    (let ((time (plist-get start :time)))
      (seq-take (seq-find (lambda (row)
                            (drover-turns--match (list start) (/ (nth 2 row) 1000.0) (nth 4 row)))
                          (sqlite-select
                           db (concat "SELECT id, seq, time_created, session_id, "
                                      "substr(json_extract(data, '$.text'), 1, 400) FROM session_message "
                                      "WHERE session_id = ?1 AND type = 'user' AND time_created >= ?2 "
                                      "AND time_created <= ?3 ORDER BY time_created, id LIMIT 50")
                           (list session (round (* 1000 (- time drover-turns-match-before)))
                                 (round (* 1000 (+ time drover-turns-match-after))))))
                4))))

(defun drover-turns--oc-turn (db session start)
  "Return the turn START began in OpenCode's SESSION of DB, as told."
  (pcase-let ((`(,id ,seq ,created ,where) (drover-turns--oc-find db session start)))
    (if (not id)
        (list :found nil)
      (let* ((run-child (string-prefix-p "ses_aut_" where))
             (end (car (sqlite-select
                        db (if run-child
                               "SELECT max(seq), time_created FROM session_message WHERE session_id = ?1 AND type = 'idle' AND seq > ?2"
                             "SELECT min(seq), time_created FROM session_message WHERE session_id = ?1 AND type = 'idle' AND seq > ?2")
                        (list where seq))))
             (end-seq (car end))
             (turn (drover-turns--new start (/ created 1000.0)))
             (range "session_id = ?1 AND seq > ?2 AND (?3 IS NULL OR seq < ?3)")
             (arguments (list where seq end-seq))
             (steps (sqlite-select
                     db (concat "SELECT id, json_extract(data, '$.model.providerID', '$.model.id', '$.tokens', '$.cost'), "
                                "json_extract(data, '$.snapshot.files') FROM session_message WHERE " range
                                " AND type IN ('assistant', 'compaction') ORDER BY seq")
                     arguments)))
        (when end-seq
          (setq turn (plist-put turn :end (/ (nth 1 end) 1000.0))))
        (unless run-child
          (setq turn (plist-put turn :joined
                                (> (caar (sqlite-select
                                          db (concat "SELECT count(*) FROM session_message WHERE session_id = ?1 "
                                                     "AND type IN ('user', 'synthetic') AND seq < ?2 AND seq > "
                                                     "coalesce((SELECT max(seq) FROM session_message WHERE session_id = ?1 "
                                                     "AND type = 'idle' AND seq < ?2), -1)")
                                          (list where seq)))
                                   0))))
        (pcase-dolist (`(,_step ,json ,files) steps)
          (setq turn (plist-put turn :steps (1+ (plist-get turn :steps))))
          (drover-turns--oc-step-counts (plist-get turn :counts) json)
          (when-let* ((files (and (stringp files) (ignore-errors (json-parse-string files :array-type 'list)))))
            (dolist (file files)
              (when (stringp file)
                (puthash file t (plist-get turn :files))))))
        (setq turn (plist-put turn :reply (drover-turns--oc-reply db (reverse (mapcar #'car steps)))))
        (pcase-dolist (`(,name ,count)
                       (sqlite-select
                        db (concat "SELECT json_extract(data, '$.name'), count(*) FROM session_part "
                                   "WHERE session_id = ?1 AND type = 'tool' AND message_id IN "
                                   "(SELECT id FROM session_message WHERE " range " AND type = 'assistant') "
                                   "GROUP BY 1")
                        arguments))
          (when (stringp name)
            (puthash name count (plist-get turn :tools))))
        (let ((children (sqlite-select
                         db (concat "SELECT id FROM session_v2 WHERE parent_id = ?1 "
                                    (if run-child "" "AND time_created >= ?2 AND (?3 IS NULL OR time_created <= ?3)"))
                         (if run-child
                             (list where)
                           (list where created (and end-seq (nth 1 end)))))))
          (setq turn (plist-put turn :subagents (length children)))
          (dolist (child children)
            (dolist (row (sqlite-select
                          db (concat "WITH RECURSIVE tree(id) AS (SELECT ?1 UNION "
                                     "SELECT s.id FROM session_v2 s JOIN tree t ON s.parent_id = t.id) "
                                     "SELECT json_extract(data, '$.model.providerID', '$.model.id', '$.tokens', '$.cost') "
                                     "FROM session_message WHERE session_id IN (SELECT id FROM tree) "
                                     "AND type IN ('assistant', 'compaction')")
                          (list (car child))))
              (drover-turns--oc-step-counts (plist-get turn :work) (car row)))))
        (drover-turns--answer 'opencode turn)))))

(defun drover-turns--oc-reply (db steps)
  "Return the text the newest of STEPS, messages of DB, said, or nil.
STEPS are identifiers, the newest first; one saying nothing is passed."
  (seq-some (lambda (step)
              (let ((texts (seq-filter #'stringp
                                       (mapcar #'car (sqlite-select
                                                      db (concat "SELECT json_extract(data, '$.text') FROM session_part "
                                                                 "WHERE message_id = ?1 AND type = 'text' ORDER BY ordinal")
                                                      (list step))))))
                (and texts (let ((text (string-trim (string-join texts "\n"))))
                             (and (not (string-empty-p text)) text)))))
            steps))

(defun drover-turns--opencode (session starts callback)
  "Read the turns STARTS began in OpenCode's SESSION; call CALLBACK with them.
See `drover-turns-read'."
  (let ((file (and (boundp 'drover-opencode-database) (stringp drover-opencode-database)
                   (file-readable-p drover-opencode-database) drover-opencode-database))
        (left starts)
        (turns nil))
    (if (not (and file (fboundp 'sqlite-available-p) (sqlite-available-p)))
        (progn (funcall callback (mapcar (lambda (_) (list :found nil :failure "OpenCode's database cannot be read"))
                                         starts))
               nil)
      (drover-turns--slices
       (lambda (deadline)
         (let ((db (sqlite-open file t)))
           (unwind-protect
               (while (and left (< (float-time) deadline))
                 (push (drover-turns--oc-turn db session (pop left)) turns))
             (sqlite-close db)))
         (null left))
       (lambda (failure)
         (funcall callback (if failure
                               (mapcar (lambda (_) (list :found nil :failure failure)) starts)
                             (nreverse turns))))))))

;;;; Transcripts and rollouts

(defun drover-turns--time-at (file offset size)
  "Return the time of the first record of FILE past byte OFFSET, or nil.
FILE is SIZE bytes long."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil offset (min size (+ offset 65536)))
    (goto-char (point-min))
    (when (or (zerop offset) (search-forward "\n" nil t))
      (and (re-search-forward "\"timestamp\":[ \t]*\"\\([^\"]+\\)\"" nil t)
           (drover-usage--iso-time (match-string 1))))))

(defun drover-turns--seek (file size time)
  "Return the start of a line of FILE, of SIZE bytes, before TIME's records.
FILE is halved until what is left is `drover-turns-seek-window' bytes
long: a record whose time it cannot read counts as after TIME."
  (let ((low 0)
        (high size))
    (while (> (- high low) drover-turns-seek-window)
      (let* ((middle (/ (+ low high) 2))
             (stamp (drover-turns--time-at file middle size)))
        (if (and stamp (< stamp time))
            (setq low middle)
          (setq high middle))))
    (if (zerop low)
        0
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally file nil low (min size (+ low 65536)))
        (goto-char (point-min))
        (if (search-forward "\n" nil t)
            (+ low (1- (point)))
          low)))))

(defun drover-turns--file-reader (harness file starts line finish callback &optional initial)
  "Read the turns STARTS began in FILE, of HARNESS; call CALLBACK with them.
LINE is called in the buffer of each line, with the reading's state, a
plist, and the line's bounds; FINISH with the state once read.  The
state holds INITIAL, :pending, the starts not found yet, :current, the
turn read, :done, those read, as (START . TURN), and :last, whether
the last turn seen ended, `end', or a prompt came, `prompt'."
  (let* ((size (file-attribute-size (file-attributes file)))
         (first (apply #'min (mapcar (lambda (start) (plist-get start :time)) starts)))
         (offset (drover-turns--seek file size (- first drover-turns-match-before 60)))
         (state (append (list :pending (sort (copy-sequence starts) :key (lambda (start) (plist-get start :time)))
                              :current nil :done nil :last nil :file file)
                        initial)))
    (drover-turns--slices
     (lambda (deadline)
       (while (and (< offset size) (< (float-time) deadline)
                   (or (plist-get state :pending) (plist-get state :current)))
         (let ((next (drover-usage--scan file offset size
                                         (lambda (beg end) (setq state (funcall line state beg end))))))
           (setq offset (if (= next offset) size next))))
       (or (>= offset size) (not (or (plist-get state :pending) (plist-get state :current)))))
     (lambda (failure)
       (if failure
           (funcall callback (mapcar (lambda (_) (list :found nil :failure failure)) starts))
         (setq state (funcall finish state))
         (funcall callback
                  (mapcar (lambda (start)
                            (if-let* ((turn (alist-get start (plist-get state :done) nil nil #'eq)))
                                (drover-turns--answer harness turn)
                              (list :found nil)))
                          starts)))))))

(defun drover-turns--prompt-came (state time text)
  "Return STATE once a prompt TEXT was recorded at TIME.
The turn read ends there, and the prompt begins the next, when it is
one of the starts pending."
  (let ((current (plist-get state :current))
        (joined (eq (plist-get state :last) 'prompt)))
    (when current
      (setq state (plist-put state :done (cons (cons (plist-get current :start) (plist-put current :end time))
                                               (plist-get state :done)))
            state (plist-put state :current nil)))
    (when-let* ((start (drover-turns--match (plist-get state :pending) time text)))
      (setq state (plist-put state :pending (delq start (plist-get state :pending)))
            state (plist-put state :current (plist-put (drover-turns--new start time) :joined joined))))
    (plist-put state :last 'prompt)))

(defun drover-turns--turn-ended (state time)
  "Return STATE once a turn ended at TIME."
  (when-let* ((current (plist-get state :current)))
    (setq state (plist-put state :done (cons (cons (plist-get current :start) (plist-put current :end time))
                                             (plist-get state :done)))
          state (plist-put state :current nil)))
  (plist-put state :last 'end))

(defun drover-turns--close (state)
  "Return STATE with the turn read, still open, among those done."
  (if-let* ((current (plist-get state :current)))
      (plist-put (plist-put state :done (cons (cons (plist-get current :start) current) (plist-get state :done)))
                 :current nil)
    state))

;;;; Claude Code

(defun drover-turns--claude-file (id)
  "Return the transcript of Claude Code's conversation ID, or nil."
  (when (and (stringp id) (string-match-p "\\`[A-Za-z0-9_.-]+\\'" id))
    (car (file-expand-wildcards (expand-file-name (concat "*/" id ".jsonl")
                                                  (drover-claude-code-projects-directory))
                                t))))

(defun drover-turns--claude-usage (counts record provider)
  "Note in COUNTS the usage of the reply RECORD through PROVIDER, by message.
COUNTS maps a message to (PROVIDER MODEL INPUT OUTPUT READ WRITE HOUR):
a message recorded in several records counts once, its newest usage."
  (let* ((message (alist-get 'message record))
         (usage (and (drover-json-object-p message) (alist-get 'usage message)))
         (model (and (drover-json-object-p message) (alist-get 'model message))))
    (when (and (drover-json-object-p usage) (stringp model) (not (string-prefix-p "<" model)))
      (let ((creation (alist-get 'cache_creation usage)))
        (puthash (or (alist-get 'id message) (alist-get 'uuid record))
                 (list provider model
                       (drover-usage--count (alist-get 'input_tokens usage))
                       (drover-usage--count (alist-get 'output_tokens usage))
                       (drover-usage--count (alist-get 'cache_read_input_tokens usage))
                       (drover-usage--count (alist-get 'cache_creation_input_tokens usage))
                       (if (drover-json-object-p creation)
                           (drover-usage--count (alist-get 'ephemeral_1h_input_tokens creation))
                         0))
                 counts)))))

(defun drover-turns--tally (messages counts)
  "Add MESSAGES, as `drover-turns--claude-usage' keeps them, to COUNTS."
  (maphash (lambda (_ entry)
             (pcase-let ((`(,provider ,model ,input ,output ,read ,write ,hour) entry))
               (drover-turns--count counts provider model input output read write hour nil)))
           messages))

(defun drover-turns--claude-line (state beg end)
  "Return STATE with the line of a transcript from BEG to END read."
  (goto-char beg)
  (if (not (or (search-forward "\"type\":\"assistant\"" end t)
               (progn (goto-char beg) (search-forward "\"type\":\"user\"" end t))
               (progn (goto-char beg) (search-forward "\"turn_duration\"" end t))))
      state
    (let* ((record (drover-usage--parse beg end))
           (time (drover-usage--iso-time (alist-get 'timestamp record)))
           (type (alist-get 'type record))
           (current (plist-get state :current)))
      (cond
       ((not time) state)
       ((and (equal type "system") (equal (alist-get 'subtype record) "turn_duration"))
        (drover-turns--turn-ended state time))
       ((equal type "user")
        (cond
         ((and (not (alist-get 'isSidechain record)) (drover-claude-code--prompt-p record))
          (drover-turns--prompt-came state time (drover-claude-code--prompt-p record)))
         ((and current (drover-claude-code--change record))
          (puthash (car (drover-claude-code--change record)) t (plist-get current :files))
          state)
         (t state)))
       ((and current (equal type "assistant"))
        (let* ((sidechain (alist-get 'isSidechain record))
               (messages (or (plist-get current (if sidechain :side :messages))
                             (let ((table (make-hash-table :test #'equal)))
                               (setq current (plist-put current (if sidechain :side :messages) table))
                               table)))
               (content (alist-get 'content (alist-get 'message record))))
          (drover-turns--claude-usage messages record (plist-get state :provider))
          (unless sidechain
            (when (listp content)
              (dolist (block content)
                (when (drover-json-object-p block)
                  (pcase (alist-get 'type block)
                    ("tool_use"
                     (when-let* ((name (drover-usage--name (alist-get 'name block))))
                       (puthash name (1+ (gethash name (plist-get current :tools) 0)) (plist-get current :tools))))
                    ("text"
                     (when (and (stringp (alist-get 'text block)) (not (string-blank-p (alist-get 'text block))))
                       (setq current (plist-put current :reply (alist-get 'text block))))))))))
          (plist-put state :current current)))
       (t state)))))

(defun drover-turns--claude-subagents (file turns provider)
  "Note in TURNS the subagents of FILE's conversation begun in each.
TURNS are (START . TURN); a subagent's transcript, beside FILE, belongs
to the turn its first record falls in, its usage counted whole, through
PROVIDER."
  (let ((directory (expand-file-name "subagents" (file-name-sans-extension file))))
    (when (file-directory-p directory)
      (dolist (agent (directory-files directory t "\\.jsonl\\'" t))
        (let* ((size (file-attribute-size (file-attributes agent)))
               (begun (drover-turns--time-at agent 0 size))
               (turn (and begun
                          (cdr (seq-find (lambda (entry)
                                           (let ((turn (cdr entry)))
                                             (and (<= (plist-get turn :time) begun)
                                                  (or (null (plist-get turn :end))
                                                      (<= begun (plist-get turn :end))))))
                                         turns)))))
          (when turn
            (let ((messages (make-hash-table :test #'equal))
                  (offset 0))
              (while (< offset size)
                (let ((next (drover-usage--scan
                             agent offset size
                             (lambda (beg end)
                               (goto-char beg)
                               (when (search-forward "\"type\":\"assistant\"" end t)
                                 (drover-turns--claude-usage messages (drover-usage--parse beg end) provider))))))
                  (setq offset (if (= next offset) size next))))
              (drover-turns--tally messages (plist-get turn :work))
              (plist-put turn :subagents (1+ (plist-get turn :subagents))))))))))

(defun drover-turns--claude-finish (state)
  "Return STATE once its transcript was read: each turn's usage counted."
  (let ((state (drover-turns--close state)))
    (pcase-dolist (`(,_start . ,turn) (plist-get state :done))
      (when-let* ((messages (plist-get turn :messages)))
        (plist-put turn :steps (hash-table-count messages))
        (drover-turns--tally messages (plist-get turn :counts)))
      (when-let* ((side (plist-get turn :side)))
        (drover-turns--tally side (plist-get turn :work))))
    (drover-turns--claude-subagents (plist-get state :file) (plist-get state :done) (plist-get state :provider))
    state))

;;;; Codex

(defun drover-turns--codex-file (id)
  "Return the rollout of Codex's conversation ID, or nil."
  (when (and (stringp id) (string-match-p "\\`[A-Za-z0-9_.-]+\\'" id))
    (let ((name (concat "rollout-*-" id ".jsonl")))
      (car (append (file-expand-wildcards (expand-file-name (concat "sessions/*/*/*/" name) drover-codex-home) t)
                   (file-expand-wildcards (expand-file-name (concat "archived_sessions/" name) drover-codex-home)
                                          t))))))

(defun drover-turns--patch-files (patch)
  "Return the files PATCH, an input of apply_patch, changes."
  (when (stringp patch)
    (let ((files nil)
          (start 0))
      (while (string-match "^\\*\\*\\* \\(?:Update\\|Add\\|Delete\\) File: \\(.+\\)$" patch start)
        (push (match-string 1 patch) files)
        (setq start (match-end 0)))
      files)))

(defun drover-turns--codex-line (state beg end)
  "Return STATE with the line of a rollout from BEG to END read."
  (goto-char beg)
  (if (not (re-search-forward
            "\"type\":\"\\(session_meta\\|user_message\\|task_complete\\|token_count\\|turn_context\\|agent_message\\|function_call\\|custom_tool_call\\)\""
            end t))
      state
    (let* ((record (drover-usage--parse beg end))
           (payload (alist-get 'payload record))
           (time (drover-usage--iso-time (alist-get 'timestamp record)))
           (current (plist-get state :current))
           (kind (and (drover-json-object-p payload) (alist-get 'type payload))))
      (cond
       ((not (and time (drover-json-object-p payload))) state)
       ((equal (alist-get 'type record) "session_meta")
        (plist-put state :provider (or (drover-usage--name (alist-get 'model_provider payload))
                                       (plist-get state :provider))))
       ((equal (alist-get 'type record) "turn_context")
        (plist-put state :model (or (drover-usage--name (alist-get 'model payload)) (plist-get state :model))))
       ((not kind) state)
       ((equal kind "user_message")
        (drover-turns--prompt-came state time (alist-get 'message payload)))
       ((equal kind "task_complete") (drover-turns--turn-ended state time))
       ((not current) state)
       ((equal kind "token_count")
        (let* ((info (alist-get 'info payload))
               (total (and (drover-json-object-p info) (alist-get 'total_token_usage info)))
               (last (and (drover-json-object-p info) (alist-get 'last_token_usage info))))
          (when (and (drover-json-object-p last) (drover-json-object-p total)
                     (not (equal total (plist-get state :total))))
            (setq state (plist-put state :total total))
            (pcase-let ((`(,input ,output ,cached) (drover-usage--codex-usage last)))
              (plist-put current :steps (1+ (plist-get current :steps)))
              (drover-turns--count (plist-get current :counts) (plist-get state :provider)
                                   (or (plist-get state :model) "unknown") input output cached 0 0 nil)))
          state))
       ((equal kind "agent_message")
        (when (stringp (alist-get 'message payload))
          (plist-put current :reply (alist-get 'message payload)))
        state)
       ((member kind '("function_call" "custom_tool_call"))
        (when-let* ((name (drover-usage--name (alist-get 'name payload))))
          (puthash name (1+ (gethash name (plist-get current :tools) 0)) (plist-get current :tools))
          (when (equal name "apply_patch")
            (dolist (file (drover-turns--patch-files (or (alist-get 'input payload) (alist-get 'arguments payload))))
              (puthash file t (plist-get current :files)))))
        state)
       (t state)))))

;;;; Reading

(defun drover-turns-read (engine id starts callback)
  "Read the turns STARTS began in the conversation ID of ENGINE.
STARTS is a list of plists, each a prompt that went to the
conversation: :time, when it went, a float time; :text, the prompt or
its opening, to tell it from others; :message, the identifier of its
message, for OpenCode, which finds it exactly.  CALLBACK gets, once, a
list in the order of STARTS of plists: :found, nil when the prompt was
not found, with :failure, why, when the conversation could not be
read; and once found :time, when it was recorded, :end, when the turn
ended, nil while :open, :joined, non-nil when the prompt joined a
running turn, :steps, the requests to the model, :model, the one most
used, :sum, a `drover-usage-sum' of their cost, :work, of the
subagents' it started, :subagents, how many, :reply, the turn's last,
its end kept, :files, how many it changed, and :tools, an alist of
the tools it called by how many times, the most first.  Return a
function stopping the reading, after which CALLBACK is not called."
  (pcase engine
    ('opencode (drover-turns--opencode id starts callback))
    ('claude-code
     (if-let* ((file (drover-turns--claude-file id)))
         (drover-turns--file-reader 'claude-code file starts #'drover-turns--claude-line
                                    #'drover-turns--claude-finish callback
                                    (list :provider (drover-usage--claude-provider)))
       (funcall callback (mapcar (lambda (_) (list :found nil :failure "no transcript")) starts))
       nil))
    ('codex
     (if-let* ((file (drover-turns--codex-file id)))
         (drover-turns--file-reader 'codex file starts #'drover-turns--codex-line #'drover-turns--close
                                    callback (list :provider "openai"))
       (funcall callback (mapcar (lambda (_) (list :found nil :failure "no rollout")) starts))
       nil))
    (_ (funcall callback (mapcar (lambda (_) (list :found nil :failure (format "%s records no turns drover reads"
                                                                               engine)))
                                 starts))
       nil)))

(provide 'drover-turns)
;;; drover-turns.el ends here
