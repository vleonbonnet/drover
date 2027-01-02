;;; drover-stall.el --- Wake stalled sessions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: tools, llm, convenience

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

;; `drover-stall-mode' watches this host's sessions for turns that end
;; waiting on something nothing will wake them for.  A turn whose final
;; reply is shorter than `drover-stall-reply-threshold' characters, or
;; that left work running, is read by the cheap model of this host, which
;; tells whether the agent asks its user something, and whether it waits
;; on something else, and what.  When it waits and asks nothing, and the
;; work its turn left running is still running, drover waits for
;; that work to end: the harness then starts a turn with its result, and
;; when none starts within `drover-stall-grace' seconds, or when no work
;; runs and nothing is scheduled for the session, drover prompts it
;; once, through its backend's :submit, to check what it waits on and
;; schedule its next check.  A turn is judged once, a turn drover's own
;; prompt started never prompts again, and what was judged is kept in
;; `stall.eld' of `drover-state-directory'.
;;
;; A turn still running is left alone, however long its commands take: a
;; harness moves a command past its timeout to the background, and wakes
;; its agent as the command ends.
;;
;; What the model tells also decides what a session shows whose work left
;; running keeps it working (`drover-toggle-background-work', `J'): it
;; shows as working only while its turn waits on that work, and as done
;; once the turn asks the user something, or has nothing left to do (see
;; `drover-background-waited-function').
;;
;; The watch is off for a conversation you choose
;; (`drover-toggle-stall-watch', `M' on a session), kept in
;; `stall-unwatched.eld'.  A session of another host is watched by its
;; host, which keeps the choice.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 55))
  (load "drover-core" nil t))

(declare-function drover-cheap-generate "drover-cheap" (prompt system callback &rest keys))
(declare-function drover-summary-redact "drover-summary" (text))
(declare-function drover-wrap-up-under-way-p "drover-wrap-up" (engine id))
(declare-function drover-schedule-load "drover-schedule" ())
(declare-function drover-schedule--jobs "drover-schedule" ())
(declare-function drover-links-parse "drover-links" (path &optional engine))
(declare-function drover-automations-read-fresh "drover-automations" (callback &optional seconds))
(defvar drover-links-type)

(defgroup drover-stall nil
  "Wake sessions whose turns ended waiting."
  :group 'drover
  :prefix "drover-stall-")

(defcustom drover-stall-reply-threshold 400
  "Characters below which the final reply of a turn is read by the cheap model.
The reply of a turn that left work running is read whatever its length.
Agents end a finished turn with a fairly long reply, and one that will
go on later with a sentence or two, such as \"I'll go on once the build
passes.\".  Over a week of 807 turns ended, the median final reply was
1758 characters where the user prompted next, 487 where the harness
woke the agent with the result of work it left running; below 400 fell
17% of the former and 49% of the latter, the share of the latter
growing little past it.  Nil reads every reply."
  :type '(choice (const :tag "Every reply" nil) natnum)
  :group 'drover-stall)

(defcustom drover-stall-delay 10
  "Seconds a turn stays ended before drover judges it.
A change of the session meanwhile puts it off, so that what the agent
scheduled as it ended, or a turn the harness starts at once, is seen."
  :type 'number
  :group 'drover-stall)

(defcustom drover-stall-grace 60
  "Seconds drover waits for a turn once the work a turn waited on ended.
The harness starts one with the work's result; when none starts, the
session is prompted."
  :type 'number
  :group 'drover-stall)

(defcustom drover-stall-catch-up 900
  "Seconds back the turns ended before the mode started are judged.
Nil judges none of them."
  :type '(choice (const :tag "None" nil) number)
  :group 'drover-stall)

(defcustom drover-stall-model-timeout 30
  "Seconds the cheap model is given to judge a turn, each model it asks."
  :type 'number
  :group 'drover-stall)

;;;; The choice of a conversation

(defconst drover-stall-unwatched-limit 1000
  "How many conversations the watch is off for are remembered, the newest.")

(defvar drover-stall--unwatched nil
  "Conversations whose stalls drover does not watch, or nil until read.
A hash table of their keys (see `drover--conversation-key') to when the
watch was turned off, read from `drover-stall-unwatched-file'.")

(defun drover-stall-unwatched-file ()
  "Return the file of the conversations the watch is off for."
  (expand-file-name "stall-unwatched.eld" drover-state-directory))

(defun drover-stall--unwatched-choice ()
  "Return the description of the watch's choices, for `drover--choices-table'."
  (list :variable 'drover-stall--unwatched :file #'drover-stall-unwatched-file
        :key-p #'drover--notify-key-p
        :what "the sessions not watched for stalls"
        :description "Sessions drover does not wake when they stall"
        :limit drover-stall-unwatched-limit))

(defun drover-stall--unwatched-p (session)
  "Return non-nil when the user turned the watch off for SESSION, of this host."
  (and (gethash (drover--conversation-key session) (drover--choices-table (drover-stall--unwatched-choice)))
       t))

(defun drover-stall-watch-p (session)
  "Return non-nil when drover watches SESSION for stalls.
On by default; the user turns it off for a conversation (see
`drover-toggle-stall-watch').  A session of another host tells its
owner's choice (see `drover-session-unwatched')."
  (if (drover-session-host session)
      (drover--told-choice 'stall-watch session (not (drover-session-unwatched session)))
    (not (drover-stall--unwatched-p session))))

(defun drover-stall-watch-settable-p (session)
  "Return non-nil when the user may choose whether drover watches SESSION.
Always for a session of this host; for one of another host, when its
owner performs the action for this host now (see `drover-supports-p')."
  (or (null (drover-session-host session))
      (drover-supports-p session :set-stall-watch)))

(defun drover-set-stall-watch (session on &optional then else)
  "Have drover watch SESSION for stalls when ON, else not.
The choice is remembered for SESSION's conversation across Emacs
sessions.  Off, its turns are no longer judged.  Of a session of
another host, its owner keeps the choice and is asked to make it: THEN
is called with no argument once it did, ELSE with a line once it
refused or failed.  Of a session of this host, THEN is called at once."
  (cond
   ((null (drover-session-host session))
    (when (drover--choices-set (drover-stall--unwatched-choice) (drover--conversation-key session) (not on))
      (drover-take-in-again (drover--notify-conversation-keys session)))
    (when then (funcall then)))
   (t
    (drover--ask-choice 'stall-watch session on :set-stall-watch then else))))

;;;###autoload
(defun drover-toggle-stall-watch (session)
  "Toggle whether drover watches SESSION for stalls.
Watched, the default, a turn of SESSION that ends waiting on something
nothing will wake it for is prompted once to check it (see
`drover-stall-mode').  The choice is SESSION's conversation's,
remembered across Emacs sessions; a session of another host's owner
keeps it.  Interactively, SESSION is the session at point."
  (interactive (list (drover-session-at-point)))
  (let ((on (not (drover-stall-watch-p session)))
        (title (drover-session-display-title session)))
    (drover-set-stall-watch session on
                            (lambda () (message "%s: stall watch %s" title (if on "on" "off")))
                            (lambda (why)
                              (message "%s: stall watch unchanged: %s" title why)))))

(defvar drover-stall--unwatched-copies (make-hash-table :test #'eq :weakness 'key)
  "Records whose conversation's choice they do not tell, each mapped to its copy.")

(defun drover-stall--record (record)
  "Return RECORD, or a copy telling its conversation's choice of the watch.
That is its slot `unwatched'.  A copy is made once per record.  For
`drover-stall-function'."
  (let ((unwatched (drover-stall--unwatched-p record)))
    (if (eq unwatched (and (drover-session-unwatched record) t))
        record
      (or (gethash record drover-stall--unwatched-copies)
          (let ((copy (drover-copy-record record)))
            (setf (drover-session-unwatched copy) unwatched)
            (puthash record copy drover-stall--unwatched-copies))))))

;;;; Turns that ended waiting

(defconst drover-stall--version 1
  "Version of the format of the file of what the watch judged.")

(defconst drover-stall--limit 500
  "How many turns judged the file keeps, the newest.")

(defvar drover-stall--turns nil
  "The turns judged, by conversation key, or nil until read.
Each value is a plist of :signature, of the turn's prompt and reply,
:state, :what, what the turn waits on, and :time, when judged.  STATE is
`finished', a long reply no model read, `nothing', one the model read
that waits on nothing, `user', `unknown', `own', `superseded',
`scheduled', `work', `grace', `prompted' or `failed'.")

(defvar drover-stall--waits (make-hash-table :test #'equal)
  "What the ended turns of the sessions followed wait on, by session key.
Each value is (SIGNATURE . WAITS).  WAITS is `work' when the turn waits
on something other than the user and asks them nothing, and `ended' when
it asks the user something, or waits on nothing, or when nothing could
tell.  SIGNATURE is the turn's, or nil when its recap failed.  A session
leaves the table as a turn of its starts.")

(defvar drover-stall--seen-updated (make-hash-table :test #'equal)
  "The time of last activity of each session followed, as last seen, by key.")

(defvar drover-stall--queue (make-hash-table :test #'equal)
  "Sessions whose ended turns are to be judged, their keys mapped to when.")

(defvar drover-stall--queue-timer nil
  "Timer judging the turns due, or nil.")

(defvar drover-stall--asking (make-hash-table :test #'equal)
  "Sessions whose turns are being judged, by key, each to a canceller or t.")

(defvar drover-stall--graces (make-hash-table :test #'equal)
  "Timers waiting for a turn once the work a turn waited on ended, by key.")

(defvar drover-stall--warned nil
  "Non-nil once a failure of the cheap model was told, until one answers.")

(defun drover-stall-file ()
  "Return the file keeping what the watch of stalls judged."
  (expand-file-name "stall.eld" drover-state-directory))

(defun drover-stall--table ()
  "Return the table of the turns judged, read from its file the first time.
A file that does not read is warned of, and written anew."
  (or drover-stall--turns
      (let ((table (make-hash-table :test #'equal)))
        (setq drover-stall--turns table)
        (condition-case err
            (dolist (entry (drover-read-data (drover-stall-file) drover-stall--version :entries))
              (pcase entry
                (`(turn ,(and key (pred drover--notify-key-p)) ,(and signature (pred stringp))
                        ,(and state (pred symbolp)) ,what ,(and time (pred numberp)))
                 (puthash key (list :signature signature :state state
                                    :what (and (stringp what) (drover-bound-line what)) :time time)
                          table))))
          (error (drover-warn "What the watch of stalls judged does not read, and is written anew: %s"
                              (drover-error-message err))))
        table)))

(defun drover-stall--save ()
  "Write the turns judged, the newest."
  (let ((turns nil))
    (maphash (lambda (key entry)
               (push (list 'turn key (plist-get entry :signature) (plist-get entry :state)
                           (plist-get entry :what) (plist-get entry :time))
                     turns))
             (drover-stall--table))
    (condition-case err
        (drover-write-data (drover-stall-file) "Turns the watch of stalls judged"
                           drover-stall--version :entries
                           (seq-take (sort turns :key (lambda (entry) (nth 5 entry)) :reverse t)
                                     drover-stall--limit))
      (error (drover-warn "What the watch of stalls judged was not saved: %s" (drover-error-message err))))))

(defun drover-stall--judge (conversation signature state &optional what)
  "Note the turn SIGNATURE of CONVERSATION stands at STATE, waiting on WHAT."
  (puthash conversation (list :signature signature :state state :what what :time (float-time))
           (drover-stall--table))
  (drover-stall--save))

(defun drover-stall--state (conversation)
  "Return the entry of the turn of CONVERSATION judged last, or nil."
  (gethash conversation (drover-stall--table)))

(defun drover-stall--readable-p (session)
  "Return non-nil when drover can read what a turn of SESSION ended on.
A session of this host's own backends, at the top of its tree, not
archived, whose backend tells recaps."
  (and (drover-own-session-p session)
       (not (drover-session-archived-p session))
       (null (drover-session-parent session))
       (functionp (drover-backend-property session :recap))))

(defun drover-stall--eligible-p (session)
  "Return non-nil when drover may prompt SESSION for a stalled turn.
One it can read, watched, not being wrapped up, whose backend takes
prompts."
  (and (drover-stall--readable-p session)
       (not (drover-stall--unwatched-p session))
       (drover-supports-p session :submit)
       (not (and (fboundp 'drover-wrap-up-under-way-p)
                 (drover-session-engine session)
                 (drover-wrap-up-under-way-p (drover-session-engine session)
                                             (drover-session-engine-id session))))))

(defun drover-stall--shown-p (session)
  "Return non-nil when what SESSION shows follows what its turns wait on.
That is when the user chose that work left running keeps it working,
whether drover watches it for stalls or not."
  (and (drover-background-work-chosen-p session)
       (drover-stall--readable-p session)))

(defun drover-stall--read-p (session)
  "Return non-nil when drover reads the ended turn of SESSION."
  (or (drover-stall--eligible-p session)
      (and (drover-session-background session)
           (drover-stall--shown-p session))))

(defun drover-stall--ended-p (session)
  "Return non-nil when the turn of SESSION ended, waiting on nobody's answer.
Its turn is done or idle, it holds no prompt not taken, and no request
waits for the user."
  (and (memq (drover-session-turn-status session) '(done idle))
       (null (drover-session-requests session))
       (zerop (drover-pending-prompts session))))

(defun drover-stall-background-waited-p (record)
  "Return nil when the ended turn of RECORD waits on other than its work.
For `drover-background-waited-function'."
  (not (eq (cdr (gethash (drover-session-key record) drover-stall--waits)) 'ended)))

(defun drover-stall--stand (key signature waits)
  "Note the ended turn SIGNATURE of the session KEY waits as WAITS tells.
See `drover-stall--waits'.  Its record is taken in again when that
changes what it shows."
  (let ((before (cdr (gethash key drover-stall--waits)))
        (session (drover-index-session key)))
    (puthash key (cons signature waits) drover-stall--waits)
    (when (and session
               (not (eq (eq before 'ended) (eq waits 'ended)))
               (drover-session-background session)
               (drover-background-work-chosen-p session))
      (drover-take-in-again (list key)))))

(defun drover-stall--state-waits (state)
  "Return what a turn judged to stand at STATE waits on, or nil when untold.
See `drover-stall--waits'."
  (pcase state
    ((or 'user 'nothing 'unknown) 'ended)
    ((or 'judged 'work 'grace 'scheduled 'prompted 'failed) 'work)))

(defun drover-stall--turn-started (key)
  "Forget what the turn before waits on, as the session KEY starts another."
  (remhash key drover-stall--waits)
  (when-let* ((cancel (gethash key drover-stall--asking))
              ((functionp cancel)))
    (funcall cancel)
    (remhash key drover-stall--asking)))

(defun drover-stall--note (key session now)
  "Follow SESSION, of KEY, as it stands at NOW, a turn ended judged soon."
  (let ((updated (drover-session-updated session))
        (seen (gethash key drover-stall--seen-updated 'none))
        (conversation (drover--conversation-key session)))
    (puthash key updated drover-stall--seen-updated)
    (cond
     ((not (drover-stall--ended-p session))
      (remhash key drover-stall--queue)
      (when (drover-session-turn-active-p session)
        (drover-stall--turn-started key)
        ;; A turn started: what an earlier one waited on came, or it goes on.
        (when (memq (plist-get (drover-stall--state conversation) :state) '(work grace))
          (drover-stall--cancel-grace conversation)
          (drover-stall--judge conversation (plist-get (drover-stall--state conversation) :signature)
                               'superseded))))
     ((and (eq (plist-get (drover-stall--state conversation) :state) 'work)
           (null (drover-session-background session)))
      (drover-stall--start-grace key conversation))
     ;; Work left running, found after the turn was judged without it, or
     ;; that keeps the session working however long ago the turn ended.
     ((and (drover-session-background session)
           (null (gethash key drover-stall--waits))
           (or (not (eq seen 'none)) (drover-stall--shown-p session)))
      (unless (and (equal seen updated)
                   (or (gethash key drover-stall--queue) (gethash key drover-stall--asking)))
        (drover-stall--schedule key)))
     ((eq seen 'none)
      (when (and drover-stall-catch-up (numberp updated) (< (- now updated) drover-stall-catch-up))
        (drover-stall--schedule key)))
     ((not (equal seen updated))
      (drover-stall--schedule key)))))

(defun drover-stall--schedule (key)
  "Judge the ended turn of the session KEY in `drover-stall-delay' seconds."
  (puthash key (+ (float-time) drover-stall-delay) drover-stall--queue)
  (drover-stall--arm-queue))

(defun drover-stall--arm-queue ()
  "Time the judgment of the next turn due."
  (when (timerp drover-stall--queue-timer)
    (cancel-timer drover-stall--queue-timer)
    (setq drover-stall--queue-timer nil))
  (let ((next nil))
    (maphash (lambda (_ time) (when (or (null next) (< time next)) (setq next time))) drover-stall--queue)
    (when next
      (setq drover-stall--queue-timer
            (run-at-time (max 0 (- next (float-time))) nil #'drover-stall--run-queue)))))

(defun drover-stall--run-queue ()
  "Judge the turns due, from a timer."
  (drover-with-reporting "stall watch"
    (setq drover-stall--queue-timer nil)
    (let ((now (float-time))
          (due nil))
      (maphash (lambda (key time) (when (<= time now) (push key due))) drover-stall--queue)
      (dolist (key due)
        (remhash key drover-stall--queue)
        (if (gethash key drover-stall--asking)
            ;; A turn came and went while the one before is being judged.
            (puthash key (+ now (max 1 drover-stall-delay)) drover-stall--queue)
          (drover-stall--check key))))
    (drover-stall--arm-queue)))

(defun drover-stall--signature (recap)
  "Return what tells the turn RECAP tells apart from the others of its session."
  (secure-hash 'sha1 (concat (or (plist-get recap :prompt) "") "\0" (or (plist-get recap :reply) ""))))

(defun drover-stall--check (key)
  "Judge the ended turn of the session KEY, beginning with its recap."
  (when-let* ((session (drover-index-session key))
              ((drover-stall--read-p session))
              ((drover-stall--ended-p session)))
    (puthash key t drover-stall--asking)
    (drover-recap session (lambda (recap) (drover-stall--recapped key recap)))))

(defun drover-stall--recapped (key recap)
  "Judge the turn of the session KEY its RECAP tells."
  (remhash key drover-stall--asking)
  (when-let* ((session (drover-index-session key))
              ((drover-stall--read-p session))
              ((drover-stall--ended-p session)))
    (if (plist-get recap :failure)
        ;; Shown as it ended, rather than as working for good.
        (when (drover-session-background session)
          (drover-stall--stand key nil 'ended))
      (let* ((conversation (drover--conversation-key session))
             (background (drover-session-background session))
             (signature (drover-stall--signature recap))
             (entry (drover-stall--state conversation))
             (judged (equal (plist-get entry :signature) signature))
             (waits (and judged (drover-stall--state-waits (plist-get entry :state))))
             (reply (string-trim (or (plist-get recap :reply) ""))))
        (cond
         ((and judged (eq (plist-get entry :state) 'work) (null background))
          (drover-stall--start-grace key conversation))
         (waits
          (drover-stall--stand key signature waits))
         ;; Judged once; but what it waits on is read once work is left running.
         ((or (and judged (null background))
              (equal (car (gethash key drover-stall--waits)) signature)))
         ((drover-stall-prompt-p (plist-get recap :prompt))
          (drover-stall--judge conversation signature 'own)
          (when background
            (drover-stall--read-reply key conversation signature recap nil)))
         ((string-empty-p reply)
          (drover-stall--judge conversation signature 'finished)
          ;; A turn ended without a word asks nothing.
          (when background
            (drover-stall--stand key signature 'work)))
         ((and (null background)
               drover-stall-reply-threshold (>= (length reply) drover-stall-reply-threshold))
          (drover-stall--judge conversation signature 'finished))
         (t
          (drover-stall--read-reply key conversation signature recap
                                    (drover-stall--eligible-p session))))))))

(defun drover-stall--read-reply (key conversation signature recap watched)
  "Have the cheap model read the turn SIGNATURE, its final reply whole.
It is the turn RECAP tells, of the session KEY and of CONVERSATION; a
recap tells the first lines alone of a long reply, which asks the user
something at its end.  WATCHED is as `drover-stall--answered' takes it."
  (let ((session (drover-index-session key)))
    (if (not (and session (string-suffix-p "…" (or (plist-get recap :reply) ""))))
        (drover-stall--ask key conversation signature recap watched)
      (puthash key t drover-stall--asking)
      (drover-last-reply
       session
       (lambda (told)
         (remhash key drover-stall--asking)
         (when-let* ((session (drover-index-session key))
                     ((drover-stall--read-p session))
                     ((drover-stall--ended-p session)))
           (drover-stall--ask key conversation signature
                              (if (plist-get told :reply)
                                  (plist-put (copy-sequence recap) :reply (plist-get told :reply))
                                recap)
                              watched)))))))

(defconst drover-stall-instructions
  "An AI coding agent ended its turn with the final message below.  Answer two separate questions about that message; both can be yes.

ASKS: does it want something from its user now?  That is a question, a choice between options, an approval or a permission it asks for, or a step it asks the user to take, such as pressing a button, signing in or running a command.  It counts wherever it stands in the message, and even when the agent's other work goes on meanwhile.  What it says it will ask later does not count, nor does an offer the user may ignore, such as \"tell me if you want the line removed\".

WAITS: does it wait for something other than its user before it goes on?  That is a build, a test run, a CI job, a release, a deployment, a review or a reply from someone else, its subagents, a command running in the background, a timer, or work it says it is doing now.  A message reporting finished work, or giving up, waits on nothing.

Answer with exactly three lines and nothing else:
ASKS: yes or no
WAITS: yes or no
WHAT: what it waits on other than its user, in at most eight words, as a noun phrase such as \"the Drone build of PR 217\", or none"
  "The instructions of the cheap model judging a turn.")

(defun drover-stall--redact (text)
  "Return TEXT with obvious secrets redacted, as summaries redact them."
  (if (fboundp 'drover-summary-redact) (drover-summary-redact text) text))

(defun drover-stall--excerpt (reply)
  "Return REPLY, its middle left out when it is long.
An agent that asks its user something asks it at the end."
  (if (<= (length reply) 2000)
      reply
    (concat (substring reply 0 500) "\n…\n" (substring reply -1500))))

(defun drover-stall-model-input (recap)
  "Return what the cheap model reads of the turn RECAP tells."
  (let ((prompt (drover-bound-text
                 (drover-stall--redact (string-trim (or (plist-get recap :prompt) ""))) 8 600))
        ;; Redacted before it is cut, which could leave half a secret.
        (reply (drover-stall--excerpt
                (drover-stall--redact (string-trim (or (plist-get recap :reply) ""))))))
    (concat (if (string-empty-p (or prompt ""))
                ""
              (concat "The prompt that started the turn:\n" prompt "\n\n"))
            "The agent's final message:\n" reply)))

(defun drover-stall-parse (text)
  "Return what the model's TEXT tells of a turn, or nil when it does not read.
A plist of booleans, :asks, whether it asks its user something, and
:waits, whether it waits on something else, and of :what, that thing, a
line or nil."
  (when (stringp text)
    (let ((case-fold-search t))
      (cl-flet ((told (name)
                  (and (string-match (concat "^[ *]*" name "[ *]*:[ *]*\\(yes\\|no\\)\\b") text)
                       (downcase (match-string 1 text)))))
        (let ((asks (told "ASKS"))
              (waits (told "WAITS"))
              (what (and (string-match "^[ *]*WHAT[ *]*:[ *]*\\(.+\\)$" text)
                         (string-trim (match-string 1 text) "[ \t*\"'`]+" "[ \t*\"'`.]+"))))
          (when (and asks waits)
            (list :asks (equal asks "yes") :waits (equal waits "yes")
                  :what (and what (not (string-empty-p what)) (not (string-equal (downcase what) "none"))
                             (drover-bound-line what 120)))))))))

(defun drover-stall--ask (key conversation signature recap watched)
  "Ask the cheap model whether the turn SIGNATURE of the session KEY waits.
On CONVERSATION's behalf; RECAP tells the turn, and WATCHED is as
`drover-stall--answered' takes it."
  (require 'drover-cheap)
  (let ((settled nil))
    (puthash key
             (drover-cheap-generate
              (drover-stall-model-input recap) drover-stall-instructions
              (lambda (result)
                (drover-with-reporting "stall watch"
                  (unless settled
                    (setq settled t)
                    (remhash key drover-stall--asking)
                    (drover-stall--answered key conversation signature result watched))))
              :timeout drover-stall-model-timeout :attempts 2)
             drover-stall--asking)
    (when settled
      (remhash key drover-stall--asking))))

(defun drover-stall--answered (key conversation signature result watched)
  "Act on what the cheap model told of the turn SIGNATURE of the session KEY.
RESULT is what `drover-cheap-generate' called back with; CONVERSATION
is the session's.  Unless WATCHED, what the turn waits on is for what
the session shows alone: the turn is not judged, nor prompted."
  (let* ((verdict (drover-stall-parse (plist-get result :text)))
         ;; A turn that asks its user something needs them, whatever else it waits on.
         (waits (and (plist-get verdict :waits) (not (plist-get verdict :asks))))
         (session (drover-index-session key)))
    (when (and session (drover-stall--ended-p session))
      (drover-stall--stand key signature (if waits 'work 'ended)))
    (cond
     ((null verdict)
      (unless drover-stall--warned
        (setq drover-stall--warned t)
        (drover-warn "The watch of stalls could not judge a turn: %s"
                     (or (plist-get result :failure) "the model's answer did not read")))
      (when watched
        (drover-stall--judge conversation signature 'unknown)))
     (t
      (setq drover-stall--warned nil)
      (when watched
        (if (not waits)
            (drover-stall--judge conversation signature (if (plist-get verdict :asks) 'user 'nothing))
          (let ((what (or (plist-get verdict :what) "what you started")))
            (drover-stall--judge conversation signature 'judged what)
            (drover-stall--decide key conversation signature what))))))))

(defun drover-stall--scheduled-p (session automations)
  "Return non-nil when a prompt or an automation is to wake SESSION.
A prompt of the queue of scheduled prompts still to go to its
conversation, or one of AUTOMATIONS, active, that it created or that
names it."
  (let ((engine (drover-session-engine session))
        (engine-id (drover-session-engine-id session))
        (id (drover-session-id session)))
    (or (and (require 'drover-schedule nil t)
             (require 'drover-links nil t)
             (progn (ignore-errors (drover-schedule-load)) t)
             (seq-some
              (lambda (job)
                (and (memq (plist-get job :status) '(pending opening waiting sending))
                     (stringp (plist-get job :link))
                     (let ((prefix (concat drover-links-type ":")))
                       (when-let* (((string-prefix-p prefix (plist-get job :link)))
                                   (target (drover-links-parse (string-remove-prefix prefix (plist-get job :link)))))
                         (and (null (plist-get target :host))
                              (eq (plist-get target :engine) engine)
                              (equal (plist-get target :id) engine-id))))))
              (drover-schedule--jobs)))
        (seq-some (lambda (automation)
                    (and (eq (plist-get automation :status) 'active)
                         (or (equal (plist-get automation :session) id)
                             (and engine-id (equal (plist-get automation :session) engine-id))
                             (and engine (eq (plist-get automation :engine) engine)
                                  (equal (plist-get automation :conversation) engine-id))
                             (let ((to (plist-get (plist-get automation :action) :to)))
                               (and (stringp to) (stringp engine-id) (string-search engine-id to))))))
                  automations))))

(defun drover-stall--decide (key conversation signature what)
  "Decide for the session KEY, whose turn SIGNATURE ended waiting on WHAT.
With work left running, wait for it; with nothing scheduled to wake
it, prompt it; else leave it.  CONVERSATION is the session's."
  (when-let* ((session (drover-index-session key)))
    (cond
     ((not (and (drover-stall--eligible-p session) (drover-stall--ended-p session)))
      (drover-stall--judge conversation signature 'superseded what))
     ((drover-session-background session)
      (drover-stall--judge conversation signature 'work what))
     (t
      (cl-flet ((go (automations)
                  (drover-with-reporting "stall watch"
                    (let ((session (drover-index-session key)))
                      (cond
                       ((not (and session (drover-stall--eligible-p session) (drover-stall--ended-p session)
                                  (equal (plist-get (drover-stall--state conversation) :signature) signature))))
                       ((drover-stall--scheduled-p session automations)
                        (drover-stall--judge conversation signature 'scheduled what))
                       (t (drover-stall--prompt key conversation signature what)))))))
        (if (require 'drover-automations nil t)
            (drover-automations-read-fresh (lambda (automations _failure) (go automations)) 30)
          (go nil)))))))

(defun drover-stall--start-grace (key conversation)
  "Wait `drover-stall-grace' seconds for a turn of the session KEY.
The work its turn waited on ended; the harness starts one with its
result.  CONVERSATION is the session's."
  (let ((entry (drover-stall--state conversation)))
    (when (and (eq (plist-get entry :state) 'work) (not (gethash conversation drover-stall--graces)))
      (drover-stall--judge conversation (plist-get entry :signature) 'grace (plist-get entry :what))
      (puthash conversation
               (run-at-time drover-stall-grace nil #'drover-stall--grace-over
                            key conversation (plist-get entry :signature))
               drover-stall--graces))))

(defun drover-stall--cancel-grace (conversation)
  "Stop waiting for a turn of CONVERSATION."
  (when-let* ((timer (gethash conversation drover-stall--graces)))
    (cancel-timer timer)
    (remhash conversation drover-stall--graces)))

(defun drover-stall--grace-over (key conversation signature)
  "Prompt the session KEY unless a turn came since the work it waited on ended.
Its recap must still tell the turn SIGNATURE of CONVERSATION."
  (drover-with-reporting "stall watch"
    (remhash conversation drover-stall--graces)
    (let ((entry (drover-stall--state conversation))
          (session (drover-index-session key)))
      (when (and session (eq (plist-get entry :state) 'grace) (equal (plist-get entry :signature) signature))
        (if (not (and (drover-stall--eligible-p session) (drover-stall--ended-p session)))
            (drover-stall--judge conversation signature 'superseded (plist-get entry :what))
          (drover-recap
           session
           (lambda (recap)
             (if (or (plist-get recap :failure) (not (equal (drover-stall--signature recap) signature)))
                 (drover-stall--judge conversation signature 'superseded (plist-get entry :what))
               (drover-stall--judge conversation signature 'judged (plist-get entry :what))
               (drover-stall--decide key conversation signature (plist-get entry :what))))))))))

(defun drover-stall-prompt (what)
  "Return the prompt waking a session whose turn ended waiting on WHAT."
  (format (concat "Your turn ended waiting on %s and nothing will wake you. Check %s now. "
                  "If it is not done, schedule your next check (drover-schedule, or an automation "
                  "on the event) and say which.")
          what what))

(defun drover-stall-prompt-p (text)
  "Return non-nil when TEXT is drover's prompt waking a stalled session.
See `drover-stall-prompt'.  It tells the session how to work, not what
its work is (see `drover-summary-tool-prompts')."
  (and (stringp text)
       (string-match-p "\\`[ \t\n]*Your turn ended waiting on .* and nothing will wake you\\. Check " text)))

(defun drover-stall--prompt (key conversation signature what)
  "Prompt the session KEY, whose turn SIGNATURE ended waiting on WHAT, once.
Through its backend's :submit, as drover's prompts go.  CONVERSATION is
the session's."
  (when-let* ((session (drover-index-session key))
              (submit (drover-backend-property session :submit)))
    (drover-stall--judge conversation signature 'prompted what)
    (funcall submit session (drover-stall-prompt what)
             #'ignore
             (lambda (message &optional _not-sent)
               (drover-with-reporting "stall watch"
                 (drover-stall--judge conversation signature 'failed what)
                 (drover-warn "%s was not woken for its stalled turn: %s"
                              (drover-bound-line (format "%s" (drover-session-display-title session)) 60)
                              message))))))

;;;; Following sessions

(defun drover-stall--changed ()
  "Follow the sessions that changed, for `drover-changed-hook'."
  (drover-with-reporting "stall watch"
    (let ((now (float-time))
          (all (eq drover-changed-sessions t)))
      (dolist (key (if all
                       (mapcar #'drover-session-key (drover-index-sessions))
                     drover-changed-sessions))
        (let ((session (drover-index-session key)))
          (cond
           ((null session)
            (remhash key drover-stall--seen-updated)
            (remhash key drover-stall--waits))
           ((or (drover-stall--eligible-p session) (drover-stall--shown-p session))
            (drover-stall--note key session now))
           ;; Not followed: the turns it runs meanwhile are not seen.
           (t (remhash key drover-stall--queue)
              (remhash key drover-stall--waits))))))))

(defun drover-stall--stop ()
  "Cancel the timers of the watch and forget what it follows in memory.
What the turns wait on stays, as the watch may start again at once."
  (when (timerp drover-stall--queue-timer)
    (cancel-timer drover-stall--queue-timer))
  (maphash (lambda (_ timer) (cancel-timer timer)) drover-stall--graces)
  (maphash (lambda (_ cancel) (when (functionp cancel) (funcall cancel))) drover-stall--asking)
  (setq drover-stall--queue-timer nil)
  (clrhash drover-stall--graces)
  (clrhash drover-stall--asking)
  (clrhash drover-stall--queue)
  (clrhash drover-stall--seen-updated))

;;;###autoload
(define-minor-mode drover-stall-mode
  "Watch this host's sessions for stalls.
A turn whose short final reply tells it waits on something other than
its user, as the cheap model reads it, is prompted once to check it,
when nothing will wake it: no work it left running, nothing scheduled.
A session its work left running keeps working shows as working only
while its turn waits on that work (see `drover-toggle-background-work').
`drover-toggle-stall-watch' turns the watch off for a conversation."
  :global t
  :group 'drover
  (remove-hook 'drover-changed-hook #'drover-stall--changed)
  (drover-stall--stop)
  (unless (or drover-stall-mode (zerop (hash-table-count drover-stall--waits)))
    (clrhash drover-stall--waits)
    ;; What they decided to show is shown as without them.
    (drover-backend-changed))
  (when drover-stall-mode
    (add-hook 'drover-changed-hook #'drover-stall--changed)
    (drover-stall--table)
    (drover-start)
    (let ((drover-changed-sessions t))
      (drover-stall--changed))))

;; Package reloaders read it: turned on while on, as after drover's
;; files load anew, the mode watches anew, what it judged kept.
(put 'drover-stall-mode 'restart-on-reload t)

(defun drover-stall-unload-function ()
  "Disable `drover-stall-mode' before unloading, and let records be."
  (drover-stall-mode -1)
  (setq drover-stall-function nil
        drover-background-waited-function nil)
  nil)

;; Records tell the choice of their conversation whether the mode runs
;; or not, so that peers show it.
(setq drover-stall-function #'drover-stall--record)

;; Nothing tells while the mode is off: the work then keeps working the
;; sessions chosen.
(setq drover-background-waited-function #'drover-stall-background-waited-p)

;; Reloaded with the mode on, follow anew: what was judged stays.
(when (bound-and-true-p drover-stall-mode)
  (drover-with-reporting "stall watch"
    (drover-stall-mode 1)))

(provide 'drover-stall)
;;; drover-stall.el ends here
