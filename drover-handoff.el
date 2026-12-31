;;; drover-handoff.el --- Handing a piece of a session off to another session  -*- lexical-binding: t; -*-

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

;; A long session collects pieces of work: questions it opened, faults
;; it found, work put off.  A piece goes to a session of its own in one
;; of two ways, and drover writes no Org heading in either.
;;
;; The user writes the prompt.  A prompt quoting a session, sent from
;; drover's prompt to another session, new or not, goes as written.
;; Each session it quotes, other than the one it goes to, is a source:
;; the user is asked, at each such send, whether to tell it
;; (`drover-handoff-sources', `drover-handoff-ask').  A source told has
;; the piece noted in its list of items, by the host keeping the list:
;; the item the piece is about, found by that host's cheap model, else
;; a new one, tells the session that took it
;; (`drover-items-hand-over').  The source's agent is asked nothing:
;; it gets a notice, which starts no turn (`drover-notice').
;;
;; The agent writes the prompt.  In a prompt sent from drover's prompt,
;; a line holding /handoff alone, or /handoff to fork, under a quote, is
;; replaced as the prompt is sent with an instruction, made from
;; `drover-handoff-instruction' (`drover-handoff-expand'): the session's
;; agent writes the first prompt of a new session, starts it, records
;; it on its list and replies with its link.  An agent learns of
;; handing off from that text alone.  `drover-handoff', h on a session,
;; sends it the region quoted, or the line at point, followed by such a
;; line, at once: it asks nothing.  On a session's row in a list, where
;; a region selects sessions and no text is the session's, the piece is
;; the session's last reply, read as its recap reads it and quoted as
;; its own buffer's text is (`drover-handoff-last-reply'); on several
;; rows, each session's, as a job.
;;
;; The prompt of `drover-handoff' goes through the queue of scheduled
;; prompts, as a wrap-up's does: out of every window, never over a
;; draft, and once the session's turn ended when one runs
;; (`drover-handoff-send').  A session of another host gets it through
;; its host, which queues it there.  The prompt telling a session where
;; the items of its list go goes the same way (see `drover-items'),
;; and an item saved for later gets its heading at a place the user
;; chooses, read as Org's refile reads one (`drover-handoff-read-place').
;;
;; The session is not told handed its turn (`drover-note-handed-off'),
;; whose name is older than this file's: the user goes on reading it,
;; and its buffer stays.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'format-spec)
(require 'map)
(require 'drover-core)
(require 'drover-links)
(require 'drover-schedule)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 48))
  (load "drover-core" nil t))

(declare-function drover-remote-schedule-later "drover-remote-schedule"
                  (session when text argument by callback &optional options))
(declare-function drover-remote-handoff-over "drover-remote-handoff" (session piece target callback))
(declare-function drover-task-id-of "drover-task" (session))
(declare-function drover-task-org-marker "drover-task-org" (id &optional visited-only))
(declare-function drover-task-org-copy-p "drover-task-org" (file))
(declare-function drover-task-org-place-id "drover-task-org" (marker))
(declare-function drover-items-hand-over "drover-items" (session piece target callback))
(declare-function drover-prompt-format-context "drover-prompt" (buffer region language))
(declare-function drover-prompt-format-session-quote "drover-prompt" (session text &optional language))
(declare-function drover-prompt--copied-text "drover-prompt" (start end))
(declare-function drover-prompt-language "drover-prompt" (mode))
(declare-function drover-prompt-to-markdown "drover-prompt" (text))
(declare-function org-refile-get-location "org-refile" (&optional prompt default-buffer new-nodes))
(declare-function org-agenda-files "org" (&optional unrestricted archives))
(declare-function org-unescape-code-in-string "org-src" (s))
(declare-function anvil-org--find-allowed-file "ext:anvil-org" (filename))
(defvar org-refile-history)
(defvar org-refile-targets)
(defvar drover-dispatch-quote)

;;;; Options

(defcustom drover-handoff-instruction
  "Hand the piece quoted above off to %m:

1. Write the first prompt of the new session yourself, so that it reads alone for a reader who saw nothing of this conversation: the goal, what is known with paths and links, the decisions already made, the limits, and when it is done.
2. For a fresh session, call `drover-session-create` with that prompt, `directory`, and `agent`.
3. For a fork of this session, call `drover-session-fork` with `agent` and a `prompt` that names the piece.  A fork starts from this whole conversation, so only that prompt tells the fork which piece is its own.  A refused fork ends this hand-off: say so, and start nothing in its place.
4. Choose `agent` yourself: `build` when the research is done and the prompt says what to build, `plan` when design decisions remain.
5. Write no Org heading.  But if the item of the piece in your list has a heading already, start the session from that heading instead: for a fresh session, call `drover-task-start` with the ID of the heading, `repo` or `directory`, and `agent`; for a fork, give the ID of the heading as `task`.
6. Record it on your list with `drover-session-items-set`: the `id` of the item when the list holds the piece, else a new item, with the `key` or the `link` of the new session as `session`.
7. Do not ask the new session to report back.
8. Reply with the link of the new session, the `link` that the tool returned."
  "The instruction a line /handoff of a prompt is replaced with.
A `format-spec' template: %m is the mode, \"a fresh session\", or \"a
fork of this session\" for a line /handoff to fork; %% is a percent
sign.  It tells the agent of the session the prompt goes to how to hand
the piece quoted above the line off to a session of its own (see
`drover-handoff-expand').  The default names no skill and tells every
step: an agent is told nothing of handing off before."
  :type 'string
  :group 'drover)

(defcustom drover-handoff-notice
  "The user handed item %n of this session's list, \"%t\", off to another session: %l.  This notice needs no reply."
  "The notice telling a session that a piece of it went to another session.
A `format-spec' template: %n is the number of the piece's item in the
session's list, %t the item's title, %l the link of the session that
took it, as Org writes one, else its title and key; %% is a percent
sign.  A line or two, worded as a fact: it starts no turn, and asks the
agent nothing (see `drover-notice')."
  :type 'string
  :group 'drover)

(defconst drover-handoff-name-wait 120
  "Seconds a session started for a piece is waited for to tell its conversation.
The session quoted is told the link of the session that took its piece,
which a session just started may not have yet; past that, its key.")

(defconst drover-handoff-origin "hand-off"
  "How the prompts of hand-offs are named in the queue of scheduled prompts.")

(defvar drover-handoff--origins (list drover-handoff-origin)
  "The names of the prompts `drover-handoff-send' queued, forgotten once sent.")

(defvar drover-handoff-place-history nil
  "The places chosen for headings, newest first, as Org's refile names them.
The first is offered as the default of the next place read, for the
items of a list saved for later (see `drover-handoff-read-place').  Kept
from one Emacs session to the next in `drover-state-directory' (see
`drover-handoff-places-file').")

(defconst drover-handoff-place-history-length 30
  "Places `drover-handoff-place-history' keeps at most.")

(defvar drover-handoff-places nil
  "The headings chosen as places, newest first, as plists of :id and :name.
:id is the Org ID of the heading, :name the place as completion names
it.  What this host offers a host that cannot read a place as Org's
refile reads one, such as a phone (see `drover-handoff-note-place').")

(defconst drover-handoff--places-version 1
  "Version of the format of the file of the places chosen for headings.")

(defvar drover-handoff--places-read nil
  "The file of the places chosen last read, or nil before it is.")

(defun drover-handoff-places-file ()
  "Return the file of the places chosen for headings, in the state directory.
It is in `drover-state-directory', and holds both
`drover-handoff-place-history' and `drover-handoff-places', so that the
place chosen last is offered first after a restart too."
  (expand-file-name "handoff-places.eld" drover-state-directory))

(defun drover-handoff--places-load ()
  "Read the places chosen for headings from their file, once per file.
What it holds comes after what was chosen since this Emacs started.  A
file that does not read is told of, and its places are not taken."
  (let ((file (drover-handoff-places-file)))
    (unless (equal drover-handoff--places-read file)
      (setq drover-handoff--places-read file)
      (condition-case err
          (let ((history nil)
                (places nil))
            (dolist (entry (drover-read-data file drover-handoff--places-version :places))
              (let ((name (and (plistp entry) (plist-get entry :name))))
                (when (stringp name)
                  (pcase (plist-get entry :list)
                    ('history (push name history))
                    ('places (when (stringp (plist-get entry :id))
                               (push (list :id (plist-get entry :id) :name name) places)))))))
            (setq drover-handoff-place-history
                  (seq-take (seq-uniq (append drover-handoff-place-history (nreverse history)))
                            drover-handoff-place-history-length)
                  drover-handoff-places
                  (seq-take (seq-uniq (append drover-handoff-places (nreverse places))
                                      (lambda (a b) (equal (plist-get a :id) (plist-get b :id))))
                            drover-handoff-place-history-length)))
        (error (drover-warn "The places chosen for headings were not read from %s: %s"
                            (abbreviate-file-name file) (drover-error-message err)))))))

(defun drover-handoff--places-save ()
  "Write the places chosen for headings to their file, or warn that it cannot."
  (condition-case err
      (drover-write-data (drover-handoff-places-file) "Places chosen for headings" drover-handoff--places-version
                         :places (append (mapcar (lambda (name) (list :list 'history :name name))
                                                 drover-handoff-place-history)
                                         (mapcar (lambda (place)
                                                   (list :list 'places :id (plist-get place :id)
                                                         :name (plist-get place :name)))
                                                 drover-handoff-places)))
    (error (drover-warn "The places chosen for headings were not kept: %s" (drover-error-message err)))))

(defun drover-handoff-note-place (place)
  "Note PLACE, a heading chosen as a place, among `drover-handoff-places'.
PLACE is what `drover-handoff-read-place' returns; the top of a file,
which has no ID, is not noted.  The places are kept in their file."
  (when-let* ((id (plist-get place :id)))
    (drover-handoff--places-load)
    (setq drover-handoff-places
          (seq-take (cons (list :id id :name (plist-get place :name))
                          (seq-remove (lambda (other) (equal (plist-get other :id) id)) drover-handoff-places))
                    drover-handoff-place-history-length))
    (drover-handoff--places-save)))

;;;; Places of headings

(defun drover-handoff--place-buffer (session)
  "Return an Org buffer for the refile targets naming no file, or nil.
`org-refile-targets' may name the current buffer, which must then be
an Org buffer: the buffer of the heading of SESSION's task, else the
current buffer when it is one, else that of the first agenda file."
  (or (when-let* ((id (and session (drover-task-id-of session)))
                  (marker (drover-task-org-marker id)))
        (prog1 (marker-buffer marker) (set-marker marker nil)))
      (and (derived-mode-p 'org-mode) (buffer-file-name) (current-buffer))
      (when-let* ((file (car (ignore-errors (org-agenda-files t))))
                  ((file-readable-p file)))
        (find-file-noselect file t))))

(defun drover-handoff--place-refusal (location by-id)
  "Say why LOCATION, as `org-refile-get-location' returns it, is no place, or nil.
A worktree's copy of a file (see `drover-task-org-copy-p'), or
one Anvil's Org tools do not write (`anvil-org-allowed-files'), unless
BY-ID: the top of a file then, which has no ID."
  (pcase-let ((`(,_ ,file ,_ ,position) location))
    (cond
     ((not (stringp file))
      "Headings are not written in a buffer visiting no file")
     ((drover-task-org-copy-p file)
      (format "%s is a worktree's copy: headings go in the file it copies" (abbreviate-file-name file)))
     ((and by-id (null position))
      "The top of a file has no ID, which another host's agent finds a place by")
     ((and (not by-id) (fboundp 'anvil-org--find-allowed-file)
           (not (ignore-errors (anvil-org--find-allowed-file (expand-file-name file)))))
      (format "Anvil's Org tools do not write %s (see `anvil-org-allowed-files')"
              (abbreviate-file-name file))))))

(defun drover-handoff--place-of (location)
  "Return the place LOCATION, as `org-refile-get-location' returns it, stands for.
See `drover-handoff-read-place'.  A heading without an ID is given one."
  (pcase-let* ((`(,name ,file ,_ ,position) location)
               (file (expand-file-name file))
               (name (string-remove-suffix "/" (substring-no-properties name))))
    (if (null position)
        (list :uri (concat "org-headline://" (string-replace "#" "%23" file))
              :name name :file file)
      (let* ((marker (if (markerp position)
                         position
                       (with-current-buffer (find-file-noselect file t) (copy-marker position))))
             (id (drover-task-org-place-id marker)))
        (list :uri (concat "org-id://" id) :name name :file file :id id)))))

(defun drover-handoff-read-place (prompt &optional session by-id)
  "Read where a heading goes, as Org's refile reads a place; return the place.
PROMPT is the question, without a colon.  The candidates are the
user's refile targets (`org-refile-targets'), with completion, as
`org-refile-get-location' offers them, the place chosen last offered
first (see `drover-handoff-place-history'); no new heading is made.
Targets of the current buffer are those of the heading of SESSION's
task, when it serves one (see `drover-handoff--place-buffer').

The place is a plist: :uri, where Anvil's org-add-todo writes a child
heading, its parent_uri: org-id://ID for a heading, given an ID when it
has none (see `drover-task-org-place-id'), org-headline://FILE for the
top of a file; :name, the place as completion names it; :file; :id,
the heading's.  A place in a file tasks are never written in, one Anvil
does not write, or, with BY-ID, for the agent of another host, which
finds a place by its ID, the top of a file, is refused, and asked again,
saying why; so is the place offered when it is no longer one."
  (require 'org-refile)
  (require 'drover-task)
  (drover-handoff--places-load)
  (let* ((buffer (drover-handoff--place-buffer session))
         (targets (if buffer
                      org-refile-targets
                    (or (seq-filter #'car org-refile-targets)
                        (user-error "No refile targets: `org-refile-targets' names the current buffer alone"))))
         (offered (car drover-handoff-place-history))
         (why nil)
         (place nil))
    (while (not place)
      (let* ((org-refile-targets targets)
             (org-refile-history (if offered
                                     (cons offered (remove offered org-refile-history))
                                   (copy-sequence org-refile-history)))
             (location (condition-case err
                           (org-refile-get-location (if why (format "%s.  %s" why prompt) prompt) buffer nil)
                         (user-error
                          (if (and offered (equal (cadr err) "Invalid target location"))
                              (progn
                                (setq why (format "%s is no longer a place" offered)
                                      drover-handoff-place-history (delete offered drover-handoff-place-history)
                                      offered nil)
                                (drover-handoff--places-save)
                                nil)
                            (signal (car err) (cdr err)))))))
        (when location
          (if-let* ((refusal (drover-handoff--place-refusal location by-id)))
              (setq why refusal)
            (setq place (drover-handoff--place-of location))
            (drover-handoff-note-place place)
            (setq drover-handoff-place-history
                  (seq-take (cons (car location) (delete (car location) drover-handoff-place-history))
                            drover-handoff-place-history-length))
            (drover-handoff--places-save)))))
    place))

;;;; The agent writes the prompt

(defun drover-handoff-mode (fork)
  "Return how a piece goes, as the instruction tells it.
To a fork when FORK is non-nil, else to a fresh session."
  (if fork "a fork of this session" "a fresh session"))

(defun drover-handoff-instruction-text (&optional fork)
  "Return the instruction handing the piece quoted above it off.
To a fork with FORK.  Made from `drover-handoff-instruction'."
  (format-spec drover-handoff-instruction `((?m . ,(drover-handoff-mode fork)))))

(defun drover-handoff-lines-p (text)
  "Return non-nil when a line of TEXT holds /handoff alone, or /handoff to fork.
Whether or not it is one `drover-handoff-expand' replaces."
  (and (stringp text)
       (string-match-p "^[ \t]*/handoff\\(?: to fork\\)?[ \t]*$" text)
       t))

(defun drover-handoff-expand (text)
  "Return TEXT, a prompt, its lines /handoff replaced with their instruction.
As (TEXT REPLACED LEFT).  A line holding /handoff alone, or /handoff to
fork, blanks aside, is replaced with `drover-handoff-instruction-text',
for a fork with the latter, when a quote stands above it, since the
line /handoff before it or the start of TEXT: a fenced block, as the
prompt quotes a buffer once in Markdown, a block of Org, or lines
beginning with >.  REPLACED counts those.  Such a line under no quote
tells no piece: it stays as written, and LEFT counts those.  A line
inside a block quoted, and one holding more than the command, are text,
left as they are."
  (let ((fence nil)
        (block nil)
        (quoted nil)
        (replaced 0)
        (left 0)
        (case-fold-search nil)
        (lines nil))
    (dolist (line (split-string text "\n"))
      (cond
       (fence
        (when (and (string-match "\\`[ \t]*\\(`+\\|~+\\)[ \t]*\\'" line)
                   (eq (aref (match-string 1 line) 0) (car fence))
                   (>= (length (match-string 1 line)) (cdr fence)))
          (setq fence nil
                quoted t))
        (push line lines))
       (block
        (when (let ((case-fold-search t))
                (string-match-p (concat "\\`[ \t]*#\\+end_" (regexp-quote block) "\\(?:[ \t]\\|\\'\\)") line))
          (setq block nil
                quoted t))
        (push line lines))
       ((string-match "\\`[ \t]*\\(`\\{3,\\}\\|~\\{3,\\}\\)" line)
        (setq fence (cons (aref (match-string 1 line) 0) (length (match-string 1 line))))
        (push line lines))
       ((let ((case-fold-search t))
          (string-match "\\`[ \t]*#\\+begin_\\([a-z]+\\)" line))
        (setq block (match-string 1 line))
        (push line lines))
       ((string-match-p "\\`[ \t]*>" line)
        (setq quoted t)
        (push line lines))
       ((string-match "\\`[ \t]*/handoff\\( to fork\\)?[ \t]*\\'" line)
        (if (not quoted)
            (progn (cl-incf left)
                   (push line lines))
          (cl-incf replaced)
          (setq quoted nil)
          (push (drover-handoff-instruction-text (and (match-beginning 1) t)) lines)))
       (t (push line lines))))
    (list (string-join (nreverse lines) "\n") replaced left)))

(defun drover-handoff-expand-sent (text)
  "Return TEXT, a prompt the user sends, with its lines /handoff replaced.
As `drover-handoff-expand' replaces them; a line /handoff under no
quote, left as written, is told of."
  (if (not (drover-handoff-lines-p text))
      text
    (pcase-let ((`(,expanded ,_replaced ,left) (drover-handoff-expand text)))
      (when (> left 0)
        (drover-message "%s under no quote went as written: quote the piece above it"
                        (if (= left 1) "A line /handoff" (format "%d lines /handoff" left))))
      expanded)))

;;;; The user writes the prompt

(defun drover-handoff--same-session-p (a b)
  "Return non-nil when the records A and B are of one session or conversation."
  (or (equal (drover-session-key a) (drover-session-key b))
      (when-let* ((key (drover-session-engine-key a)))
        (equal key (drover-session-engine-key b)))))

(defun drover-handoff--conversation-session (conversation)
  "Return the session drover knows showing CONVERSATION, or nil.
CONVERSATION is a plist of `drover-links-parse'.  One of this host:
live, archived by drover, or among the older and archived ones fetched;
one of another host, a session of that host this host lists."
  (map-let (:engine :id :host) conversation
    (if (and host (not (drover-host-local-p host)))
        (seq-find (lambda (session)
                    (and (drover-session-host session)
                         (or (string-equal-ignore-case (drover-session-host session) host)
                             (string-equal-ignore-case (drover-host-label (drover-session-host session)) host))
                         (eq (drover-session-engine session) engine)
                         (equal (drover-session-engine-id session) id)))
                  (drover-index-sessions))
      (let ((key (cons engine id)))
        (or (drover-find-engine-session engine id)
            (drover-archived-conversation key)
            (seq-find (lambda (session)
                        (and (null (drover-session-host session))
                             (equal (drover-session-engine-key session) key)))
                      (drover-known-sessions nil t)))))))

(defun drover-handoff-quotes (text)
  "Return the pieces of sessions TEXT, a prompt in Org, quotes.
As a list of (CONVERSATION . PIECE), in order: CONVERSATION the plist of
`drover-links-parse' of the session a quote names, PIECE its text.  A
quote is what drover's prompt writes of a session's buffer (see
`drover-prompt-format-context'): a line \"From agent session LINK:\",
then a block of code.  A session quoted on a line telling how it
stands, without text, quotes no piece."
  (let ((quotes nil))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (let ((case-fold-search t))
        (while (re-search-forward
                "^From agent session \\[\\[\\([^]\n]+\\)\\]\\(?:\\[[^]\n]*\\]\\)?\\]:[ \t]*\n[ \t]*#\\+begin_src[^\n]*\n"
                nil t)
          (let* ((target (match-string 1))
                 (start (point))
                 (type (and (string-match "\\`\\([A-Za-z][A-Za-z0-9+.-]*\\):" target) (match-string 1 target)))
                 (path (and type (substring target (1+ (length type)))))
                 (conversation (cond ((equal type drover-links-type) (drover-links-parse path))
                                     ((assoc type drover-links-front-end-types)
                                      (drover-links-parse path (nth 2 (assoc type drover-links-front-end-types)))))))
            (when (re-search-forward "^[ \t]*#\\+end_src[ \t]*$" nil t)
              (let ((piece (string-trim (buffer-substring-no-properties start (match-beginning 0)))))
                (when (and conversation (not (string-empty-p piece)))
                  (require 'org-src)
                  (push (cons conversation (org-unescape-code-in-string piece)) quotes))))))))
    (nreverse quotes)))

(defun drover-handoff-sources (text &optional target)
  "Return the sessions TEXT, a prompt in Org, quotes, other than TARGET.
As a list of (SESSION . PIECE), in the order first quoted: SESSION a
session drover knows, of this host or another, and PIECE what TEXT
quotes of it, several quotes of one session joined, a blank line
between.  TARGET, a session, is where the prompt goes, nil for a
session not started yet: quoting it hands nothing over.  A session
drover does not know is left out."
  (let ((sources nil))
    (pcase-dolist (`(,conversation . ,piece) (drover-handoff-quotes text))
      (when-let* ((session (drover-handoff--conversation-session conversation))
                  ((not (and target (drover-handoff--same-session-p session target)))))
        (if-let* ((known (seq-find (lambda (source) (drover-handoff--same-session-p (car source) session))
                                   sources)))
            (setcdr known (concat (cdr known) "\n\n" piece))
          (push (cons session piece) sources))))
    (nreverse sources)))

(defun drover-handoff-question (source label)
  "Return the question asking whether to tell SOURCE its piece went to LABEL.
SOURCE is the session quoted, LABEL names where the prompt goes."
  (format "Tell %s that the piece quoted from it went to %s? "
          (drover-bound-line (format "%s" (drover-session-display-title source)) 60)
          label))

(defun drover-handoff-ask (sources label)
  "Ask, for each of SOURCES, whether to tell it its piece was handed over.
SOURCES are as `drover-handoff-sources' returns them, LABEL names where
the prompt goes, such as its session's title.  Return those the user
said yes for.  One question a session quoted, in the send command."
  (seq-filter (lambda (source)
                (y-or-n-p (drover-handoff-question (car source) label)))
              sources))

(defun drover-handoff--named (target)
  "Return TARGET as an item keeps the session that took it, or nil.
TARGET is a session, named by its conversation; nil while its engine
does not know the conversation yet.  Or a plist of :conversation, a
plist of `drover-links-parse', and :title, of a session another host
started, which this host may not list yet."
  (if (drover-session-p target)
      (when-let* ((conversation (drover-links-conversation target)))
        (list :engine (plist-get conversation :engine) :id (plist-get conversation :id)
              :host (plist-get conversation :host)
              :title (drover-bound-line (format "%s" (drover-session-display-title target)) 300)))
    (when-let* ((conversation (plist-get target :conversation))
                ((plist-get conversation :engine))
                ((plist-get conversation :id)))
      (let ((host (plist-get conversation :host)))
        (list :engine (plist-get conversation :engine) :id (plist-get conversation :id)
              :host (and host (not (drover-host-local-p host)) host)
              :title (drover-bound-line (plist-get target :title) 300))))))

(defun drover-handoff--when-named (target then)
  "Call THEN with TARGET as an item keeps a session, once it names a conversation.
TARGET is as `drover-handoff--named' takes it.  At once when it does; a
session just started is looked at every second until its engine tells
its conversation, `drover-handoff-name-wait' seconds at most, then named
by its key.  Nothing is waited for."
  (if-let* ((named (drover-handoff--named target)))
      (funcall then named)
    (when (drover-session-p target)
      (let ((key (drover-session-key target))
            (deadline (+ (float-time) drover-handoff-name-wait))
            (timer nil))
        (setq timer
              (run-at-time
               1 1
               (lambda ()
                 (drover-with-reporting "hand-off"
                   (let* ((record (or (drover-index-session key) target))
                          (named (drover-handoff--named record)))
                     (when (or named (> (float-time) deadline))
                       (cancel-timer timer)
                       (funcall then
                                (or named
                                    (list :key key
                                          :title (drover-bound-line
                                                  (format "%s" (drover-session-display-title record)) 300)))))))))))))
  nil)

(defun drover-handoff--named-link (named)
  "Return how a notice names NAMED, the session that took a piece.
Its link, as Org writes one, described by its title; a session whose
conversation is not known, its title and key."
  (let ((title (replace-regexp-in-string "[][\n\r]+" " " (or (plist-get named :title) "a session"))))
    (if (and (plist-get named :engine) (plist-get named :id))
        (format "[[%s][%s]]"
                (drover-links-link (list :engine (plist-get named :engine) :id (plist-get named :id)
                                         :host (plist-get named :host)))
                (drover-bound-line title 80))
      (let ((key (plist-get named :key)))
        (format "\"%s\" (%s/%s)" (drover-bound-line title 80) (car key)
                (if (consp (cdr key)) (format "%s/%s" (cadr key) (cddr key)) (cdr key)))))))

(defun drover-handoff-notice-text (kept named)
  "Return the notice telling a session its piece went to the session NAMED.
KEPT is what `drover-items-hand-over' kept: the number and the title of
the piece's item.  Made from `drover-handoff-notice'."
  (format-spec drover-handoff-notice
               `((?n . ,(plist-get kept :number))
                 (?t . ,(replace-regexp-in-string "\"" "'" (or (plist-get kept :title) "")))
                 (?l . ,(drover-handoff--named-link named)))))

(defun drover-handoff-note (session piece named callback)
  "Note that PIECE, of SESSION of this host, went to the session NAMED.
The piece is noted in SESSION's list, the item it is about telling
NAMED, the session that took it, as an item keeps one (see
`drover-items-hand-over'); then SESSION is given a notice of it, which
starts no turn and asks its agent nothing (see `drover-notice' and
`drover-handoff-notice').  CALLBACK is called once, at once or later,
with what was kept, a plist of :number, :title and :added, or with
\(:failure WHY).  What a host does for its own user, and for a peer
whose user quoted one of its sessions."
  (require 'drover-items)
  (drover-items-hand-over
   session piece named
   (lambda (kept)
     (drover-with-reporting "hand-off"
       (funcall callback
                (if (plist-get kept :failure)
                    kept
                  (condition-case err
                      (progn
                        (drover-notice session (drover-handoff-notice-text kept named))
                        kept)
                    (error (list :failure (or (drover-bound-line (drover-error-message err)) "failed"))))))))))

(defun drover-handoff--tell (source piece named label)
  "Tell SOURCE that PIECE, quoted from it, went to the session NAMED.
LABEL names that session for the user.  A session of this host has it
noted here (see `drover-handoff-note'); one of another host, by its
host, which keeps its list and its notices (see
`drover-remote-handoff-over').  The user is told what was noted, or why
nothing was."
  (let* ((title (drover-bound-line (format "%s" (drover-session-display-title source)) 60))
         (told (lambda (kept)
                 (drover-with-reporting "hand-off"
                   (if-let* ((why (plist-get kept :failure)))
                       (drover-warn "%s is not told its piece went to %s: %s" title label why)
                     (drover-message "%s is told that item %d, %s, went to %s" title
                                     (plist-get kept :number)
                                     (drover-bound-line (or (plist-get kept :title) "") 60) label))))))
    (cond
     ((null (drover-session-host source))
      (drover-handoff-note source piece named told))
     ((not (and (featurep 'drover-remote) (require 'drover-remote-handoff nil t)))
      (funcall told (list :failure (format "it runs on %s, and `drover-remote-mode' is off"
                                           (drover-host-label (drover-session-host source))))))
     (t (drover-remote-handoff-over source piece named told)))))

(defun drover-handoff-over (handed target label)
  "Tell each session of HANDED that its piece went to the session TARGET.
HANDED is a list of (SESSION . PIECE), those of `drover-handoff-ask';
TARGET the session the prompt quoting them went to, or, for a session
another host started that this host may not list yet, a plist of
:conversation and :title (see `drover-handoff--named'); LABEL names it
for the user.  Each source is told once TARGET names its conversation,
which a session just started may take a moment to: nothing is waited
for, and the user is told as each is."
  (when handed
    (if (not (or (drover-session-p target) (drover-handoff--named target)))
        (drover-warn "%s told no conversation: the sessions quoted are not told where their pieces went" label)
      (drover-handoff--when-named
       target
       (lambda (named)
         (dolist (entry handed)
           (drover-with-reporting "hand-off"
             (drover-handoff--tell (car entry) (cdr entry) named label))))))))

;;;; Delivering

(defun drover-handoff--send-here (session text origin)
  "Queue TEXT for SESSION, of this host; return non-nil when it waits for a turn.
Through the queue of scheduled prompts, named ORIGIN, out of every
window: after its turn when one runs, else now, once its buffer takes a
prompt without touching a draft."
  ;; The queue tells what it scheduled, its whole prompt: the command tells the item.
  (let ((inhibit-message t))
    (if (drover-session-turn-open-p session)
        (progn
          (drover-schedule-for-session session "when turn ends" text
                                       (list :hidden t :origin origin))
          t)
      (drover-schedule-deliver (drover-schedule-session-target session) text
                               :hidden t :origin origin)
      nil)))

(defun drover-handoff--send-there (session text origin)
  "Have the host of SESSION, a peer's, give it TEXT; return non-nil when it waits.
Its host queues it, named ORIGIN: after its turn when one runs, else as
it queues a prompt sent, once the session takes one.  A refusal is
warned of once the host answers."
  (let ((title (drover-bound-line (drover-session-display-title session) 80))
        (host (drover-host-label (drover-session-host session))))
    (cl-flet ((refused (why)
                (drover-with-reporting "hand-off"
                  (drover-warn "Could not prompt %s: %s refused its prompt: %s" title host why))))
      (if (drover-session-turn-open-p session)
          (progn
            (unless (featurep 'drover-remote)
              (user-error "%s runs on %s, and `drover-remote-mode' is off" title host))
            (require 'drover-remote-schedule)
            (drover-remote-schedule-later session "when turn ends" text nil origin
                                          (lambda (result)
                                            (when-let* ((why (plist-get result :failure)))
                                              (refused why))))
            t)
        (drover-backend-call session :submit text #'ignore
                             (lambda (&optional why &rest _) (refused (or why "no reason told"))))
        nil))))

(defun drover-handoff-send (session text &optional origin)
  "Give SESSION the prompt TEXT as a hand-off does; return non-nil when it waits.
Through the queue of scheduled prompts, under the name ORIGIN, a string,
`drover-handoff-origin' by default: out of every window, never over a
draft, and once SESSION's turn ended when one runs.  A session of
another host gets it through its host.  The prompt leaves the queue
once sent."
  (let ((origin (or origin drover-handoff-origin)))
    (cl-pushnew origin drover-handoff--origins :test #'equal)
    (if (drover-session-host session)
        (drover-handoff--send-there session text origin)
      (drover-handoff--send-here session text origin))))

(defun drover-handoff--schedule-changed ()
  "Forget the prompts of hand-offs that went.
On `drover-schedule-changed-hook': the list of scheduled prompts keeps
what waits, and what failed, which it sends again."
  (drover-with-reporting "hand-off"
    (dolist (job (seq-filter (lambda (job)
                               (and (member (plist-get job :origin) drover-handoff--origins)
                                    (eq (plist-get job :status) 'sent)))
                             (copy-sequence (drover-schedule--jobs))))
      (drover-schedule-forget (plist-get job :id)))))

(add-hook 'drover-schedule-changed-hook #'drover-handoff--schedule-changed)

;;;; Pieces quoted in prompts scheduled

;; A prompt scheduled that quotes other sessions asks, as a prompt sent
;; does, whether to tell each that its piece went where the prompt
;; goes (`drover-prompt--handed').  The sessions the user said yes for
;; are told once the prompt went, not as it is scheduled: they are kept
;; with it, by their conversations, :handoff of a prompt of this host's
;; queue; for a prompt another host keeps, in a file of this host, until
;; that host tells it went (`drover-handoff--scheduled-there').

(defun drover-handoff-scheduled-sources (handed)
  "Return HANDED, of `drover-handoff-ask', as a prompt scheduled keeps it.
A list of plists of :conversation, the session's, as
`drover-links-conversation' tells it, and :piece; a session whose
conversation is not known yet is left out, as one with nothing to name."
  (seq-keep (lambda (entry)
              (when-let* ((conversation (drover-links-conversation (car entry))))
                (list :conversation conversation :piece (cdr entry))))
            handed))

(defun drover-handoff--scheduled-handed (sources)
  "Return SOURCES, a prompt scheduled keeps, as (SESSION . PIECE) pairs.
As `drover-handoff-scheduled-sources' keeps them.  Those whose session
drover no longer knows are left out, warned of."
  (seq-keep (lambda (source)
              (let ((conversation (plist-get source :conversation)))
                (or (when-let* ((session (and (plistp conversation)
                                              (drover-handoff--conversation-session conversation))))
                      (cons session (plist-get source :piece)))
                    (progn
                      (drover-warn "A session quoted in a prompt scheduled is not told where its piece went: drover knows %s no longer"
                                   (drover-links-link conversation))
                      nil))))
            sources))

(defun drover-handoff--scheduled-over (sources link title)
  "Tell the sessions of SOURCES their pieces went to the session LINK names.
SOURCES as `drover-handoff-scheduled-sources' keeps them; LINK, an
agent-session link, and TITLE are the prompt's session's."
  (when-let* ((handed (drover-handoff--scheduled-handed sources)))
    (let* ((conversation (and (stringp link)
                              (drover-links-parse (string-remove-prefix (concat drover-links-type ":") link))))
           (target (or (and conversation (drover-handoff--conversation-session conversation))
                       (and conversation (list :conversation conversation :title title))))
           (label (drover-bound-line (format "%s" (or title "the session")) 60)))
      (drover-handoff-over handed target label))))

(defun drover-handoff--job-owner (job jobs)
  "Return the prompt among JOBS keeping the hand-off of JOB, sent, or nil.
JOB itself when it keeps one; else the recurring prompt or the watch it
is a copy of, which tells its pieces with its first copy sent."
  (if (plist-get job :handoff)
      job
    (when-let* ((parent (or (plist-get job :recurrence) (plist-get job :watch))))
      (seq-find (lambda (other) (and (equal (plist-get other :id) parent) (plist-get other :handoff)))
                jobs))))

(defun drover-handoff--scheduled-sent ()
  "Tell the sessions quoted in prompts of this host's queue that went.
On `drover-schedule-changed-hook'.  A prompt keeps them until it went,
across restarts, as the queue keeps it."
  (drover-with-reporting "hand-off"
    (let ((jobs (drover-schedule--jobs))
          (told nil))
      (dolist (job jobs)
        (when-let* (((eq (plist-get job :status) 'sent))
                    (owner (drover-handoff--job-owner job jobs)))
          (push (list (plist-get owner :handoff) (plist-get job :link) (plist-get job :title)) told)
          (setf (plist-get owner :handoff) nil)))
      (when told
        (drover-schedule--save)
        (pcase-dolist (`(,sources ,link ,title) (nreverse told))
          (drover-with-reporting "hand-off"
            (drover-handoff--scheduled-over sources link title)))))))

(add-hook 'drover-schedule-changed-hook #'drover-handoff--scheduled-sent)

(defconst drover-handoff--there-version 1
  "Version of the format of the file of the hand-offs another host's prompts make.")

(defvar drover-handoff--there nil
  "The hand-offs of prompts scheduled on other hosts, not sent yet, or `unread'.
Each a plist of :host, the peer's name, :id, the prompt's identifier
there, :sources, as `drover-handoff-scheduled-sources' keeps them, :link
and :title, its session's.  Kept in `drover-handoff-there-file'.")

(defvar drover-handoff--there-read nil
  "The file `drover-handoff--there' was read from, or nil.")

(defun drover-handoff-there-file ()
  "Return the file of the hand-offs of prompts other hosts keep.
It is in `drover-state-directory'."
  (expand-file-name "handoff-scheduled.eld" drover-state-directory))

(defun drover-handoff--there ()
  "Return the hand-offs of prompts other hosts keep, read from their file once."
  (let ((file (drover-handoff-there-file)))
    (unless (equal drover-handoff--there-read file)
      (setq drover-handoff--there-read file
            drover-handoff--there
            (condition-case err
                (seq-filter (lambda (entry)
                              (and (plistp entry) (stringp (plist-get entry :host)) (stringp (plist-get entry :id))
                                   (proper-list-p (plist-get entry :sources))))
                            (drover-read-data file drover-handoff--there-version :handoffs))
              (error (drover-warn "The hand-offs of prompts other hosts keep were not read: %s"
                                  (drover-error-message err))
                     nil))))
    drover-handoff--there))

(defun drover-handoff--there-save (entries)
  "Keep ENTRIES as the hand-offs of prompts other hosts keep; write their file."
  (setq drover-handoff--there entries)
  (condition-case err
      (if entries
          (drover-write-data (drover-handoff-there-file) "Hand-offs of prompts scheduled on other hosts"
                             drover-handoff--there-version :handoffs entries)
        ;; None waits: nothing to load drover-handoff for at the next start.
        (when (file-exists-p (drover-handoff-there-file))
          (delete-file (drover-handoff-there-file))))
    (error (drover-warn "The hand-offs of prompts other hosts keep were not kept: %s" (drover-error-message err)))))

(declare-function drover-remote-schedule-views "drover-remote-schedule" ())
(declare-function drover-remote-schedule-follow "drover-remote-schedule" (peer &optional how))
(declare-function drover-remote--peer "drover-remote" (name))

(defun drover-handoff-scheduled-there (view sources &optional target)
  "Tell SOURCES their pieces went once VIEW, a prompt another host keeps, went.
VIEW is that prompt, as `drover-schedule-view' describes it, with its
:host and :id; SOURCES as `drover-handoff-scheduled-sources' keeps
them; TARGET, the session it goes to, when known.  The session that
took the pieces is named by TARGET's conversation, its host with it,
else by VIEW's link, which names its host as it arrives (see
`drover-remote-schedule--link').  That host's queue is followed
meanwhile (see `drover-remote-schedule-follow')."
  (when (and sources (plist-get view :host) (plist-get view :id))
    (drover-handoff--there-save
     (append (drover-handoff--there)
             (list (list :host (plist-get view :host) :id (plist-get view :id) :sources sources
                         :link (or (when-let* ((conversation (and target (drover-links-conversation target))))
                                     (drover-links-link conversation))
                                   (plist-get view :link))
                         :title (plist-get view :title)))))
    (when-let* ((peer (and (fboundp 'drover-remote--peer) (drover-remote--peer (plist-get view :host)))))
      (drover-remote-schedule-follow peer))))

(defun drover-handoff--there-wanted-p ()
  "Return non-nil while a prompt another host keeps waits to tell its pieces.
For `drover-remote-schedule-wanted-functions': its host's queue is then
followed."
  (and (drover-handoff--there) t))

(defun drover-handoff--there-told (name)
  "Tell the sessions quoted in the prompts the peer NAME told went.
For `drover-remote-schedule-told-functions'.  A prompt it tells gone
or cancelled tells nothing."
  (drover-with-reporting "hand-off"
    (when-let* ((entries (seq-filter (lambda (entry) (equal (plist-get entry :host) name))
                                     (drover-handoff--there))))
      (let ((views (seq-filter (lambda (view) (equal (plist-get view :host) name))
                               (drover-remote-schedule-views)))
            (done nil))
        (dolist (entry entries)
          (let ((view (seq-find (lambda (view) (equal (plist-get view :id) (plist-get entry :id))) views)))
            (pcase (and view (plist-get view :status))
              ('sent (push (cons entry t) done))
              ((or 'cancelled 'nil) (push (cons entry nil) done)))))
        (when done
          (drover-handoff--there-save (seq-remove (lambda (entry) (assq entry done)) (drover-handoff--there)))
          (pcase-dolist (`(,entry . ,sent) (nreverse done))
            (when sent
              (drover-with-reporting "hand-off"
                (drover-handoff--scheduled-over (plist-get entry :sources) (plist-get entry :link)
                                                (plist-get entry :title))))))))))

(add-hook 'drover-remote-schedule-wanted-functions #'drover-handoff--there-wanted-p)
(add-hook 'drover-remote-schedule-told-functions #'drover-handoff--there-told)

;;;; The command

(defun drover-handoff-quote-here ()
  "Return the context at point quoted as drover's prompt quotes it, or nil.
In Markdown, as a prompt sends it: the active region, which ends, else
the line at point, in a block of code under a line naming the buffer,
its session's link in a session's own buffer (see
`drover-prompt-format-context').  Nil when that is blank."
  (require 'drover-prompt)
  (let ((text (if (use-region-p)
                  (prog1 (drover-prompt--copied-text (region-beginning) (region-end))
                    (deactivate-mark))
                (drover-prompt--copied-text (pos-bol) (pos-eol)))))
    (unless (string-blank-p text)
      (string-trim (drover-prompt-to-markdown
                    (drover-prompt-format-context (current-buffer) text (drover-prompt-language major-mode)))))))

(defun drover-handoff--fenced (text)
  "Return TEXT in a fenced block, its fence longer than any run of backticks in it."
  (let ((length 3)
        (start 0))
    (while (string-match "`+" text start)
      (setq length (max length (1+ (- (match-end 0) (match-beginning 0))))
            start (match-end 0)))
    (let ((fence (make-string length ?`)))
      (concat fence "\n" (string-trim text "[\n\r]+" "[ \t\n\r]+") "\n" fence))))

(defun drover-handoff--takes-prompts-p (session)
  "Return non-nil when SESSION takes the prompts drover submits, as a hand-off's."
  (drover-supports-p session :submit))

(defun drover-handoff--read ()
  "Return the arguments of `drover-handoff', read where the user is.
Nothing is asked.  In a session's buffer, the session is its own, the
piece the region or the line there.  In a list, where a region selects
sessions, the sessions are those selected that take a prompt, else the
one at point, and the piece is nil, the last reply of each; unless the
dispatch menu, acting on that list from another buffer, quoted a piece
there (`drover-dispatch-quote'), which is of one session.  A prefix
argument asks for a fork."
  (let ((fork (and current-prefix-arg t))
        (quoted (bound-and-true-p drover-dispatch-quote)))
    (if (and (drover-session-list-p) (not quoted))
        (list (drover--selected-for nil #'drover-handoff--takes-prompts-p "takes a prompt from drover")
              nil fork)
      (let* ((sessions (drover-selected-sessions))
             (session (if (cdr sessions)
                          (user-error "A hand-off of a piece is of one session: %d are selected" (length sessions))
                        (car sessions)))
             (piece (or quoted (drover-handoff-quote-here))))
        (unless piece
          (user-error "No piece to hand off: the line at point is blank"))
        (list session piece fork)))))

(defun drover-handoff--ask (session piece fork)
  "Send SESSION the prompt handing PIECE off; return non-nil when it waits.
PIECE is a quote in Markdown, or a text, which is quoted in a block; a
line /handoff follows it, /handoff to fork with FORK, replaced with its
instruction (see `drover-handoff-expand').  It goes as
`drover-handoff-send' sends a prompt."
  (let* ((line (if fork "/handoff to fork" "/handoff"))
         (expanded (drover-handoff-expand (concat piece "\n\n" line)))
         ;; A text that is no quote is quoted in a block.
         (expanded (if (= (nth 1 expanded) 1)
                       expanded
                     (drover-handoff-expand (concat (drover-handoff--fenced piece) "\n\n" line)))))
    (drover-handoff-send session (car expanded))))

(defun drover-handoff--fork-refusal (session fork)
  "Say why SESSION cannot be forked for a piece, or nil when it can.
Nil without FORK.  A session of this host whose harness cannot fork is
refused here, the harness named; one of another host, by its host."
  (and fork (not (drover-session-host session))
       (drover-fork-refusal session)))

;;;; The last reply of a session

(defun drover-handoff-reply-quote (session told)
  "Return the last reply of SESSION quoted as drover's prompt quotes its text.
TOLD is what `drover-last-reply' told of it.  In Markdown, as a prompt
sends it: a line naming SESSION by its link, then the reply in a block
of code, as a region of the buffer of SESSION is quoted (see
`drover-prompt-format-session-quote').  A reply cut to its bound is
followed by a line saying so, with how many of its characters the quote
holds when that is known."
  (require 'drover-prompt)
  (let* ((reply (plist-get told :reply))
         (quoted (string-trim (drover-prompt-to-markdown (drover-prompt-format-session-quote session reply))))
         (whole (plist-get told :length)))
    (cond
     (whole
      (format "%s\n\nThe quote above is cut: it holds the first %d of the %d characters of the reply."
              quoted (length reply) whole))
     ((plist-get told :cut)
      (concat quoted "\n\nThe quote above is cut: it holds the first lines of the reply."))
     (t quoted))))

(defun drover-handoff-reply (session fork then else)
  "Have SESSION hand its last reply off, then call THEN, or ELSE when it cannot.
The reply is read as `drover-last-reply' reads it, whole up to
`drover-reply-limit' characters, quoted (see
`drover-handoff-reply-quote') and sent with a line /handoff, /handoff to
fork with FORK, as `drover-handoff' sends a piece.  THEN gets WAITS,
non-nil when the prompt waits for a turn to end, and what was told of
the reply; ELSE a line telling why nothing was sent: SESSION takes no
prompt from drover, cannot be forked, replied nothing yet, or its reply
was not read.  Either is called once, possibly before this returns;
nothing is waited for."
  (if-let* ((why (cond ((not (drover-handoff--takes-prompts-p session))
                        (format "its harness, %s, takes no prompt from drover"
                                (drover-harness-name (drover-session-harness session))))
                       ((when-let* ((why (drover-handoff--fork-refusal session fork)))
                          (format "it cannot be forked: %s" why))))))
      (funcall else why)
    (drover-last-reply
     session
     (lambda (told)
       (cond
        ((plist-get told :failure)
         (funcall else (format "its last reply was not read: %s" (plist-get told :failure))))
        ((null (plist-get told :reply))
         (funcall else "it has no reply yet"))
        (t
         (pcase (condition-case err
                    (list (drover-handoff--ask session (drover-handoff-reply-quote session told) fork))
                  (error (drover-error-message err)))
           ((and (pred stringp) why) (funcall else why))
           (`(,waits) (funcall then waits told))))))
     drover-reply-limit)))

;;;###autoload
(defun drover-handoff-last-reply (sessions &optional fork)
  "Have each of SESSIONS hand its last reply off to a session of its own.
SESSIONS is a session or a list.  Each is sent its last reply, what its
agent said last to the user, as the recap of its last turn reads it,
quoted as drover's prompt quotes a text of the session, a line naming
it by its link then the reply in a block, followed by a line /handoff,
which the instruction of `drover-handoff-instruction' replaces: its
agent writes the first prompt of a fresh session, starts it, records it
on its list and replies with its link.  With FORK non-nil, the line is
/handoff to fork.  A reply longer than `drover-reply-limit' characters
is cut there, and a line under the quote says so.  The prompt goes as
`drover-handoff' sends one; a session of another host has its reply
read from its host, and gets its prompt through it.

A session that replied nothing yet is refused, said so, and so is one
whose harness takes no prompt from drover, or cannot fork when FORK.
Of several sessions, each is done whatever happens to the others, as a
job, as the other actions on several sessions are, which reports once
with those refused.

Interactively, SESSIONS are the selected sessions that take a prompt,
or the session at point (see `drover--selected-for'); a prefix argument
asks for a fork.  It is what `drover-handoff' does on the rows of a
list."
  (interactive (list (drover--selected-for nil #'drover-handoff--takes-prompts-p "takes a prompt from drover")
                     (and current-prefix-arg t)))
  (drover-start)
  (if (not (drover-session-p sessions))
      (drover--act sessions #'ignore "Asked for a hand-off of the last reply of %s"
                   :verb "Handing off the last reply of"
                   :step (lambda (session settle)
                           (drover-handoff-reply session fork
                                                 (lambda (&rest _) (funcall settle t))
                                                 (lambda (why) (funcall settle nil why))))
                   ;; Its reply is read, from a service or another host, then its prompt goes.
                   :kind (lambda (_session) 'confirmed))
    (let ((title (drover-bound-line (drover-session-display-title sessions) 80))
          (returned nil)
          (refused nil))
      (drover-handoff-reply
       sessions fork
       (lambda (waits told)
         (drover-message "%s is asked to hand its last reply off to %s%s: %s" title (drover-handoff-mode fork)
                         (if waits ", once its turn ends" "")
                         (drover-bound-line (replace-regexp-in-string "[\n\r]+" " " (plist-get told :reply)) 120)))
       (lambda (why)
         ;; Told in the command when it is known there, else as what went wrong since.
         (if returned
             (drover-warn "%s is not asked to hand its last reply off: %s" title why)
           (setq refused why))))
      (setq returned t)
      (when refused
        (user-error "%s is not asked to hand its last reply off: %s" title refused)))))

;;;###autoload
(defun drover-handoff (session &optional piece fork)
  "Have SESSION hand PIECE, a piece of its work, off to a session of its own.
Without PIECE, the piece is the last reply of SESSION, a session or a
list of sessions, each handing off its own (see
`drover-handoff-last-reply').  SESSION is sent PIECE, a quote in
Markdown, or a text, which is quoted
in a block, followed by a line /handoff, which the instruction of
`drover-handoff-instruction' replaces (see `drover-handoff-expand'): its
agent writes the first prompt of a fresh session, starts it, records it
on its list and replies with its link.  With FORK non-nil, the line is
/handoff to fork, and the agent forks SESSION for the piece instead; a
session of this host whose harness cannot fork is refused here, the
harness named, and nothing is sent.  Drover writes no Org heading, and
asks nothing.

The prompt goes as a wrap-up's does, through the queue of scheduled
prompts: out of every window, never over a draft, and once SESSION's
turn ended when one runs.  A session of another host gets it through
its host.

Interactively, SESSION is the session at point, in its own buffer or,
from the dispatch menu acting on a list beside, in that list; PIECE the
active region, else the line at point, quoted as drover's prompt quotes
it, of the buffer the command or the menu was called from.  In a list
itself, a region selects sessions, and no text there is a session's:
the piece is the last reply of the session at point, or of each
session selected.  A prefix argument asks for a fork."
  (interactive (drover-handoff--read))
  (drover-start)
  (if (null piece)
      (drover-handoff-last-reply session fork)
    (let* ((piece (and (stringp piece) (string-trim (substring-no-properties piece))))
           (title (drover-bound-line (drover-session-display-title session) 80)))
      (when (or (null piece) (string-empty-p piece))
        (user-error "No piece to hand off"))
      (when-let* ((why (drover-handoff--fork-refusal session fork)))
        (user-error "%s cannot be forked: %s" title why))
      (let ((waits (drover-handoff--ask session piece fork)))
        (drover-message "%s is asked to hand off to %s%s: %s" title (drover-handoff-mode fork)
                        (if waits ", once its turn ends" "")
                        (drover-bound-line (replace-regexp-in-string "[\n\r]+" " " piece) 120))))))

(defun drover-handoff-unload-function ()
  "Stop following the prompts of hand-offs; those queued stay in the queue."
  (remove-hook 'drover-schedule-changed-hook #'drover-handoff--schedule-changed)
  nil)

(provide 'drover-handoff)
;;; drover-handoff.el ends here
