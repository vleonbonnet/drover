;;; drover-items.el --- The items a session opened, and where each goes  -*- lexical-binding: t; -*-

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

;; A long session collects items: actions, decisions, follow-ups.  Its
;; agent hands their list to drover, through the tool
;; drover-session-items-set of `drover-anvil', rather than print it in
;; the conversation, which a compaction may lose: drover keeps it for
;; the session's conversation in `drover-items-file', written as it
;; changes, so that it survives a restart or a crash of Emacs.  A list
;; holds every item its agent gave, however many, and is kept as long
;; as its session: it goes when the session is deleted, or once it has
;; been archived for `drover-items-archived-days' days.  Each
;; item has a number that stays, a title, a status, a link, a next
;; step, a note, the Org heading it may have, the session that took it,
;; and where the user wants it to go: kept in the session, run in a
;; subagent of the session, given to a new session, to a fork of the
;; session, or saved for later.  Every item stays in its session until
;; the user says otherwise: an agent proposes nothing.  An item with a
;; heading takes its status from the heading (see
;; `drover-task-org-status'), and tells the sessions serving it, those
;; archived since too; an item without one tells the session that took
;; it, with its status.
;;
;; `drover-items', * on a session, toggles the side list of items: a
;; side window on the side opposite to the sidebar's, in the sidebar's
;; look (see `drover-list-sidebar-look'), an item a line, icons telling
;; where it goes, its status and the sessions serving its heading.  It
;; shows the list of the session the user is on, and follows as that
;; changes (`drover-items--follow').  Left and right change where the
;; item at point goes; C-c C-c applies the choices: where the heading
;; of each item saved for later goes is asked, as Org's refile asks a
;; place (`drover-handoff-read-place'), then one prompt tells the
;; session's agent where each item goes (`drover-items-prompt'), as the
;; prompt of a hand-off goes (`drover-handoff-send').  The agent starts
;; the sessions, from prompts it writes, and writes the headings of the
;; items saved: drover writes no heading.
;;
;; A piece of a session the user quotes in a prompt sent to another
;; session may be noted in its list (`drover-items-hand-over'): the item
;; it is about, found by the host's cheap model, else a new one, tells
;; the session that took it.
;;
;; The list of a session of another host is its host's to keep.  This
;; host reads it from there and shows it as its own, asks that host for
;; each change, where an item goes and the choices applied, and is told
;; as it changes there (see `drover-remote-items').  It is kept here by
;; the session's own key, in memory, as its host told it last: each
;; item with the status, the heading and the sessions its host found.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'format-spec)
(require 'map)
(require 'org)
(require 'ol)
(require 'magit-section)
(require 'drover-core)
(require 'drover-ui)
(require 'drover-sections)
(require 'drover-links)
(require 'drover-list)
(require 'drover-task)
(require 'drover-task-org)
(require 'drover-handoff)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 53))
  (load "drover-core" nil t))

(declare-function drover-remote-items-list "drover-remote-items" (key))
(declare-function drover-remote-items-state "drover-remote-items" (session))
(declare-function drover-remote-items-key-state "drover-remote-items" (key))
(declare-function drover-remote-items-read-key "drover-remote-items" (key &optional callback wait))
(declare-function drover-remote-items-want "drover-remote-items" (key))
(declare-function drover-remote-items-keep-fresh "drover-remote-items" (key))
(declare-function drover-remote-items-refusal "drover-remote-items" (session &optional action))
(declare-function drover-remote-items-set-goes "drover-remote-items" (session number goes))
(declare-function drover-remote-items-apply "drover-remote-items" (session places callback))
(declare-function drover-prompt--chosen-target "drover-prompt" (&optional buffer))
(declare-function drover-cheap-generate "drover-cheap" (prompt system callback &rest keys))
(declare-function drover-read-session "drover-attention" (prompt sessions))

;;;; Options

(defcustom drover-items-prompt
  "I chose where these items of the list of this session go:

%i

An item that goes to a subagent:

1. Run the item in a subagent that you start and manage yourself.  Write no Org heading for it.
2. Brief the subagent so that the brief reads alone.
3. Answer the questions of the subagent yourself.
4. Report the result of the subagent in this session.
5. Update the status of the item with `drover-session-items-set`.

An item that goes to a new session or to a fork:

1. Write the first prompt of its session yourself, so that it reads alone for a reader who saw nothing of this conversation: the goal, what is known with paths and links, the decisions already made, the limits, and when it is done.
2. For a new session, call `drover-session-create` with that prompt, `directory`, and `agent`.
3. For a fork, call `drover-session-fork` with `agent` and a `prompt` that names the item.  A fork starts from this whole conversation, so only that prompt tells the fork which item is its own.  A refused fork ends that item: say so, and start nothing in its place.
4. Choose `agent` yourself: `build` when the research is done and the prompt says what to build, `plan` when design decisions remain.
5. Write no Org heading.  An item that has a heading keeps it, and starts from it: for a new session, call `drover-task-start` with the ID of the heading, `repo` or `directory`, and `agent`, instead of `drover-session-create`; for a fork, give the ID of the heading as `task`.
6. Do not ask the session to report back.
7. Record the session on its item: call `drover-session-items-set` with the `id`, `title` and `status` of the item, and the `key` or the `link` of the session as `session`.

An item saved for later:

1. Write its Org heading with `org-add-todo`, with the place given as its `parent_uri`.  The tool gives the heading its ID.
2. Write the body of the heading as a brief that reads alone, for a reader who saw nothing of this conversation.  The brief holds the goal, what is known with paths and links, the decisions already made, the limits, and when the item is done.
3. Start nothing.
4. Record the heading on its item: call `drover-session-items-set` with the `id`, `title` and `status` of the item, and its `heading`.

Done when each item has its session or its heading, or its subagent ran, and your reply holds the link of each new session, the `link` that the tool returned, and of each heading written, `[[id:ID][title]]`."
  "The prompt telling a session where the items of its list go.
A `format-spec' template: %i is the items leaving the session, a line
each, telling where it goes, the heading it has, and, for an item saved
for later, where its heading goes, as Anvil's org-add-todo takes a
place (see `drover-items-apply'); %% is a percent sign.  The default
names no skill and tells every step: the agent is told nothing of where
items go before.  An item going to a new session or a fork gets no
heading: its session starts from a prompt the agent writes, or from the
heading the item has, and reports to nobody."
  :type 'string
  :group 'drover)

(defcustom drover-items-work-through-prompts '("/threads" "/turns")
  "The prompts `drover-items-work-through' sends a session, in order.
The first has its agent hand drover the session's list of items, the
next have it work through them; each goes once the turn the one before
it starts ended.  A prompt beginning with a command of the session runs
it, as typed.  By default the user's commands: /threads lists the
items, /turns works through them, one a turn."
  :type '(repeat string)
  :group 'drover)

(defcustom drover-items-list-commands '("/threads")
  "Commands whose turn shows a session's list of items in its view.
Each is a command's name as typed, such as \"/threads\".  A turn begun
by one of them, with arguments or not, shows the list under its last
call of drover-session-items-set, whatever items that call gave.  Any
other call shows the list only when it gives it as a whole (see
`drover-items-given-whole-p').  By default the user's command that has
a session list its items, the first of `drover-items-work-through-prompts'."
  :type '(repeat string)
  :group 'drover)

(defcustom drover-items-destination-icons
  '((keep . "\U000F07D9")               ; nf-md-map_marker_outline
    (subagent . "\U000F167A")           ; nf-md-robot_outline
    (session . "\U000F1412")            ; nf-md-chat_plus_outline
    (fork . "\U000F04C1")               ; nf-md-source_fork
    (save . "\U000F00C3")               ; nf-md-bookmark_outline
    (taken . "\U000F0EDE"))             ; nf-md-chat_outline
  "Icon of each place an item of a session's list may go.
An alist (DESTINATION . ICON), DESTINATION one of
`drover-items-destinations': the item stays in its session (`keep'),
runs in a subagent of it, goes to a new session, to a fork of the
session, or is saved for later; or `taken', for an item another session
took, which nobody chooses (see `drover-items-goes'), drawn as `session'
when it has no icon.  The side list of items shows it after the status
of an item that leaves, in `opencode-setting-chosen' while the session
is still to be told, else in `opencode-setting-inherited'.  Nerd Font
icons by default; any short strings will do."
  :type '(alist :key-type symbol :value-type string)
  :group 'drover)

(defcustom drover-items-status-icons
  '((open . "\U000F0054")               ; nf-md-arrow_right
    (blocked . "\uf071")                ; nf-fa-warning
    (scheduled . "\U000F0954")          ; nf-md-clock_outline
    (done . "\U000F05E0")               ; nf-md-check_circle
    (decided . "\U000F05E0"))           ; nf-md-check_circle
  "Icon of each status of an item of a session's list.
An alist (STATUS . ICON), STATUS one of `drover-items-statuses'.  The
side list of items shows it first on a line, in the face of the status
\(`drover-items-open', `drover-items-blocked', `drover-items-scheduled',
`drover-items-done', `drover-items-decided'), and the table of a list
before the status in a word (see `drover-items-table'), wherever the
table shows, in that face where Emacs draws it.  An item done and one
decided share an icon and, by default, a colour: the word in the table,
and the details in the side list, tell them apart.  Nerd Font icons by
default; any short strings will do."
  :type '(alist :key-type symbol :value-type string)
  :group 'drover)

(defface drover-items-open '((t :inherit warning :weight normal))
  "Face of the status of an item open: the theme's colour of a warning.
Of its icon wherever drover draws it in Emacs, the side list of items
and the table of a session's buffer, and of its word in the details."
  :group 'drover-faces)

(defface drover-items-blocked '((t :inherit error :weight normal))
  "Face of the status of an item blocked: the theme's colour of an error.
See `drover-items-open'."
  :group 'drover-faces)

(defface drover-items-scheduled '((t :inherit success :weight normal))
  "Face of the status of an item scheduled: the theme's colour of a success.
See `drover-items-open'."
  :group 'drover-faces)

(defface drover-items-done '((t :inherit success :weight normal))
  "Face of the status of an item done: the theme's colour of a success.
See `drover-items-open'."
  :group 'drover-faces)

(defface drover-items-decided '((t :inherit success :weight normal))
  "Face of the status of an item decided: the theme's colour of a success.
See `drover-items-open'."
  :group 'drover-faces)

(defconst drover-items-statuses '(open blocked scheduled done decided)
  "The statuses of items.")

(defconst drover-items-closed-statuses '(done decided)
  "The statuses of items that go nowhere.")

(defconst drover-items-destinations '(keep subagent session fork save)
  "Where an item may go, in the order the keys step through them.
It stays in its session, runs in a subagent of it, goes to a new
session, to a fork of the session, or is saved for later.")

(defconst drover-items--destination-labels
  '((keep . "here") (subagent . "subagent") (session . "new session") (fork . "fork") (save . "later")
    (taken . "another session"))
  "How the side list names where an item goes.")

(defconst drover-items-buffer-name "*drover items*"
  "Name of the buffer of the side list of items, which `drover-items' shows.")

(defconst drover-items-archived-fetch-age 300
  "Seconds the archived sessions fetched serve the lists of items as they are.
A list whose items have headings tells the sessions serving them, those
archived too: they are fetched again from each backend whose last fetch
started longer ago (see `drover-keep-fetched').")

(defcustom drover-items-archived-days 90
  "Days a session stays archived before the list of its items is let go.
A list is kept as long as its session.  It goes when the session is
deleted for good, and once the session has been archived for this many
days, counted from the archive, or from the last change of the list
when that is later.  Nil keeps the lists of archived sessions for good.
A list whose session drover does not find is kept: a conversation that
was closed and that no backend told of yet is no session deleted.  See
`drover-items-sweep'."
  :type '(choice (const :tag "Keep them for good" nil) (natnum :tag "Days"))
  :group 'drover)

(defvar drover-items-sweep-delay 300
  "Seconds after the lists are read before those to let go are first looked for.
The backends have told their sessions by then.")

(defvar drover-items-sweep-interval 86400
  "Seconds between two looks for the lists to let go.")

(defconst drover-items-sweep-wait 60
  "Seconds at most a look for the lists to let go waits for archived sessions.
Those it has fetched, of the backends that archive sessions themselves.")

(defconst drover-items-title-limit 200
  "Characters at most of an item's title.")

(defconst drover-items-next-limit 300
  "Characters at most of an item's next step.")

(defconst drover-items-note-lines 20
  "Lines at most of an item's note.")

(defconst drover-items-note-limit 2000
  "Characters at most of an item's note.")

(defconst drover-items-link-limit 1000
  "Characters at most of the target of an item's link.")

(defconst drover-items-handed-title-limit 80
  "Characters at most of the title of an item made of a piece handed over.
Its title is the first line of the piece (see `drover-items-hand-over').")

(defconst drover-items-piece-limit 4000
  "Characters at most of a piece handed over that the cheap model reads.")

(defconst drover-items-match-timeout 60
  "Seconds the cheap model has to tell the item a piece handed over is about.
Past them, the piece becomes an item of its own.")

(defconst drover-items-origin "session items"
  "How the prompts telling where items go are named in the queue of prompts.")

(defconst drover-items--version 1
  "Version of the format of the file of the lists.")

(defconst drover-items--id-regexp "\\`[A-Za-z0-9][A-Za-z0-9_.:-]\\{0,99\\}\\'"
  "What the Org ID of a heading looks like.")

(defvar drover-items-changed-hook nil
  "Hook run with the key of a conversation whose list changed.")

;;;; The lists

;; A list is a plist: :key, the key of its conversation (see
;; `drover--conversation-key'); :title, its session's, as it was last
;; set; :next, the number its next item takes; :items, oldest first;
;; :updated; :whole, the highest number of its items when a call last
;; gave it as a whole (see `drover-items-given-whole-p'), which tells
;; that call in a transcript; :archived-seen, when a look first found
;; its session archived, for one archived at a time its backend does
;; not tell (see `drover-items-sweep').  An item is a plist: :id, its
;; number; :title; :status, the agent's, or the one its heading told
;; last; :link, (TARGET . DESCRIPTION); :next; :note; :heading, an Org
;; ID; :heading-title, the heading's as read last; :session, the
;; session that took it, a plist of :engine, :id and :host, its
;; conversation as a link names it, :host nil for this host, or of :key,
;; its key, while its conversation is not known, and :title, its title
;; as last seen; :goes, where the user said it goes; :place, where its
;; heading goes, a place of `drover-handoff-read-place'; :sent, (GOES
;; . TIME) once the session was told; :created, :updated.
;;
;; The list of a session of another host, as its host told it, has
;; :host, that host's name, and each of its items :there, a plist of
;; what that host found: :found, whether it found the heading, :taken,
;; whether another session took it, the first of its sessions then, and
;; :sessions, the sessions of the item, the one that took it and those
;; serving its heading, each a plist of :key, its key here when this
;; host can name it, :host, :title, :status and :archived.  Its :status
;; is the one that host computed.

(cl-defstruct (drover-items--table (:constructor drover-items--table-make)
                                   (:copier nil))
  "The lists of items of the sessions of this host."
  (stamp (drover-layout 'drover-items--table)
         :documentation "The layout it was made of, see `drover-layout'.")
  (lists (make-hash-table :test #'equal)
         :documentation "The lists, a plist each, by the key of their conversation.")
  (loaded nil :documentation "Non-nil once the file was read.")
  (unreadable nil :documentation "Non-nil when the file did not read, and is never written over."))

(drover-note-layout 'drover-items--table)

(defvar drover-items--table nil
  "The lists of items, a `drover-items--table', or nil before they are read.")

(defun drover-items--state ()
  "Return the table of lists, made anew when another version of drover made it."
  (unless (drover-layout-current-p drover-items--table 'drover-items--table)
    (when drover-items--table
      (drover-stale-layout "the lists of items"))
    (setq drover-items--table (drover-items--table-make)))
  drover-items--table)

(defun drover-items-file ()
  "Return the file keeping the lists of items, in `drover-state-directory'."
  (expand-file-name "items.eld" drover-state-directory))

(defun drover-items--key-p (key)
  "Return non-nil when KEY is the key of a conversation, as lists are kept by."
  (and (consp key) (symbolp (car key)) (car key)
       (or (stringp (cdr key)) (integerp (cdr key)))))

(defun drover-items--text-p (value &optional limit)
  "Return non-nil when VALUE is nil or a string of LIMIT characters at most."
  (or (null value) (and (stringp value) (<= (length value) (or limit 4000)))))

(defun drover-items--place-p (place)
  "Return non-nil when PLACE is nil or a place, as the file keeps it."
  (or (null place)
      (and (plistp place)
           (stringp (plist-get place :uri))
           (drover-items--text-p (plist-get place :name) 1000)
           (drover-items--text-p (plist-get place :file) 4000)
           (drover-items--text-p (plist-get place :id) 100))))

(defun drover-items--session-p (session)
  "Return non-nil when SESSION is nil or the session of an item.
As the file keeps it."
  (or (null session)
      (and (plistp session)
           (let ((engine (plist-get session :engine))
                 (key (plist-get session :key)))
             (or (and engine (symbolp engine) (stringp (plist-get session :id)))
                 (and (consp key) (symbolp (car key)) (car key))))
           (drover-items--text-p (plist-get session :id) 1000)
           (drover-items--text-p (plist-get session :host) 200)
           (drover-items--text-p (plist-get session :title) 1000))))

(defun drover-items--item-p (item)
  "Return non-nil when ITEM is an item, as the file keeps it."
  (and (plistp item)
       (natnump (plist-get item :id)) (> (plist-get item :id) 0)
       (stringp (plist-get item :title))
       (memq (plist-get item :status) drover-items-statuses)
       (let ((link (plist-get item :link)))
         (or (null link)
             (and (consp link) (stringp (car link)) (drover-items--text-p (cdr link) 1000))))
       (drover-items--text-p (plist-get item :next))
       (drover-items--text-p (plist-get item :note))
       (or (null (plist-get item :heading))
           (and (stringp (plist-get item :heading))
                (string-match-p drover-items--id-regexp (plist-get item :heading))))
       (drover-items--text-p (plist-get item :heading-title) 1000)
       (drover-items--session-p (plist-get item :session))
       (memq (plist-get item :goes) (cons nil drover-items-destinations))
       (drover-items--place-p (plist-get item :place))
       (let ((sent (plist-get item :sent)))
         (or (null sent) (and (consp sent) (memq (car sent) drover-items-destinations) (numberp (cdr sent)))))))

(defun drover-items--bound (item)
  "Return ITEM with its texts bounded, as drover keeps them.
What an agent proposed of where it goes, which a file of an earlier
drover holds, is left out: an item stays until the user says otherwise."
  (cl-flet ((line (value limit) (and (stringp value) (drover-bound-line value limit))))
    (let ((link (plist-get item :link)))
      (cl-remf item :proposal)
      (plist-put item :title (or (line (plist-get item :title) drover-items-title-limit) ""))
      (plist-put item :next (line (plist-get item :next) drover-items-next-limit))
      (plist-put item :note (and (stringp (plist-get item :note))
                                 (drover-bound-text (plist-get item :note)
                                                    drover-items-note-lines drover-items-note-limit)))
      (plist-put item :heading-title (line (plist-get item :heading-title) 300))
      (when-let* ((session (plist-get item :session)))
        (plist-put item :session (plist-put (copy-sequence session) :title (line (plist-get session :title) 300))))
      (plist-put item :link (and link (cons (line (car link) drover-items-link-limit)
                                            (line (cdr link) 200)))))))

(defun drover-items--without-review (list)
  "Return a copy of LIST, a plist, without :asked, what told a review of it."
  (let ((copy nil))
    (while list
      (unless (eq (car list) :asked)
        (setq copy (cons (cadr list) (cons (car list) copy))))
      (setq list (cddr list)))
    (nreverse copy)))

(defun drover-items--list-in (entry)
  "Return the list ENTRY, as read from the file, its items checked, or nil.
Every item of it, however many; an item that is not one is left out.
What an older drover kept of a review asked of the user, :asked, is
left out too: lists wait for none."
  (when (and (plistp entry)
             (drover-items--key-p (plist-get entry :key))
             (natnump (plist-get entry :next))
             (proper-list-p (plist-get entry :items))
             (numberp (plist-get entry :updated))
             (or (null (plist-get entry :whole)) (natnump (plist-get entry :whole)))
             (or (null (plist-get entry :archived-seen)) (numberp (plist-get entry :archived-seen)))
             (drover-items--text-p (plist-get entry :title) 1000))
    (let ((items (mapcar #'drover-items--bound
                         (seq-filter #'drover-items--item-p (plist-get entry :items)))))
      (plist-put (drover-items--without-review entry) :items items))))

(defun drover-items-load ()
  "Read the lists of items, once, and return the table.
A file that does not read is told of, and never written over."
  (let ((table (drover-items--state)))
    (unless (drover-items--table-loaded table)
      (setf (drover-items--table-loaded table) t)
      (condition-case err
          (let ((dropped 0))
            (dolist (entry (drover-read-data (drover-items-file) drover-items--version :lists))
              (if-let* ((list (drover-items--list-in entry)))
                  (puthash (plist-get list :key) list (drover-items--table-lists table))
                (cl-incf dropped)))
            (when (> dropped 0)
              (drover-warn "Left out %d list%s of items that %s not read in %s" dropped
                           (if (= dropped 1) "" "s") (if (= dropped 1) "was" "were")
                           (abbreviate-file-name (drover-items-file)))))
        (error (setf (drover-items--table-unreadable table) t)
               (drover-warn "The lists of items were not read, and are not written over: %s"
                            (drover-error-message err))))
      (drover-items--sweep-schedule))
    table))

(defun drover-items--loaded-p ()
  "Return non-nil when the lists were read, by this version of drover."
  (and drover-items--table
       (drover-layout-current-p drover-items--table 'drover-items--table)
       (drover-items--table-loaded drover-items--table)))

(defun drover-items--save ()
  "Write the lists, every one, those changed last first, or signal an error.
Never over a file that did not read.  A list goes with its session, not
for the number of lists kept (see `drover-items-sweep')."
  (let ((table (drover-items--state)))
    (when (drover-items--table-unreadable table)
      (error "The file of the lists of items did not read: not writing over it"))
    (let ((lists nil))
      (maphash (lambda (_key list) (push list lists)) (drover-items--table-lists table))
      (setq lists (sort lists :key (lambda (list) (plist-get list :updated)) :reverse t))
      (drover-write-data (drover-items-file) "Lists of the items of sessions" drover-items--version :lists
                         lists))))

(defun drover-items--keep ()
  "Write the lists, warning when they cannot be."
  (condition-case err
      (drover-items--save)
    (error (drover-warn "The lists of items were not kept: %s" (drover-error-message err)))))

(defun drover-items--key (session)
  "Return the key SESSION's list is kept by.
Its conversation's, on this host.  The list of a session of another
host is kept there, by its conversation there: here it goes by the
session's own key, which names that host."
  (if (drover-session-host session)
      (drover-session-key session)
    (drover--conversation-key session)))

(defun drover-items--there-p (key)
  "Return non-nil when KEY is the key of a list another host keeps.
That is the key here of a session of that host, whose identifier is its
owner's key (see `drover-items--key')."
  (consp (cdr-safe key)))

(defun drover-items--list (key)
  "Return the list of KEY, or nil.
KEY is the key of a conversation of this host, or of a session of
another, whose list is the one its host told last (see
`drover-remote-items-list')."
  (if (drover-items--there-p key)
      (and (featurep 'drover-remote-items) (drover-remote-items-list key))
    (gethash key (drover-items--table-lists (drover-items-load)))))

(defun drover-items-list-of (session)
  "Return the list of SESSION, a plist, or nil when it has none.
The list of a session of another host is the one its host, which keeps
it, told last: nil until it was read from there."
  (and session (drover-items--list (drover-items--key session))))

(defun drover-items-items (list)
  "Return the items of LIST, oldest first."
  (plist-get list :items))

(defun drover-items--find (list number)
  "Return the item NUMBER of LIST, or nil."
  (seq-find (lambda (item) (eql (plist-get item :id) number)) (plist-get list :items)))

(defun drover-items-p (session)
  "Return non-nil when SESSION has a list of items, as this host knows.
Cheap: the menu asks it of the session at point.  A session of another
host has one once its host told it."
  (and session
       (or (drover-session-host session) (drover-items--loaded-p))
       (drover-items-list-of session)
       t))

;;;; Items

(defun drover-items--there (item)
  "Return what the host keeping ITEM told of it, a plist, or nil.
Nil for an item of a list of this host.  See the plist of lists."
  (plist-get item :there))

(defun drover-items-heading-info (item)
  "Return what the heading of ITEM tells, of `drover-task-org-read', or nil.
Nil for an item without a heading, or one not found in the buffers
visiting files nor in those the ID locations name; and for an item of
another host's list, whose heading that host reads (see
`drover-items-heading-told')."
  (when-let* ((id (plist-get item :heading))
              ((not (drover-items--there item))))
    (drover-task-info id)))

(defun drover-items-heading-told (item)
  "Return what is known of the heading of ITEM, as (TITLE . FOUND), or nil.
Nil for an item without a heading.  TITLE is its title as it reads now,
else as it read last, or nil; FOUND is non-nil when the heading was
found, by this host for an item of its own, else by the host keeping
ITEM."
  (when (plist-get item :heading)
    (if-let* ((there (drover-items--there item)))
        (cons (plist-get item :heading-title) (and (plist-get there :found) t))
      (if-let* ((info (drover-items-heading-info item)))
          (cons (plist-get info :title) t)
        (cons (plist-get item :heading-title) nil)))))

(defun drover-items-item-status (item)
  "Return the status of ITEM, one of `drover-items-statuses'.
That of its heading, when it has one found (see
`drover-task-org-status'), else the status kept.  An item of another
host's list has the status that host told, computed there so."
  (if-let* ((info (drover-items-heading-info item)))
      (drover-task-org-status info)
    (plist-get item :status)))

(defun drover-items-closed-p (item)
  "Return non-nil when ITEM is done or decided, and goes nowhere."
  (memq (drover-items-item-status item) drover-items-closed-statuses))

(defun drover-items-goes (item)
  "Return where ITEM goes: nil for one done or decided, else a destination.
The user's choice, among `drover-items-destinations'.  Without one that
leaves its session, an item another session took went there, `taken':
the session it records, as a piece of its session sent to another
records the session it was sent to, a new session or one that ran
already, or, in the list of another host, what that host told so
\(:taken of what it told, see `drover-items--there').  Else
it stays, `keep'.  Nobody chooses `taken', and nothing tells the
session of it: the item is gone already."
  (unless (drover-items-closed-p item)
    (let ((goes (plist-get item :goes)))
      (cond ((and goes (not (eq goes 'keep))) goes)
            ((drover-items--took-p item) 'taken)
            (t 'keep)))))

(defun drover-items--destination-icon (goes)
  "Return the icon of the destination GOES, or nil without one.
That of `drover-items-destination-icons'; `taken' without one is drawn
as `session', for an alist set before it was."
  (or (alist-get goes drover-items-destination-icons)
      (and (eq goes 'taken) (alist-get 'session drover-items-destination-icons))))

(defun drover-items-given-whole-p (list ids)
  "Return non-nil when a call that gave the items of IDS gave LIST as a whole.
IDS holds the number each item given had, nil for one given without,
which the call added; LIST is the list as kept.  A call gives a list as
a whole when it adds an item, or gives every item the list holds: the
list then shows in the session's view (see `drover-items-table').  A
call that updates some items of a longer list shows nothing, as an
agent updating its list after each item would show the whole table each
time, unless the turn making it is one of a command that lists the
items, whose last call shows the list whatever it gave (see
`drover-items-list-commands')."
  (and ids
       (or (memq nil ids)
           (seq-every-p (lambda (item) (memql (plist-get item :id) ids))
                        (plist-get list :items)))
       t))

(defun drover-items-call-whole-p (list ids)
  "Return non-nil when a call seen in a transcript gave LIST as a whole.
IDS is as for `drover-items-given-whole-p'; LIST is the list as it is
now, which may hold items added since, by a later call or by a piece
handed over.  A call adding an item gave it whole.  One naming every
item up to the highest it gives did when LIST was last given whole up
to that number (its :whole), or, for a list an older drover kept,
which tells none, when it names every item."
  (and ids
       (or (memq nil ids)
           (let ((top (apply #'max ids))
                 (whole (plist-get list :whole)))
             (and (if whole (eql top whole) t)
                  (seq-every-p (lambda (item)
                                 (or (memql (plist-get item :id) ids)
                                     (and whole (> (plist-get item :id) top))))
                               (plist-get list :items)))))
       t))

(defun drover-items-list-command-p (text)
  "Return non-nil when TEXT, a prompt or its command line, runs a list command.
Its first word is one of `drover-items-list-commands', as in \"/threads\"
or \"/threads 3\"."
  (and (stringp text)
       (let ((word (car (split-string text "[ \t\n\r]+" t))))
         (and word (member word drover-items-list-commands) t))))

(defun drover-items-listing-turn (session callback)
  "Call CALLBACK with non-nil when SESSION's turn is one of a list command.
The turn of its newest prompt, as `drover-recap' tells it: the command
line that made the prompt, else the prompt itself, begins with one of
`drover-items-list-commands' (see `drover-items-list-command-p').
CALLBACK gets nil when the recap tells no prompt; it is called once,
possibly before this returns."
  (drover-recap session
                (lambda (recap)
                  (funcall callback
                           (and (listp recap)
                                (not (plist-get recap :failure))
                                (drover-items-list-command-p
                                 (or (plist-get recap :command) (plist-get recap :prompt))))))))

(defun drover-items--leaves (item)
  "Return where ITEM goes when it leaves its session, else nil.
A subagent, a new session, a fork or later: one that stays, or that is
done or decided, leaves for nowhere."
  (let ((goes (drover-items-goes item)))
    (and goes (not (eq goes 'keep)) goes)))

(defun drover-items-chosen-by (item)
  "Return who chose where ITEM goes.
`user'; `default' while it stays unchosen; `handoff' for one another
session took, which a hand-off gave it and nobody chose here (see
`drover-items-goes')."
  (cond ((eq (drover-items-goes item) 'taken) 'handoff)
        ((plist-get item :goes) 'user)
        (t 'default)))

(defun drover-items--took-p (item)
  "Return non-nil when another session took ITEM, whatever the user chose since."
  (and (or (plist-get item :session) (plist-get (drover-items--there item) :taken)) t))

(defvar drover-items--serving nil
  "The sessions serving each heading, a hash table by Org ID, or nil.
And those of each conversation (see `drover-items--serving-table').
Bound while a list is drawn or told, by `drover-items-with-serving':
each item then looks its sessions up, rather than look through every
session drover knows.")

(defvar drover-items--serving-cache nil
  "The sessions serving headings as last found, and what they were found from.
A list (LAYOUT GENERATIONS TABLE CHOICES): TABLE as
`drover-items--serving-table' returns it, made when `drover-session'
had LAYOUT and the counts `drover--sessions-generation' and
`drover-task--generation' were GENERATIONS, with CHOICES the merges of
conversations `drover--preferred-backend' made (see
`drover--preference-log').  Each draw of a list of items used to make
the table anew, about 0.26 s with 3,600 sessions known, several times
for one move between sessions.")

;; Records of the version of this file loaded before are found anew.
(setq drover-items--serving-cache nil)

(defvar drover-task--generation)

(defun drover-items--serving-generations ()
  "Return the counts whose change makes the sessions serving headings stale."
  (list drover--sessions-generation (bound-and-true-p drover-task--generation)))

(defun drover-items--serving-table ()
  "Return the sessions serving headings, a hash table by Org ID.
Each value lists them as `drover-task-sessions' does with ALL: the live
ones, most recent first, then those archived and the older ones.  The
sessions of each conversation are there too, in that order, under
\\(:conversation . ENGINE-KEY), for the items telling the session that
took them (see `drover-items--find-session').  The table is the one
found before until a session or the task of one changes, or the
conversation two backends show would now be another backend's record
\(see `drover-items--serving-cache'); callers only read it."
  (pcase-let ((`(,layout ,generations ,table ,choices) drover-items--serving-cache))
    (if (and table
             (drover-layout-matches-p layout)
             (equal generations (drover-items--serving-generations))
             (drover--preferences-hold-p choices))
        table
      (let* ((log (list 'choices))
             (generations (drover-items--serving-generations))
             (table (let ((drover--preference-log log))
                      (drover-items--find-serving))))
        (setq drover-items--serving-cache
              (list (drover-layout 'drover-session) generations table (cdr log)))
        table))))

(defun drover-items--find-serving ()
  "Make the table `drover-items--serving-table' returns."
  (let* ((table (make-hash-table :test #'equal))
         (live (drover-sessions))
         (live-set (let ((set (make-hash-table :test #'eq :size (length live))))
                     (dolist (session live set) (puthash session t set))))
         (recent (lambda (sessions)
                   (sort sessions :key (lambda (session) (- (or (drover-session-updated session) 0)))))))
    ;; Pushed last first, so that each list ends up in order.
    (dolist (sessions (list (funcall recent (seq-remove (lambda (session) (gethash session live-set))
                                                        (drover-known-sessions live t)))
                            (funcall recent live)))
      (dolist (session (reverse sessions))
        (when-let* ((id (drover-task-id-of session)))
          (push session (gethash id table)))
        (when-let* ((key (drover-session-engine-key session)))
          (push session (gethash (cons :conversation key) table)))))
    table))

(defmacro drover-items-with-serving (&rest body)
  "Run BODY with the sessions serving headings found once for all its items.
See `drover-items-heading-sessions'."
  (declare (indent 0) (debug t))
  `(let ((drover-items--serving (or drover-items--serving (drover-items--serving-table))))
     ,@body))

(defun drover-items--told-session (told)
  "Return the session TOLD names, a session another host told serves a heading.
TOLD is a plist of :key, :host, :title, :status and :archived (see the
plist of lists).  The record this host lists for it, when it lists
one; else a record made of what was told, of no index."
  (let ((key (plist-get told :key)))
    (or (and key (drover-index-session key))
        (drover-session-create :backend (car key) :id (cdr key) :host (plist-get told :host)
                               :title (plist-get told :title) :status (plist-get told :status)
                               :archived (plist-get told :archived)))))

(defun drover-items-heading-sessions (item)
  "Return the sessions serving the heading of ITEM.
The live ones, most recent first, then those archived since and the
older ones drover knows: a session that took an item is archived once
it is done, and still tells where the item went.  One its backend
archived is known once the archived sessions were fetched (see
`drover-items-want-archived').  An item of another host's list has
those that host told, as this host lists them when it does (see
`drover-items--told-session')."
  (if-let* ((there (drover-items--there item)))
      (mapcar #'drover-items--told-session (plist-get there :sessions))
    (when-let* ((info (drover-items-heading-info item)))
      (if drover-items--serving
          (seq-uniq (append (gethash (plist-get info :id) drover-items--serving)
                            (and (plist-get info :orig-id)
                                 (gethash (plist-get info :orig-id) drover-items--serving)))
                    #'eq)
        (drover-task-sessions info t)))))

(defun drover-items--session-record (session)
  "Return a record standing for SESSION, the session of an item, of no index.
For what names a session by its conversation, or its key, alone, as a
link to a task does (see `drover-task-link')."
  (let ((key (plist-get session :key)))
    (drover-session-create :backend (car key) :id (cdr key)
                           :engine (plist-get session :engine) :engine-id (plist-get session :id)
                           :host (plist-get session :host)
                           :title (plist-get session :title))))

(defun drover-items--find-session (session)
  "Return the session drover knows that SESSION, the session of an item, names.
Nil when it knows none.  A live one first, then one archived or older:
found among the sessions gathered for a list being drawn or told (see
`drover-items-with-serving'), else among those the index and drover's
archive hold."
  (let ((engine (plist-get session :engine))
        (id (plist-get session :id))
        (host (plist-get session :host))
        (key (plist-get session :key)))
    (cond
     ((and engine id drover-items--serving)
      (car (gethash (cons :conversation (if host (cons host (cons engine id)) (cons engine id)))
                    drover-items--serving)))
     ((and engine id host)
      (seq-find (lambda (other)
                  (and (drover-session-host other)
                       (string-equal-ignore-case (drover-session-host other) host)
                       (eq (drover-session-engine other) engine)
                       (equal (drover-session-engine-id other) id)))
                (drover-index-sessions)))
     ((and engine id)
      (or (drover-find-engine-session engine id)
          (drover-archived-conversation (cons engine id))))
     (key (drover-index-session key)))))

(defun drover-items-item-session (item)
  "Return the session that took ITEM, or nil when none did.
The record drover lists for it, with its status now, when it lists one,
live, archived or older; else a record made of what the item keeps of
it, its title as last seen, told as archived: it is listed no more.  An
item of another host's list tells its sessions through
`drover-items-sessions'."
  (when-let* ((session (plist-get item :session))
              ((not (drover-items--there item))))
    (or (drover-items--find-session session)
        (let ((record (drover-items--session-record session)))
          (setf (drover-session-status record) 'idle
                (drover-session-archived record) t)
          (unless (drover-session-title record)
            (setf (drover-session-title record) "A session"))
          record))))

(defun drover-items--same-session-p (a b)
  "Return non-nil when the records A and B are of one session or conversation."
  (or (and (drover-session-backend a) (equal (drover-session-key a) (drover-session-key b)))
      (when-let* ((key (drover-session-engine-key a)))
        (equal key (drover-session-engine-key b)))))

(defun drover-items-sessions (item)
  "Return the sessions of ITEM: the one that took it, those of its heading.
The session an item records (see `drover-items-item-session') comes
first, once, as its heading tells it when it serves the heading too;
then the other sessions serving the heading (see
`drover-items-heading-sessions').  An item of another host's list has
those that host told, in its order, as this host lists them when it
does (see `drover-items--told-session')."
  (if-let* ((there (drover-items--there item)))
      (mapcar #'drover-items--told-session (plist-get there :sessions))
    (let* ((own (drover-items-item-session item))
           (serving (drover-items-heading-sessions item))
           (same (and own (seq-find (lambda (other) (drover-items--same-session-p own other)) serving))))
      (cond ((null own) serving)
            (same (cons same (remq same serving)))
            (t (cons own serving))))))

(defconst drover-items-sessions-told 10
  "Sessions of an item told at most, in a quote and in a tool's answer.
The others are left out, warned of, and counted where they are told
\(see `drover-items-sessions-cut').")

(defun drover-items-sessions-cut (item limit to)
  "Return the first LIMIT sessions of ITEM and how many are left out, a cons.
As (SESSIONS . LEFT), SESSIONS as `drover-items-sessions' orders them.
LEFT counts those of ITEM past LIMIT and, for an item of another host's
list, those its host left out telling it (its :left).  Leaving some of
ITEM's out, warn, naming them and TO, where they are told, such as
\"in a quote\", once per `drover-error-interval' for ITEM and TO."
  (let* ((sessions (drover-items-sessions item))
         (here (max 0 (- (length sessions) limit)))
         (there (let ((left (plist-get (drover-items--there item) :left)))
                  (if (natnump left) left 0))))
    (when (> here 0)
      (drover-warn-dropped
       (list 'item-sessions to (plist-get item :id) (plist-get item :title)
             (and (drover-session-backend (car sessions)) (drover-session-key (car sessions))))
       "Drover left out %d of the %d sessions of item %s, \"%s\", %s: %s"
       here (length sessions) (plist-get item :id)
       (drover-bound-line (format "%s" (or (plist-get item :title) "")) 60)
       to
       (drover-dropped-names (mapcar #'drover-session-display-title (nthcdr limit sessions)))))
    (cons (seq-take sessions limit) (+ here there))))

(defun drover-items-taker (item)
  "Return the session ITEM went to, when another session took it, else nil.
The first of its sessions (see `drover-items-sessions'), for an item
whose `drover-items-goes' is `taken': the session it records, or, in
the list of another host, the first that host told."
  (and (eq (drover-items-goes item) 'taken)
       (car (drover-items-sessions item))))

(defun drover-items-session-link (session)
  "Return the link naming SESSION, the session of an item, as agents give it.
agent-session:ENGINE/ID, with its host for a session of another, as
`drover-links-link' writes it; nil while its conversation is not known."
  (when (and (plist-get session :engine) (plist-get session :id))
    (drover-links-link (list :engine (plist-get session :engine) :id (plist-get session :id)
                             :host (plist-get session :host)))))

(defun drover-items-session-of (session)
  "Return SESSION, a record drover lists, as an item keeps a session.
The session that took it: its conversation, when its engine knows it,
else its key, and its title."
  (let ((conversation (drover-links-conversation session))
        (title (drover-bound-line (format "%s" (drover-session-display-title session)) 300)))
    (if conversation
        (list :engine (plist-get conversation :engine) :id (plist-get conversation :id)
              :host (plist-get conversation :host) :title title)
      (list :key (drover-session-key session) :title title))))

(defun drover-items-want-archived (list)
  "Have drover keep the archived sessions fetched, for the sessions of LIST.
When an item of LIST has a heading, whose sessions may be archived, or
tells the session that took it, archived once its work is done:
fetched from each backend whose last fetch started more than
`drover-items-archived-fetch-age' seconds ago, and kept from then on,
as a search keeps them (see `drover-keep-fetched').  Return non-nil
while a fetch is awaited."
  (when (and (not (plist-get list :host))
             (seq-some (lambda (item) (or (plist-get item :heading) (plist-get item :session)))
                       (plist-get list :items)))
    (drover-keep-fetched '(archived) drover-items-archived-fetch-age)
    (drover-fetch-pending-p 10)))

(defun drover-items-fetch-gone (keys)
  "Fetch the archived sessions again when a session among KEYS is listed no more.
KEYS are the keys of sessions told with the items of a list of this
host; while `drover-changed-hook' runs, which tells the sessions that
changed.  A session archived leaves the live ones at once, and is known
as archived only once the archived sessions are fetched again, which
`drover-items-want-archived' does every five minutes at most: its item
would show no session meanwhile.  Fetched, it has what depends on
`drover-fetched-serial' drawn or told again."
  (when (and (consp drover-changed-sessions)
             (seq-some (lambda (key) (and (member key keys) (null (drover-index-session key))))
                       drover-changed-sessions))
    ;; Whenever they were fetched last: that fetch knew nothing of this one.
    (drover-keep-fetched '(archived))))

;;;; Lists let go

;; A list is kept as long as its session, whatever the number of lists.
;; It goes when its session is deleted for good, which drover's own
;; deletion and the backends tell (`drover-note-deleted'), and once its
;; session has been archived for `drover-items-archived-days' days,
;; which a look finds, a few minutes after the lists are read and every
;; day after.  A session drover does not find tells nothing: a
;; conversation closed that no backend loaded yet, or one of a backend
;; not registered now, keeps its list.  The lists were 200 at most at
;; first, those changed last: a count, which let a list go while its
;; session ran.

(defvar drover-items--sweep-timer nil
  "The timer looking for the lists to let go, or nil.")

(defvar drover-items--sweep-waiting nil
  "The timer of a look waiting for the archived sessions it fetches, or nil.")

(defun drover-items--list-session (key)
  "Return the session of the conversation KEY, a list's, or nil.
As drover knows it now: a live one first, then one archived or older,
among the sessions gathered (see `drover-items-with-serving'), else
the one drover archived itself, else the session of that key.  Nil for
a conversation drover does not find."
  (or (car (gethash (cons :conversation key) drover-items--serving))
      (drover-archived-conversation key)
      (drover-index-session key)))

(defun drover-items--archived-since (session)
  "Return since when SESSION is archived, or nil when it is not.
A time, as its backend or drover's own archive tells it; t for one
archived at a time its backend does not tell."
  (let ((archived (drover-session-archived session)))
    (cond ((numberp archived) archived)
          ((plist-get (drover--archive-entry session) :time))
          (archived t))))

(defun drover-items-sweep (&optional now)
  "Let go the lists whose sessions have been archived for too long.
For `drover-items-archived-days' days at NOW, the current time by
default: counted from when the session was archived, or from the last
change of its list when that is later, so that a list given to a
session archived long ago stays as long.  A session archived at a time
its backend does not tell counts from the look that first found it
archived, which its list keeps (:archived-seen).  With what drover
knows of the sessions now: the list of a session it does not find, or
that is not archived, stays.  The file is written, the views and the
hosts following a list let go are told, and the echo area names the
sessions.  Return the keys of the lists let go."
  (let* ((table (drover-items-load))
         (lists (drover-items--table-lists table))
         (now (or now (float-time)))
         (gone nil)
         (noted nil))
    (when (and drover-items-archived-days
               (not (drover-items--table-unreadable table))
               (> (hash-table-count lists) 0))
      (drover-items-with-serving
        (dolist (key (hash-table-keys lists))
          (let* ((list (gethash key lists))
                 (session (drover-items--list-session key))
                 (since (and session (drover-items--archived-since session)))
                 (seen (plist-get list :archived-seen)))
            (cond
             ((null since)
              ;; Restored: nothing counts any more.  Not found, what was seen stays.
              (when (and seen session)
                (puthash key (plist-put list :archived-seen nil) lists)
                (setq noted t)))
             (t
              (unless (numberp since)
                (unless seen
                  (setq seen now
                        noted t)
                  (puthash key (plist-put list :archived-seen now) lists))
                (setq since seen))
              (when (>= (- now (max since (or (plist-get list :updated) 0)))
                        (* 86400.0 drover-items-archived-days))
                (push list gone)))))))
      (dolist (list gone)
        (remhash (plist-get list :key) lists))
      (when (or gone noted)
        (drover-items--keep))
      (dolist (list gone)
        (drover-items--changed (plist-get list :key)))
      (when gone
        (drover-message "Let go the list%s of items of %s: archived for %d days"
                        (if (cdr gone) "s" "")
                        (drover-bound-line
                         (mapconcat (lambda (list) (or (plist-get list :title) "a session")) gone ", ")
                         300)
                        drover-items-archived-days)))
    (mapcar (lambda (list) (plist-get list :key)) gone)))

(defun drover-items--sweep-once-fetched (deadline)
  "Let go the lists to let go, once the archived sessions fetched arrived.
Or at DEADLINE, a time, with what drover knows then: a session a backend
did not tell of keeps its list."
  (drover-with-reporting "lists of items let go"
    (setq drover-items--sweep-waiting nil)
    (if (and (< (float-time) deadline) (drover-fetch-pending-p drover-items-sweep-wait))
        (setq drover-items--sweep-waiting
              (run-at-time 2 nil #'drover-items--sweep-once-fetched deadline))
      (drover-items-sweep))))

(defun drover-items--sweep-look ()
  "Look for the lists to let go; from a timer.
A backend that archives sessions itself tells them only when asked: they
are fetched first, and kept from then on (see `drover-keep-fetched'),
when a list has a conversation no live session shows."
  (drover-with-reporting "lists of items let go"
    (when (and drover-items-archived-days
               (drover-items--loaded-p)
               (not (timerp drover-items--sweep-waiting)))
      (let ((keys (hash-table-keys (drover-items--table-lists drover-items--table))))
        (when keys
          (when (seq-some (lambda (key) (null (drover-items--session-keys key))) keys)
            (drover-keep-fetched '(archived) drover-items-archived-fetch-age))
          (drover-items--sweep-once-fetched (+ (float-time) drover-items-sweep-wait)))))))

(defun drover-items--sweep-schedule ()
  "Have the lists to let go looked for from now on: soon, then every day."
  (unless (timerp drover-items--sweep-timer)
    (setq drover-items--sweep-timer
          (run-at-time drover-items-sweep-delay drover-items-sweep-interval #'drover-items--sweep-look))))

(defun drover-items--conversation-deleted (key)
  "Let go the list of the conversation KEY, deleted for good.
For `drover-conversation-deleted-functions'.  The list of a session of
another host is that host's to let go."
  (when (drover-items--key-p key)
    (let* ((table (drover-items-load))
           (lists (drover-items--table-lists table)))
      (when (gethash key lists)
        (remhash key lists)
        (unless (drover-items--table-unreadable table)
          (drover-items--keep))
        (drover-items--changed key)))))

(add-hook 'drover-conversation-deleted-functions #'drover-items--conversation-deleted)

(defun drover-items-link-text (item)
  "Return the link of ITEM as Org writes it, [[TARGET][DESCRIPTION]], or nil."
  (when-let* ((link (plist-get item :link)))
    (if (cdr link)
        (format "[[%s][%s]]" (car link) (cdr link))
      (format "[[%s]]" (car link)))))

(defun drover-items--link-names-heading-p (item)
  "Return non-nil when the link of ITEM is to its heading, id:ID of it.
Its heading then tells what the link would, once."
  (when-let* ((id (plist-get item :heading))
              (target (car (plist-get item :link)))
              ((string-prefix-p "id:" target)))
    (string-equal-ignore-case (substring target 3) id)))

(defun drover-items--heading-title (item)
  "Return the title of ITEM's heading, as last read, or nil.
Else, while the heading is not read, the text of the item's link to it."
  (or (car (drover-items-heading-told item))
      (and (drover-items--link-names-heading-p item)
           (cdr (plist-get item :link)))))

(defun drover-items--quote-line (text)
  "Return TEXT on one line, without its properties, blanks counting as one."
  (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " (substring-no-properties (format "%s" (or text ""))))))

(defun drover-items--quote-item (item)
  "Return ITEM, of a list, as a prompt quotes it: an entry of a list.
Its number, its status in a word and its title, whole, on a line; then,
each on a line of its own under it, what it has of: its link, as the
item holds it, unless it is to its heading; its Org heading, a link to
it by its ID; where it goes, when it leaves its session, unless another
session took it; the sessions that took it or serve its heading, each a
link followed by its status, the one that took it told so; its next
step; its note.  Each thing once: what took the item is among its
sessions.  No icon, and nothing cut but the sessions,
`drover-items-sessions-told' at most, how many more told."
  (let* ((cut (drover-items-sessions-cut item drover-items-sessions-told "in a quote"))
         (sessions (car cut))
         (leaves (drover-items--leaves item))
         (taken (and (eq leaves 'taken) sessions t)))
    (string-join
     (delq nil
           (list (format "- Item %d, %s: %s" (plist-get item :id) (drover-items-item-status item)
                         (drover-items--quote-line (plist-get item :title)))
                 (when-let* ((link (drover-items-link-text item))
                             ((not (drover-items--link-names-heading-p item))))
                   (concat "  Link: " (drover-items--quote-line link)))
                 (when-let* ((id (plist-get item :heading)))
                   (concat "  Heading: "
                           (if-let* ((title (drover-items--heading-title item)))
                               (format "[[id:%s][%s]]" id
                                       (string-replace "]" ")" (string-replace "[" "(" (drover-items--quote-line title))))
                             (format "[[id:%s]]" id))))
                 (and leaves (not taken)
                      (concat "  Goes: " (alist-get leaves drover-items--destination-labels)))
                 (and sessions
                      (concat "  Sessions: "
                              (drover-items--table-session (car sessions) taken)
                              (mapconcat (lambda (session) (concat "; " (drover-items--table-session session)))
                                         (cdr sessions) "")
                              (if (> (cdr cut) 0)
                                  (format "; and %d more, left out" (cdr cut))
                                "")))
                 (when-let* ((next (plist-get item :next))
                             ((not (string-blank-p next))))
                   (concat "  Next: " (drover-items--quote-line next)))
                 (when-let* ((note (plist-get item :note))
                             ((not (string-blank-p note))))
                   (concat "  Note: " (drover-items--quote-line note)))))
     "\n")))

(defun drover-items-quote (session list items)
  "Return ITEMS, of LIST, the list of SESSION, as a prompt quotes them.
Nil for no item.  A line naming the session as a quote of its own
buffer does, by its link, of whatever host, else by its title, LIST's
once SESSION is gone; then an entry an item, in ITEMS's order (see
`drover-items--quote-item').  The same text wherever the items are
quoted from: the side list, or the table of a session's buffer."
  (when items
    (let ((drover-items--serving
           (or drover-items--serving
               (and (seq-some (lambda (item) (not (drover-items--there item))) items)
                    (drover-items--serving-table)))))
      (concat "From agent session "
              (or (and session (drover-session-link session))
                  (format "\"%s\"" (drover-items--quote-line
                                     (if session (drover-session-display-title session) (plist-get list :title)))))
              ":\n"
              (mapconcat #'drover-items--quote-item items "\n")
              "\n\n"))))

(defun drover-items--refresh (list &optional known)
  "Bring the statuses of the items of LIST with a heading up to date.
As their headings tell them now (see `drover-items-item-status'), and
the titles of those headings; and the session an item records by its
key, by its conversation once its engine tells it, which names it after
its buffer closed.  Return non-nil when one changed, LIST then changed
now.  The list of another host is as that host told it.  With KNOWN,
no heading is read: those read before, whose buffers did not change
since, alone tell their items (see `drover-task-known-info')."
  (let ((changed nil))
    (unless (plist-get list :host)
      (dolist (item (plist-get list :items))
        (when-let* ((info (if known
                              (and (plist-get item :heading) (drover-task-known-info (plist-get item :heading)))
                            (drover-items-heading-info item))))
          (let ((status (drover-task-org-status info))
                (title (and (stringp (plist-get info :title)) (drover-bound-line (plist-get info :title) 300))))
            (unless (and (eq status (plist-get item :status)) (equal title (plist-get item :heading-title)))
              (setf (plist-get item :status) status
                    (plist-get item :heading-title) title)
              (setq changed t))))
        ;; A session named by its key is named by its conversation once its engine tells it.
        (when-let* ((session (plist-get item :session))
                    ((null (plist-get session :engine)))
                    (record (drover-index-session (plist-get session :key)))
                    ((drover-links-conversation record)))
          (setf (plist-get item :session) (drover-items-session-of record))
          (setq changed t)))
      (when changed
        (setf (plist-get list :updated) (float-time))))
    changed))

(defvar drover-items--drawing nil
  "Non-nil while the side list is drawn.
A list found changed then, the status of a heading, is told without
drawing the side list again (see `drover-items--told-changed').")

(defun drover-items--told-changed (list)
  "Tell that LIST changed as its headings were read again, and keep it.
`drover-items-changed-hook' runs, for the hosts following this host's
lists; the side list, which reads the headings as it draws, is not
drawn again for it."
  (drover-items--keep)
  (let ((drover-items--drawing t))
    (drover-run-hook-reporting 'drover-items-changed-hook (plist-get list :key))))

(defun drover-items-find-headings (list callback)
  "Look for the headings of LIST found nowhere yet, then call CALLBACK.
With no argument, at once when every heading is in a buffer visiting
its file or a file the ID locations name, else once ripgrep looked for
the others (see `drover-task-org-find').  The statuses of the items
are brought up to date then, and kept."
  (let* ((ids (and (not (plist-get list :host))
                   (seq-uniq (seq-keep (lambda (item)
                                         (and (plist-get item :heading)
                                              (null (drover-items-heading-info item))
                                              (plist-get item :heading)))
                                       (plist-get list :items)))))
         (left (length ids))
         (finish (lambda ()
                   (when (drover-items--refresh list)
                     (drover-items--told-changed list))
                   (funcall callback))))
    (if (null ids)
        (funcall finish)
      (dolist (id ids)
        (drover-task-org-find id (lambda (marker)
                                   (when marker
                                     (set-marker marker nil))
                                   (when (zerop (cl-decf left))
                                     (funcall finish))))))))

;;;; The list as a table

;; The user reads a list in the conversation too, where a row can be
;; selected and quoted: drover renders the list as a Markdown table,
;; from what it holds, and shows it in the session's own view once its
;; agent gave the list.  The tools of
;; `drover-anvil' answer with the same table.  A front end shows it as
;; it can: OpenCode's buffer under the call (see `drover-opencode'), a
;; Claude Code terminal through a hook (etc/drover-items-hook.mjs).

(defvar drover-items-table-limit 12000
  "Characters at most of the table of a list of items.
The table shows in a conversation: past this, its last row tells how
many items were left out, and so does what gives the table (see
`drover-items-table-parts').  The list itself holds them all, and
the side list shows them.  An item is a title, a link, three sessions
and a next step: this is room for some forty full rows, and for a
hundred short ones.")

(defconst drover-items--table-header "| # | Status | Item | Next |\n|---|---|---|---|"
  "The first two lines of the table of a list of items.")

(defconst drover-items--table-sessions 3
  "The sessions of an item named in its row of the table at most.")

(defun drover-items--table-cell (text)
  "Return TEXT as a cell of a Markdown table, empty when it is no text.
Its first line, of 2000 characters at most, room for three links, its
bars escaped: a bar would end the cell."
  (if-let* (((stringp text))
            (line (drover-bound-line (substring-no-properties text) 2000)))
      (string-replace "|" "\\|" line)
    ""))

(defun drover-items--table-link (target text)
  "Return the Org link to TARGET showing TEXT, or TEXT when TARGET is nil.
TEXT is one line; a bracket in it would end the link, and is written as
a parenthesis."
  (let ((text (or (drover-bound-line (format "%s" text) 200) "")))
    (if (and (stringp target) (not (string-blank-p target)))
        (format "[[%s][%s]]" target (string-replace "]" ")" (string-replace "[" "(" text)))
      text)))

(defun drover-items--table-session (session &optional took)
  "Return SESSION, serving an item, as the table tells it.
A link to it showing its title, as `org-store-link' stores one, with its
host for a session of another host; its title alone while no link names
it.  Then its status, an archived one told so, and with TOOK, that it
took the item."
  (format "%s (%s%s)"
          (drover-items--table-link (when-let* ((conversation (drover-links-conversation session)))
                                      (drover-links-link conversation))
                                    (drover-bound-line (format "%s" (drover-session-display-title session)) 60))
          (if (drover-session-archived session)
              "archived"
            (or (drover-session-status session) 'idle))
          (if took ", took it" "")))

(defun drover-items--table-row (item &optional faces)
  "Return the row of ITEM, of a list, in the table of its list.
Its number; the icon of its status, as the side list shows it (see
`drover-items-status-icons'), then the status in a word, then, for an
item that leaves its session, the icon of where it goes, as the side
list shows it (see `drover-items-destination-icons'), a space between
each: the cell is plain text, and a renderer that narrows a column
below its widest cell breaks it there.  The icon of an item another
session took is a link to that session, its first, when a link names
it, so that it opens the session wherever the table shows.  With FACES,
the icon of the status is in the face of the status, for a table shown
in Emacs (see `drover-items--status-face'); its title, the text of its
link when it has one, in the form the item holds the link; then the
sessions that took it or serve its heading, each a link to the session
followed by its status, the first `drover-items--table-sessions' named,
and its next step, while it is open or blocked."
  (let* ((status (drover-items-item-status item))
         (icon (alist-get status drover-items-status-icons))
         (leaves (drover-items--leaves item))
         (goes (and leaves (drover-items--destination-icon leaves)))
         (sessions (drover-items-sessions item))
         (taker (and (eq leaves 'taken) (car sessions)))
         (named (seq-take sessions drover-items--table-sessions))
         (more (- (length sessions) (length named)))
         (next (and (memq status '(open blocked)) (drover-bound-line (plist-get item :next) 300))))
    (format "| %d | %s | %s | %s |"
            (plist-get item :id)
            (let* ((shown (and (stringp icon) (not (string-blank-p icon))))
                   (cell (drover-items--table-cell
                          (concat (if shown (format "%s %s" icon status) (symbol-name status))
                                  (if (and (stringp goes) (not (string-blank-p goes)))
                                      (concat " " (drover-items--table-link
                                                   (when-let* ((taker)
                                                               (conversation (drover-links-conversation taker)))
                                                     (drover-links-link conversation))
                                                   goes))
                                    "")))))
              (when (and faces shown (string-prefix-p icon cell))
                (let ((face (drover-items--status-face status)))
                  ;; `opencode-face': the face opencode.el keeps over Markdown's own, of a table's cell.
                  (add-text-properties 0 (length icon)
                                       (list 'face face 'font-lock-face face 'opencode-face face)
                                       cell)))
              cell)
            (drover-items--table-cell (drover-items--table-link (car (plist-get item :link)) (plist-get item :title)))
            (drover-items--table-cell
             (string-join
              (delq nil (list (and named
                                   (concat (mapconcat #'drover-items--table-session named "; ")
                                           (if (> more 0) (format "; +%d more" more) "")))
                              next))
              " · ")))))

(defun drover-items-table (items &optional faces)
  "Return ITEMS, of a list, as a Markdown table, or nil for none.
The list as drover holds it, a row an item in the list's order (see
`drover-items--table-row'): what the user reads in the conversation.
With FACES, the icon of each status is in the face of its status, for a
table shown in a buffer of Emacs; without, the table is plain text, as
a tool answers it and a terminal prints it.
It holds `drover-items-table-limit' characters at most: the items past
them are left out of the table, never of the list, and its last row
tells how many (see `drover-items-table-parts')."
  (car (drover-items-table-parts items faces)))

(defun drover-items-table-parts (items &optional faces)
  "Return (TABLE . LEFT-OUT) for ITEMS, of a list, or nil for none.
TABLE is as `drover-items-table' returns it, with FACES; LEFT-OUT is
how many items it leaves out, past `drover-items-table-limit', 0 for a
table that holds them all: what gives the table tells it beside."
  (when items
    ;; The sessions of another host's list are those it told.
    (let ((drover-items--serving
           (or drover-items--serving
               (and (seq-some (lambda (item) (not (drover-items--there item))) items)
                    (drover-items--serving-table)))))
      (let* ((rows (mapcar (lambda (item) (drover-items--table-row item faces)) items))
             (left-out (lambda (count)
                         (format "| … | | %d more item%s, left out of this table | |"
                                 count (if (= count 1) "" "s"))))
             (size (length drover-items--table-header))
             (kept nil))
        ;; A row fits when the row telling what is left out after it fits too.
        (while (and rows
                    (<= (+ size 1 (length (car rows))
                           (if (cdr rows) (1+ (length (funcall left-out (length (cdr rows))))) 0))
                        drover-items-table-limit))
          (setq size (+ size 1 (length (car rows))))
          (push (pop rows) kept))
        (cons (string-join (append (list drover-items--table-header)
                                   (nreverse kept)
                                   (and rows (list (funcall left-out (length rows)))))
                           "\n")
              (length rows))))))

;;;; Lists kept fresh

;; A heading changes state in Org with no word to drover: no hook tells
;; it, and a buffer changes for many reasons.  So the lists someone
;; looks at are looked at again every few seconds: the list the side
;; list shows, and the lists of this host other hosts follow (see
;; `drover-items-followed-functions').  A look costs a lookup for each
;; heading whose buffer did not change; the headings of a buffer that
;; changed are read again, for `drover-items-heading-budget' seconds at
;; most at a time.  The list of another host the side list shows is
;; asked of its host again from the same timer, should a change told
;; have been lost (see `drover-remote-items-keep-fresh').

(defvar drover-items-fresh-interval 3
  "Seconds between two looks at the lists shown or followed, for what changed.
The headings of their items, whose state in Org changes with no word to
drover, and the list of another host the side list shows.")

(defconst drover-items-heading-budget 0.03
  "Seconds at most headings are read again for, at a time.
What is left is read a moment later, Emacs free meanwhile.")

(defvar drover-items-followed-functions nil
  "Functions returning the keys of the lists of this host to keep fresh.
Each is called with no argument, and returns the keys of conversations
whose lists someone follows though no view shows them here, as other
hosts do (see `drover-remote-items').  Their headings are looked at
every `drover-items-fresh-interval' seconds.")

(defvar drover-items--fresh-timer nil
  "The timer looking at the lists shown or followed, or nil.")

(defun drover-items--fresh-keys ()
  "Return the keys of the lists to keep fresh.
The list the side list shows in a window, of this host or another, and
the lists of this host `drover-items-followed-functions' tell."
  (let ((keys nil))
    (run-hook-wrapped 'drover-items-followed-functions
                      (lambda (function)
                        (drover-with-reporting "items followed"
                          (setq keys (append (funcall function) keys)))
                        nil))
    (when-let* ((buffer (drover-items--shown-p))
                (key (with-current-buffer buffer (drover-items--shown-key))))
      (push key keys))
    (delete-dups keys)))

(defun drover-items--keep-fresh ()
  "Look at the lists shown or followed, and tell what changed; from a timer.
The headings read before whose buffers changed since are read again,
within `drover-items-heading-budget'; an item whose heading tells
another status or title takes it, its list kept, views and the hosts
following it told.  The list of another host is asked of its host
again when it was read long ago.  With no list to look at, the timer
stops, until one shows or is followed (see `drover-items-keep-fresh')."
  (drover-with-reporting "items kept fresh"
    (setq drover-items--fresh-timer nil)
    (when-let* ((keys (drover-items--fresh-keys)))
      (let ((deadline (+ (float-time) drover-items-heading-budget))
            (behind nil))
        (drover-task-org-with-visited
          (dolist (key keys)
            (if (drover-items--there-p key)
                (when (and (featurep 'drover-remote-items) (fboundp 'drover-remote-items-keep-fresh))
                  (drover-remote-items-keep-fresh key))
              (when-let* ((list (drover-items--list key)))
                (dolist (item (plist-get list :items))
                  (when-let* ((id (plist-get item :heading))
                              ((drover-task-info-stale-p id)))
                    (if (< (float-time) deadline)
                        ;; A file of a network share not answering: read again next time.
                        (ignore-error file-error
                          (drover-task-info id))
                      (setq behind t))))
                (when (drover-items--refresh list t)
                  (drover-items--keep)
                  (drover-items--changed key))))))
        (setq drover-items--fresh-timer
              (run-at-time (if behind 0.2 drover-items-fresh-interval) nil #'drover-items--keep-fresh))))))

(defun drover-items-keep-fresh ()
  "Have the lists shown or followed looked at every few seconds, from now on.
For what shows a list or has one followed; see `drover-items--keep-fresh',
which stops by itself once no list is shown nor followed."
  (unless (timerp drover-items--fresh-timer)
    (setq drover-items--fresh-timer
          (run-at-time drover-items-fresh-interval nil #'drover-items--keep-fresh))))

;;;; Telling of a change

(defun drover-items--session-keys (key)
  "Return the keys of the live sessions showing the conversation KEY."
  (or (copy-sequence (gethash key (drover--index-engines (drover-index))))
      (and (drover-index-session key) (list key))))

(defun drover-items--changed (key)
  "Note that the list of the conversation KEY changed: tell views and lists."
  (when-let* ((keys (drover-items--session-keys key)))
    (drover-views-changed keys))
  (drover-run-hook-reporting 'drover-items-changed-hook key))

;;;; Links

(defun drover-items-parse-link (text)
  "Return the link TEXT writes, as (TARGET . DESCRIPTION), or nil when blank.
TEXT is an Org link, [[TARGET][DESCRIPTION]] or [[TARGET]], a Markdown
one, [DESCRIPTION](TARGET), or a target alone."
  (let ((text (and (stringp text) (string-trim text))))
    (cond
     ((or (null text) (string-empty-p text)) nil)
     ((string-match "\\`\\[\\[\\([^]]+\\)\\]\\(?:\\[\\([^]]*\\)\\]\\)?\\]\\'" text)
      (cons (match-string 1 text) (let ((description (match-string 2 text)))
                                    (and description (not (string-blank-p description)) description))))
     ((string-match "\\`\\[\\([^]]*\\)\\](\\([^) \t\n]+\\))\\'" text)
      (cons (match-string 2 text) (let ((description (match-string 1 text)))
                                    (and (not (string-blank-p description)) description))))
     (t (cons text nil)))))

(defun drover-items-heading-id (text)
  "Return the Org ID TEXT names, or nil.
TEXT is the ID itself, id:ID, or an Org or Markdown link to id:ID."
  (let* ((link (drover-items-parse-link text))
         (target (car link))
         (id (cond ((null target) nil)
                   ((string-prefix-p "id:" target) (substring target 3))
                   ((and (null (cdr link)) (not (string-search ":" target))) target)
                   ((string-match-p drover-items--id-regexp target) target))))
    (when id
      (let ((id (car (split-string id "::"))))
        (and (string-match-p drover-items--id-regexp id) id)))))

(defun drover-items--session-link-known-p (conversation)
  "Return non-nil when drover knows the session CONVERSATION names.
CONVERSATION is a plist of `drover-links-parse'.  A conversation of this
host is known when a session listed or archived shows it; one of
another host, when a session of that host shows it."
  (map-let (:engine :id :host) conversation
    (if (and host (not (drover-host-local-p host)))
        (seq-some (lambda (session)
                    (and (drover-session-host session)
                         (or (string-equal-ignore-case (drover-session-host session) host)
                             (string-equal-ignore-case (drover-host-label (drover-session-host session)) host))
                         (eq (drover-session-engine session) engine)
                         (equal (drover-session-engine-id session) id)))
                  (drover-index-sessions))
      (let ((key (cons engine id)))
        (or (gethash key (drover--index-engines (drover-index)))
            (drover-archived-conversation key))))))

(defun drover-items--session-link-problem (conversation)
  "Say why CONVERSATION, a plist of `drover-links-parse', is no session, or nil.
Nil for one drover knows (see `drover-items--session-link-known-p').
One of this host it does not know, of an engine that finds its
conversations by identifier (:directory of `drover-register-engine'),
returns (:conversation CONVERSATION), to ask the engine: drover lists
the newest of OpenCode's sessions alone, the service keeping the
others, archived ones too."
  (cond ((drover-items--session-link-known-p conversation) nil)
        ((and (not (and (plist-get conversation :host)
                        (not (drover-host-local-p (plist-get conversation :host)))))
              (functionp (drover-engine-property (plist-get conversation :engine) :directory)))
         (list :conversation conversation))
        (t "names a session drover does not know")))

(defun drover-items--link-problem (link directory)
  "Say why LINK cannot be what it says, or nil when it can be.
LINK is (TARGET . DESCRIPTION).  A link to an ID returns (:id ID), the
heading to look for; a link to a conversation of this host drover does
not know, (:conversation CONVERSATION), to ask its engine of (see
`drover-items--session-link-problem').  A relative file name is of
DIRECTORY."
  (let* ((target (car link))
         (type (and (string-match "\\`\\([A-Za-z][A-Za-z0-9+.-]*\\):" target)
                    (match-string 1 target)))
         (path (and type (substring target (1+ (length type))))))
    (cond
     ((member (downcase (or type "")) '("http" "https")) nil)
     ;; A file name before a type, as Org reads a link: c:/… is a file of Windows.
     ((or (file-name-absolute-p target)
          (and (null type) (string-match-p "\\`\\(?:~\\|\\./\\|\\.\\./\\)" target)))
      (drover-items--file-problem target directory))
     ((null type)
      "names no link type: give a link, such as https://… or [[id:ID]]")
     ((equal type "id")
      (let ((id (car (split-string path "::"))))
        (if (string-match-p drover-items--id-regexp id)
            (list :id id)
          (format "%s is no Org ID" (drover-bound-line id 60)))))
     ((equal type drover-links-type)
      (let ((conversation (drover-links-parse path)))
        (if (null conversation)
            "names no conversation: agent-session:ENGINE/ID"
          (drover-items--session-link-problem conversation))))
     ((assoc type drover-links-front-end-types)
      (let ((conversation (drover-links-parse path (nth 2 (assoc type drover-links-front-end-types)))))
        (if conversation
            (drover-items--session-link-problem conversation)
          "names a session drover does not know")))
     ((string-prefix-p "file" type)
      (if (member type (org-link-types))
          (drover-items--file-problem path directory)
        (format "has a type Org does not know, %s" type)))
     ((member type (org-link-types)) nil)
     (t (format "has a type Org does not know, %s" type)))))

(defun drover-items--file-problem (path directory)
  "Say why the file PATH, of an Org file link, cannot be what it says, or nil.
A relative PATH is of DIRECTORY; a search after :: is left out."
  (let* ((path (car (split-string path "::")))
         (file (expand-file-name path (or directory default-directory))))
    (cond ((file-remote-p file) "names a file of another machine, which drover does not look at")
          ((file-exists-p file) nil)
          (t (format "names a file that does not exist, %s" (abbreviate-file-name file))))))

;;;; Lists agents give

;; The items of a call, as `drover-anvil' takes them: each a plist of
;; :index, its place in the call from 1, and the fields given, as
;; received, :title, :status, :link, :next, :note, :heading, :session
;; and :id, an empty string for an optional field clearing it; :unknown,
;; the names of fields that are none; :malformed, non-nil for an item
;; that is no object.

(defconst drover-items-fields '(:title :status :link :next :note :heading :session :id)
  "The fields an item is given with.")

(defun drover-items--session-given (text)
  "Return the session TEXT names, as an item keeps it, or nil.
Nil when drover knows none.  TEXT is the key of a session of this
host's lists, BACKEND/ID, a proxy's remote:HOST/BACKEND/ID, or a link
to its conversation, agent-session:ENGINE/ID, written as Org's or
Markdown's or alone, its host named for a session of another.  A key
names a live session; a link, a conversation drover knows, live,
archived or older (see `drover-items--session-link-known-p')."
  (let* ((target (car (drover-items-parse-link text)))
         (type (and target (string-match "\\`\\([A-Za-z][A-Za-z0-9+.-]*\\):" target) (match-string 1 target)))
         (path (and type (substring target (1+ (length type)))))
         (conversation (cond ((equal type drover-links-type) (drover-links-parse path))
                             ((assoc type drover-links-front-end-types)
                              (drover-links-parse path (nth 2 (assoc type drover-links-front-end-types)))))))
    (cond
     (conversation
      (when (drover-items--session-link-known-p conversation)
        (let* ((host (plist-get conversation :host))
               (named (list :engine (plist-get conversation :engine) :id (plist-get conversation :id)
                            :host (and host (not (drover-host-local-p host)) host)))
               (found (drover-items--find-session named)))
          (plist-put (plist-put named :host (if found (drover-session-host found) (plist-get named :host)))
                     :title (and found (drover-bound-line (format "%s" (drover-session-display-title found)) 300))))))
     ((and target (string-match "\\`\\([^/]+\\)/\\(.+\\)\\'" target))
      (let* ((backend (intern-soft (match-string 1 target)))
             (rest (match-string 2 target))
             (key (cond ((not (and backend (memq backend (drover-backends)))) nil)
                        ((not (drover-backend-property backend :remote)) (cons backend rest))
                        ((string-match "\\`\\([^/]+\\)/\\(.+\\)\\'" rest)
                         (when-let* ((owner (intern-soft (match-string 1 rest))))
                           (cons backend (cons owner (match-string 2 rest)))))))
             (found (and key (drover-index-session key))))
        (and found (drover-items-session-of found)))))))

(defun drover-items--given-name (given)
  "Return how a refusal names the item GIVEN: its place in the call, and title."
  (let ((title (plist-get given :title)))
    (if (and (stringp title) (not (string-blank-p title)))
        (format "#%d \"%s\"" (plist-get given :index) (drover-bound-line title 40))
      (format "#%d" (plist-get given :index)))))

(defun drover-items--normalize (given list directory)
  "Return GIVEN checked, as (ITEM . PROBLEMS), for LIST, of DIRECTORY.
ITEM is GIVEN's fields made what an item keeps; PROBLEMS, what refuses
it, strings; an ID to look for among headings is (:id ID)."
  (let ((item (list :index (plist-get given :index)))
        (problems nil))
    (cl-flet ((problem (format-string &rest arguments)
                (push (apply #'format format-string arguments) problems))
              (text (key)
                (let ((value (plist-get given key)))
                  (cond ((not (plist-member given key)) 'absent)
                        ((or (null value) (eq value :json-false) (equal value "")) nil)
                        ((stringp value) (string-trim value))
                        (t 'malformed)))))
      (when (plist-get given :malformed)
        (problem "is not an object"))
      (dolist (name (plist-get given :unknown))
        (problem "has no field %s: an item has %s" (drover-bound-line (format "%s" name) 40)
                 (mapconcat (lambda (key) (substring (symbol-name key) 1)) drover-items-fields ", ")))
      (let ((number (plist-get given :id)))
        (when (plist-member given :id)
          (let ((number (cond ((natnump number) number)
                              ((and (stringp number) (string-match-p "\\`[0-9]\\{1,6\\}\\'" number))
                               (string-to-number number)))))
            (cond ((null number) (problem "has an id that is no number"))
                  ((not (drover-items--find list number))
                   (problem "updates item %d, which the list does not hold" number))
                  (t (setq item (plist-put item :id number)))))))
      (pcase (text :title)
        ((or 'absent 'nil) (problem "has no title"))
        ('malformed (problem "has a title that is no text"))
        (title (setq item (plist-put item :title title))))
      (pcase (text :status)
        ((or 'absent 'nil) (problem "has no status: one of %s" (mapconcat #'symbol-name drover-items-statuses ", ")))
        ('malformed (problem "has a status that is no text"))
        (status (if-let* ((symbol (seq-find (lambda (known) (equal (symbol-name known) (downcase status)))
                                            drover-items-statuses)))
                    (setq item (plist-put item :status symbol))
                  (problem "has the status %s: one of %s" (drover-bound-line status 40)
                           (mapconcat #'symbol-name drover-items-statuses ", ")))))
      (dolist (key '(:next :note))
        (pcase (text key)
          ('absent nil)
          ('malformed (problem "has a %s that is no text" (substring (symbol-name key) 1)))
          (value (setq item (plist-put item key value)))))
      (pcase (text :heading)
        ('absent nil)
        ('nil (setq item (plist-put item :heading nil)))
        ('malformed (problem "has a heading that is no text"))
        (heading (if-let* ((id (drover-items-heading-id heading)))
                     (progn (setq item (plist-put item :heading id))
                            (push (list :id id :heading t) problems))
                   (problem "has a heading that is no Org ID: %s" (drover-bound-line heading 60)))))
      (pcase (text :session)
        ('absent nil)
        ('nil (setq item (plist-put item :session nil)))
        ('malformed (problem "has a session that is no text"))
        (session (if-let* ((named (drover-items--session-given session)))
                     (setq item (plist-put item :session named))
                   (problem "names a session drover does not know, %s: give the key or the link of a session, as drover-sessions tells them"
                            (drover-bound-line session 80)))))
      (pcase (text :link)
        ('absent nil)
        ('nil (setq item (plist-put item :link nil)))
        ('malformed (problem "has a link that is no text"))
        (text (let* ((link (drover-items-parse-link text))
                     (why (drover-items--link-problem link directory)))
                (setq item (plist-put item :link link))
                (cond ((stringp why)
                       (problem "link %s %s" (drover-bound-line (car link) 60) why))
                      ((plist-get why :conversation)
                       (push (list :conversation (plist-get why :conversation) :link (car link)) problems))
                      (why (push (list :id (plist-get why :id) :link (car link)) problems)))))))
    (cons item (nreverse problems))))

(defun drover-items-check (session given callback)
  "Check GIVEN, items an agent gives SESSION's list, and call CALLBACK.
GIVEN are as `drover-anvil' takes them (see `drover-items-fields').
CALLBACK gets (ITEMS . PROBLEMS): ITEMS the items checked, PROBLEMS
what refuses the call, each a string naming its item, nil when none.
At once, or once ripgrep looked for the headings neither the buffers
visiting files nor the ID locations hold (see `drover-task-org-find'):
a link to an ID, or a heading, names a heading that must be found; and
once the engines of the conversations of this host drover does not
know, that a link names, told whether they have them (see
`drover-items--session-link-problem'), never waiting."
  (let* ((list (drover-items-list-of session))
         (directory (drover-session-local-directory session))
         (checked (mapcar (lambda (given) (drover-items--normalize given list directory)) given))
         (problems nil)
         (sought nil))
    (dolist (entry checked)
      (dolist (problem (cdr entry))
        (if (stringp problem)
            (push (format "%s %s" (drover-items--given-name (car entry)) problem) problems)
          (push (cons (car entry) problem) sought))))
    (let ((numbers (seq-keep (lambda (entry) (plist-get (car entry) :id)) checked)))
      (dolist (number (seq-uniq numbers))
        (when (> (seq-count (lambda (other) (eql other number)) numbers) 1)
          (push (format "item %d is given twice" number) problems))))
    (let* ((conversations (seq-uniq (seq-keep (lambda (entry) (plist-get (cdr entry) :conversation)) sought)))
           (ids (seq-uniq (seq-keep (lambda (entry) (plist-get (cdr entry) :id)) sought)))
           (found (make-hash-table :test #'equal))
           ;; Why an engine has no such conversation, by conversation.
           (missing (make-hash-table :test #'equal))
           (left (+ (length ids) (length conversations)))
           (done nil)
           (finish (lambda ()
                     (dolist (entry (reverse sought))
                       (if-let* ((conversation (plist-get (cdr entry) :conversation)))
                           (when-let* ((why (gethash conversation missing)))
                             (push (format "%s link %s names a session drover does not know: %s"
                                           (drover-items--given-name (car entry))
                                           (drover-bound-line (plist-get (cdr entry) :link) 60)
                                           why)
                                   problems))
                         (let ((id (plist-get (cdr entry) :id)))
                           (unless (gethash id found)
                             (push (format "%s %s names no heading of ID %s in the Org files drover reads (never those of `drover-task-refused-files')"
                                           (drover-items--given-name (car entry))
                                           (if (plist-get (cdr entry) :heading) "heading" "link")
                                           id)
                                   problems)))))
                     (funcall callback (cons (mapcar #'car checked) (nreverse problems)))))
           (one (lambda ()
                  (when (and (zerop (cl-decf left)) (not done))
                    (setq done t)
                    (funcall finish)))))
      (if (zerop left)
          (funcall finish)
        (dolist (id ids)
          (drover-task-org-find id (lambda (marker)
                                     (when marker
                                       (puthash id t found)
                                       (set-marker marker nil))
                                     (funcall one))))
        (dolist (conversation conversations)
          (drover-items--ask-conversation
           conversation
           (lambda (why)
             (when why (puthash conversation why missing))
             (funcall one))))))))

(defun drover-items--ask-conversation (conversation callback)
  "Ask the engine of CONVERSATION, of this host, whether it has it.
CONVERSATION is a plist of `drover-links-parse'.  CALLBACK gets, once,
nil when it does, else why not, a line: the engine's :directory finds
it by identifier, as OpenCode's service does, archived or not, never
waiting (see `drover-register-engine')."
  (let ((called nil)
        (function (drover-engine-property (plist-get conversation :engine) :directory)))
    (cl-flet ((answer (why)
                (unless called
                  (setq called t)
                  (drover-with-reporting "items' links"
                    (funcall callback why)))))
      (condition-case err
          (funcall function (plist-get conversation :id)
                   (lambda (_directory) (answer nil))
                   (lambda (message)
                     (answer (or (drover-bound-line (format "%s" message) 200) "its engine has none"))))
        (error (answer (drover-error-message err)))))))

(defun drover-items--update (item fields now)
  "Give ITEM the FIELDS given, a plist of `drover-items--normalize', at NOW."
  (dolist (key '(:title :status :link :next :note :heading :session))
    (when (plist-member fields key)
      (setq item (plist-put item key (plist-get fields key)))))
  (when (and (plist-member fields :heading) (null (plist-get fields :heading)))
    (setq item (plist-put item :heading-title nil)))
  (drover-items--bound (plist-put item :updated now)))

(defun drover-items-set (session items &optional call)
  "Keep ITEMS, checked by `drover-items-check', in SESSION's list; return it.
An item with an :id updates the item of that number, the fields it
gives replacing those it had; another is added, its number the next
one.  The items ITEMS do not give stay, every one: a list holds as
many items as it is given, and none makes room for another.  With
CALL, ITEMS are those a call of an agent's tool gave: one that gave the
list as a whole is noted on it (:whole), for the session's view to tell
that call in a transcript (see `drover-items-call-whole-p').  The file
is written before this
returns; signal an error, keeping nothing, when it cannot be.  SESSION
is one of this host: the list of another's is given to its host."
  (when (drover-session-host session)
    (error "The list of %s is kept on %s" (drover-session-display-title session)
           (drover-host-label (drover-session-host session))))
  (let* ((table (drover-items-load))
         (key (drover-items--key session))
         (old (gethash key (drover-items--table-lists table)))
         (list (if old (copy-tree old) (list :key key :next 1 :items nil)))
         (now (float-time))
         (added nil))
    (dolist (fields items)
      (if-let* ((number (plist-get fields :id)))
          (setf (plist-get list :items)
                (mapcar (lambda (item)
                          (if (eql (plist-get item :id) number) (drover-items--update item fields now) item))
                        (plist-get list :items)))
        (let ((number (plist-get list :next)))
          (setf (plist-get list :next) (1+ number))
          (push (drover-items--update (list :id number :created now) fields now) added))))
    (setf (plist-get list :items) (append (plist-get list :items) (nreverse added)))
    (when (and call (drover-items-given-whole-p list (mapcar (lambda (fields) (plist-get fields :id)) items)))
      (setf (plist-get list :whole)
            (apply #'max 0 (mapcar (lambda (item) (plist-get item :id)) (plist-get list :items)))))
    (setf (plist-get list :updated) now
          (plist-get list :title) (drover-bound-line (format "%s" (drover-session-display-title session)) 300))
    (puthash key list (drover-items--table-lists table))
    (drover-items--refresh list)
    (condition-case err
        (drover-items--save)
      (error (if old
                 (puthash key old (drover-items--table-lists table))
               (remhash key (drover-items--table-lists table)))
             (signal (car err) (cdr err))))
    (drover-items--changed key)
    list))

;;;; Pieces handed over

;; The user quotes a piece of a session in a prompt sent to another
;; session, and says the session quoted is to know (see
;; `drover-handoff-over').  Its list then tells where the piece went:
;; the item the piece is about records the session that took it, or,
;; when it has a heading, that session serves the heading; a piece no
;; item is about becomes an item.  The host's cheap model finds the
;; item, from the piece and the titles of the items, never waited for.

(defconst drover-items--match-system
  "You match a piece of a conversation with the items of a list of work.  Answer with the number of the one item the piece is about, or 0 when it is about none of them.  Answer with the number alone."
  "The instructions of the cheap model matching a piece handed over to an item.")

(defun drover-items--match-prompt (piece items)
  "Return the prompt asking which of ITEMS the text PIECE is about."
  (concat "Items:\n"
          (mapconcat (lambda (item)
                       (format "%d. %s" (plist-get item :id)
                               (drover-bound-line (plist-get item :title) drover-items-title-limit)))
                     items "\n")
          "\n\nPiece:\n"
          (string-limit piece drover-items-piece-limit)))

(defun drover-items--matched (answer items)
  "Return the item of ITEMS that ANSWER, the cheap model's, names, or nil.
The first number ANSWER writes, when it is the number of one of ITEMS."
  (when (and (stringp answer) (string-match "[0-9]\\{1,6\\}" answer))
    (let ((number (string-to-number (match-string 0 answer))))
      (seq-find (lambda (item) (eql (plist-get item :id) number)) items))))

(defun drover-items--piece-title (piece)
  "Return the title of an item made of PIECE: its first line saying something."
  (or (seq-some (lambda (line)
                  (let ((line (string-trim (replace-regexp-in-string "\\`[ \t]*\\(?:[-*+>#]+\\|[0-9]+[.)]\\)[ \t]+" ""
                                                                     line))))
                    (and (string-match-p "[[:alnum:]]" line)
                         (drover-bound-line line drover-items-handed-title-limit))))
                (split-string piece "[\n\r]+" t))
      "A piece handed over"))

(defun drover-items--handed-over (session piece target number)
  "Keep in SESSION's list that PIECE went to the session TARGET.
Return what was kept.  NUMBER is the number of the item PIECE is about,
nil for none: that item records TARGET as its session, and goes there
from then on (see `drover-items-goes'); when it has a heading, TARGET
is linked to the heading as its task too (see `drover-task-link');
without an item, or when the list no longer holds it, a new item, open,
titled from PIECE, records TARGET.  A session without a list gets one.
Return a plist: :number and :title, the item's, :added, non-nil for a
new item, :heading, the Org ID of its heading when TARGET serves it;
signal an error when the list cannot keep it."
  (let* ((list (drover-items-list-of session))
         (item (and number (drover-items--find list number)))
         (heading (and item (plist-get item :heading))))
    (cond
     (heading
      (drover-task-link (drover-items--session-record target) heading)
      ;; On its item too: it tells where the item went, which the sessions of its heading do not.
      (drover-items-set session (list (list :id (plist-get item :id) :session target)))
      (list :number (plist-get item :id) :title (plist-get item :title) :heading heading))
     (item
      (drover-items-set session (list (list :id (plist-get item :id) :session target)))
      (list :number (plist-get item :id) :title (plist-get item :title)))
     (t
      (let ((fields (list :title (drover-items--piece-title piece) :status 'open :session target)))
        (let* ((kept (drover-items-set session (list fields)))
               (added (car (last (plist-get kept :items)))))
          (list :number (plist-get added :id) :title (plist-get added :title) :added t)))))))

(defun drover-items-hand-over (session piece target callback)
  "Note in the list of SESSION that PIECE, a text of it, was handed over.
To the session TARGET.  SESSION is one of this host; TARGET the session
that took PIECE, as an item keeps one (see `drover-items-session-of').
The item PIECE is about is found by this host's cheap model
\\(`drover-cheap-generate'), given PIECE and the titles of the items
not done, never waited for; when it names none, fails, does not answer
within `drover-items-match-timeout' seconds, or the list has no such
item, PIECE becomes an item (see `drover-items--handed-over').
CALLBACK is called once, at once or later, with what was kept, a plist
of :number, :title, :added and :heading, or with (:failure WHY)."
  (when (drover-session-host session)
    (error "The list of %s is kept on %s" (drover-session-display-title session)
           (drover-host-label (drover-session-host session))))
  (let* ((list (drover-items-list-of session))
         (candidates (progn
                       (when list
                         (drover-items--refresh list))
                       (seq-remove #'drover-items-closed-p (plist-get list :items))))
         (settled nil)
         (keep (lambda (item)
                 (unless settled
                   (setq settled t)
                   (funcall callback
                            (condition-case err
                                (drover-items--handed-over session piece target (plist-get item :id))
                              (error (list :failure (or (drover-bound-line (drover-error-message err))
                                                        "failed")))))))))
    (if (null candidates)
        (funcall keep nil)
      (condition-case nil
          (progn
            (require 'drover-cheap)
            (let* ((timer nil)
                   (cancel (drover-cheap-generate
                            (drover-items--match-prompt piece candidates) drover-items--match-system
                            (lambda (result)
                              (drover-with-reporting "piece handed over"
                                (when (timerp timer)
                                  (cancel-timer timer))
                                (funcall keep (drover-items--matched (plist-get result :text) candidates))))
                            :timeout 20 :attempts 2)))
              ;; A model that never answers holds nothing back.
              (unless settled
                (setq timer (run-at-time drover-items-match-timeout nil
                                         (lambda ()
                                           (drover-with-reporting "piece handed over"
                                             (when (functionp cancel)
                                               (funcall cancel))
                                             (funcall keep nil))))))))
        (error (funcall keep nil))))))

;;;; The side list

;; One buffer shows the list of the session the user is on, in a side
;; window on the side opposite to the sidebar's, in the sidebar's look:
;; its face, its highlight for a cursor, its side window's settings,
;; and the functions measuring and cutting its lines in pixels (see
;; `drover-list-sidebar-look').  An item is a section of Magit's, its
;; line its heading and its details its body, hidden until TAB shows
;; them.  A line begins with its glyphs, at the window's edge, as the
;; sidebar's do; the lines of a body begin with an invisible character
;; (`drover-list--line-start'), so that a hidden body draws nothing.

(defvar drover-prompt-quote-function)

(defclass drover-items-item-section (magit-section) ()
  "The section of an item in the side list of items; its value is its number.")

(defclass drover-items-draft-section (magit-section) ()
  "The section of a draft in the side list; its value is (draft . NUMBER).
See `drover-drafts'.")

(defclass drover-items-note-section (magit-section) ()
  "The section of a line of the side list that is no item.
Its value names what the line says: `none', `there' or `no-session'.  A row as an item's is, so that point reaches it.")

(defvar-local drover-items--view-key nil
  "The key of the list the side list shows, or nil while it shows no session.
The key of a conversation of this host, or of a session of another (see
`drover-items--key').  Read through `drover-items--shown-key'.")

(defvar-local drover-items--view-session nil
  "The key of the session the side list shows the list of, or nil.")

(defvar-local drover-items--sought nil
  "IDs of headings the side list looked for with ripgrep, a hash table.")

(defvar-local drover-items--width nil
  "The width in pixels lines could take as the side list was drawn last.")

(defvar-local drover-items--stale nil
  "Non-nil when what the side list shows changed while no window showed it.
It is then drawn again as a window shows it.")

(defvar-local drover-items--drawn nil
  "What the side list drew last depends on, as (SERIAL KEYS HEADINGS).
SERIAL is `drover-fetched-serial' then, KEYS the keys of the sessions
drawn, the one whose list it is and those serving headings, HEADINGS
the Org IDs of the headings of its items.  See `drover-items--on-change'.")

(defun drover-items--shown-key ()
  "Return the key of the list the side list, the current buffer, shows, or nil.
`drover-items--view-key'; unset while a session shows, it is set anew
from that session.  The side list an older drover made of a session of
another host held none: its buffer lives through an update of drover,
and went on showing that session without its list, whatever was read."
  (or drover-items--view-key
      (when drover-items--view-session
        (setq drover-items--view-key
              (if (drover-items--there-p drover-items--view-session)
                  drover-items--view-session
                (when-let* ((record (drover-index-session drover-items--view-session)))
                  (drover-items--key record)))))))

(defun drover-items-shows-p (key)
  "Return non-nil when a window shows the side list showing the list of KEY.
For what keeps such a list read (see `drover-remote-items--retry')."
  (when-let* ((buffer (drover-items--shown-p)))
    (equal (with-current-buffer buffer (drover-items--shown-key)) key)))

(defun drover-items--buffer (&optional create)
  "Return the buffer of the side list of items, or nil.
With CREATE, it is made when missing."
  (or (get-buffer drover-items-buffer-name)
      (when create
        (with-current-buffer (get-buffer-create drover-items-buffer-name)
          (drover-items-mode)
          (current-buffer)))))

(defun drover-items--side ()
  "Return the side of the frame the side list of items shows on.
The one opposite to the sidebar's (see `drover-list-side-window-side')."
  (if (eq drover-list-side-window-side 'right) 'left 'right))

(defun drover-items--side-window (&optional frame)
  "Return the side window showing the side list of items on FRAME, or nil.
FRAME defaults to the selected frame."
  (when-let* ((buffer (drover-items--buffer)))
    (seq-find (lambda (window) (window-parameter window 'window-side))
              (get-buffer-window-list buffer nil (or frame (selected-frame))))))

(defun drover-items--view-record ()
  "Return the session the side list shows the list of, or nil when it is gone."
  (or (and drover-items--view-session (drover-index-session drover-items--view-session))
      (when-let* ((key (drover-items--shown-key))
                  (keys (drover-items--session-keys key)))
        (drover-index-session (car keys)))))

(defun drover-items--session-at-point ()
  "Return the session the side list shows the list of, or nil.
The value of `drover-session-at-point-function' in the side list."
  (drover-items--view-record))

;;;;; Lines

(defun drover-items--glyph (icons key face)
  "Return the icon ICONS gives KEY, in FACE; \"?\" for a key without one."
  (drover-face (or (alist-get key icons) "?") face))

(defun drover-items--status-face (status)
  "Return the face of STATUS, an item's."
  (pcase status
    ('open 'drover-items-open)
    ('blocked 'drover-items-blocked)
    ('scheduled 'drover-items-scheduled)
    ('done 'drover-items-done)
    ('decided 'drover-items-decided)
    (_ 'default)))

(defun drover-items--status-glyph (status)
  "Return the icon of STATUS, an item's, in its face.
See `drover-items-status-icons'."
  (drover-items--glyph drover-items-status-icons status (drover-items--status-face status)))

(defun drover-items--goes-glyph (item)
  "Return the icon of where ITEM goes, or nil for one that stays or goes nowhere.
In `opencode-setting-chosen' while the session is still to be told (see
`drover-items--to-send-p'), which applying does, else dimmed, in
`opencode-setting-inherited'.  See `drover-items-destination-icons'."
  (when-let* ((goes (drover-items--leaves item)))
    (drover-items--glyph (list (cons goes (drover-items--destination-icon goes))) goes
                         (if (drover-items--to-send-p item) 'opencode-setting-chosen 'opencode-setting-inherited))))

(defun drover-items--goes-words (item)
  "Return where ITEM goes in words, as tooltips and details tell it.
With when its session was told, or that applying is to tell it; for an
item another session took, that session's title."
  (let ((goes (drover-items-goes item))
        (sent (plist-get item :sent)))
    (cond ((null goes) (format "nowhere: it is %s" (drover-items-item-status item)))
          ((eq goes 'taken)
           (if-let* ((session (drover-items-taker item)))
               (format "%s: %s" (alist-get goes drover-items--destination-labels)
                       (drover-list--one-line (drover-session-display-title session)))
             (alist-get goes drover-items--destination-labels)))
          ((eq (car sent) goes)
           (format "%s, told %s" (alist-get goes drover-items--destination-labels)
                   (format-time-string "%b %-e %H:%M" (cdr sent))))
          ((drover-items--to-send-p item)
           (format "%s, once applied" (alist-get goes drover-items--destination-labels)))
          (t (alist-get goes drover-items--destination-labels)))))

(defun drover-items--session-words (session)
  "Return how SESSION, which took an item or serves its heading, stands, in words.
\"archived\" for one archived, else the label of its status."
  (if (drover-session-archived session)
      "archived"
    (opencode-session-status-label (drover-session-status session))))

(defun drover-items--session-glyph (session)
  "Return the glyph of SESSION, which took an item or serves its heading.
That of its status, as lists draw it, or the archive's glyph for one
archived, dimmed (`opencode-session-archived'); its tooltip names the
session and tells how it stands, in words."
  (propertize (if (drover-session-archived session)
                  (opencode-archived-glyph)
                (opencode-session-status-glyph (drover-session-status session)))
              'help-echo (format "%s: %s" (drover-list--one-line (drover-session-display-title session))
                                 (drover-items--session-words session))))

(defconst drover-items--sessions-shown 3
  "Sessions of an item whose glyphs a line shows at most.")

(defun drover-items--metrics (items)
  "Return the measures the lines of ITEMS are drawn with, as a plist.
:width, the pixels a line may take; :space, the width of a space;
:char, that of an average character; :status-cell, :goes-cell and
:session-cell, the cells of the icons of statuses, of where items go
and of the sessions serving them (see `drover-list--cell'), so
that titles line up whatever the icons; :number, the width of the
widest number; :title-start, where titles begin."
  (let* ((space (drover-list--pixel-width " "))
         (goes-cell (drover-list--cell
                     (mapcar (lambda (goes)
                               (drover-items--glyph (list (cons goes (drover-items--destination-icon goes))) goes
                                                    'opencode-setting-chosen))
                             (append drover-items-destinations '(taken)))))
         (status-cell (drover-list--cell (mapcar #'drover-items--status-glyph drover-items-statuses)))
         (session-cell (drover-list--cell
                        (cons (opencode-archived-glyph)
                              (mapcar #'opencode-session-status-glyph
                                      (seq-uniq (append drover-status-order
                                                        (mapcar #'car opencode-session-status-icons)))))))
         (number (apply #'max 0 (mapcar (lambda (item)
                                          (drover-list--pixel-width (drover-items--number-text item)))
                                        items))))
    (list :width (drover-list--line-width)
          :space space
          :char (drover-list--char-width)
          :goes-cell goes-cell
          :status-cell status-cell
          :session-cell session-cell
          :number number
          :title-start (+ (car status-cell) (cdr status-cell) space
                          (car goes-cell) (cdr goes-cell) space
                          number space))))

(defun drover-items--number-text (item)
  "Return the number of ITEM, dimmed."
  (drover-face (format "%d" (plist-get item :id)) 'drover-dim))

(defun drover-items--help (item)
  "Return the tooltip of the line of ITEM.
Its title, its status, where it goes and its next step."
  (drover-bound-lines
   (string-join (delq nil (list (format "%d. %s" (plist-get item :id) (plist-get item :title))
                                (format "%s, goes %s" (drover-items-item-status item) (drover-items--goes-words item))
                                (and (plist-get item :next) (concat "Next: " (plist-get item :next)))))
                "\n")
   6))

(defun drover-items--line (item metrics)
  "Return the line of ITEM, drawn with METRICS, and whether its title is whole.
As (LINE . WHOLE).  The icon of its status, the icon of where it goes
when it leaves its session, in a cell left blank for one that stays, so
that numbers and titles line up, its number, dimmed, then its title,
cut to the room left as the sidebar
cuts its rows, and at the end of the line the glyphs of its sessions,
the one that took it and those serving its heading (see
`drover-items-sessions'), `drover-items--sessions-shown' at most, then
how many more."
  (let* ((width (plist-get metrics :width))
         (space (plist-get metrics :space))
         (title-start (plist-get metrics :title-start))
         (number (drover-items--number-text item))
         (prefix (concat (propertize (drover-list--in-cell (drover-items--status-glyph (drover-items-item-status item))
                                                           (plist-get metrics :status-cell))
                                     'help-echo (symbol-name (drover-items-item-status item)))
                         " "
                         (drover-list--in-cell (or (drover-items--goes-glyph item) "") (plist-get metrics :goes-cell))
                         " "
                         (drover-list--pad (- (plist-get metrics :number) (drover-list--pixel-width number)))
                         number
                         " "))
         (sessions (drover-items-sessions item))
         (shown (seq-take sessions drover-items--sessions-shown))
         (more (- (length sessions) (length shown)))
         (tail (and sessions
                    (concat (mapconcat (lambda (session)
                                         (drover-list--in-cell (drover-items--session-glyph session)
                                                               (plist-get metrics :session-cell)))
                                       shown "")
                            (if (> more 0) (drover-face (format "+%d" more) 'drover-dim) ""))))
         (tail-width (if tail (drover-list--pixel-width tail) 0))
         (tail-start (- width tail-width))
         ;; The sessions give way to the title in a window too narrow for both.
         (tail (and tail (> tail-start (+ title-start (* 4 (plist-get metrics :char)))) tail))
         (room (- (if tail (- tail-start space) width) title-start))
         (title (let ((title (drover-list--one-line (plist-get item :title))))
                  (if (drover-items-closed-p item) (drover-face title 'drover-dim) title)))
         (cut (drover-list--truncate title room))
         (line (car (drover-list--assemble
                     (append (list (drover-list--text-segment prefix 0)
                                   (drover-list--text-segment cut title-start))
                             (and tail (list (list 'align tail-start)
                                             (drover-list--text-segment tail tail-start))))))))
    (cons (drover-list--put-help line (drover-items--help item)) (eq cut title))))

(defun drover-items--details (item whole)
  "Return the details of ITEM, as a list of (LABEL TEXT LINES FACE).
What its line cuts or leaves out: its title, unless WHOLE, where it
goes and its status in words, its next step, its note, its link, its
heading, its sessions and the place of its heading.  Each thing once:
a link to its heading is the heading, and an item another session took
tells no place it goes, its first session telling it took the item.  A
session shows its glyph, how it stands in words, which the glyph alone
does not tell, then its title, dimmed for one archived, on a line of
its own where the window is too narrow for both.  TEXT takes at most
LINES lines, wrapped; FACE, if any, is that of TEXT."
  (let* ((told (drover-items-heading-told item))
         (sessions (drover-items-sessions item))
         (taken (and (eq (drover-items-goes item) 'taken) sessions t))
         (details nil))
    (cl-flet ((add (label text lines &optional face)
                (when (and text (not (string-blank-p text)))
                  (push (list label text lines face) details))))
      (unless whole
        (add "Title" (plist-get item :title) 4))
      (add "Status" (symbol-name (drover-items-item-status item)) 1
           (drover-items--status-face (drover-items-item-status item)))
      (unless taken
        (add "Goes" (drover-items--goes-words item) 2))
      (add "Next" (plist-get item :next) 4)
      (add "Note" (plist-get item :note) drover-items-note-lines)
      (unless (drover-items--link-names-heading-p item)
        (add "Link" (when-let* ((link (plist-get item :link)))
                      (if (cdr link) (concat (cdr link) "\n" (car link)) (car link)))
             4))
      (add "Heading" (when told
                       (let ((title (or (drover-items--heading-title item) (plist-get item :heading))))
                         (if (cdr told) title (concat title ", not found"))))
           2 (and (not (cdr told)) 'drover-dim))
      (let ((first taken))
        (dolist (session sessions)
          (add "Session" (let ((title (drover-list--one-line (drover-session-display-title session))))
                           (concat (drover-items--session-glyph session) " "
                                   (drover-face (concat (downcase (drover-items--session-words session))
                                                        (if first ", took it" ""))
                                                'drover-dim)
                                   (drover-face " · " 'drover-dim)
                                   (if (drover-session-archived session) (drover-face title 'drover-dim) title)))
               2)
          (setq first nil)))
      (add "Place" (plist-get (plist-get item :place) :name) 2))
    (nreverse details)))

(defun drover-items--insert-details (item metrics whole)
  "Insert the details of ITEM under its title, drawn with METRICS.
As the list draws those of a session it expands: each label followed by
its text, wrapped to the window, or, where that leaves fewer than 30
characters, as in a side window, the texts under their labels.  WHOLE
is non-nil when the line of ITEM shows its title whole.  Every line
begins with `drover-list--line-start'."
  (drover-items--insert-detail-lines (drover-items--details item whole) metrics))

(defun drover-items--insert-detail-lines (details metrics)
  "Insert DETAILS, a list of (LABEL TEXT LINES FACE), laid out with METRICS.
Each label followed by its text, wrapped to the window, or, where that
leaves fewer than 30 characters, the texts under their labels; TEXT
takes at most LINES lines, in FACE when non-nil.  Every line begins
with `drover-list--line-start'.  They are inserted at once, as each
insertion runs the change hooks of the buffer."
  (let* ((x (plist-get metrics :title-start))
         (width (plist-get metrics :width))
         (details (mapcar (pcase-lambda (`(,label . ,rest)) (cons (drover-face label 'drover-dim) rest))
                          details))
         (values-x (+ x (* 2 (plist-get metrics :char))
                      (apply #'max 0 (mapcar (lambda (detail) (drover-list--pixel-width (car detail))) details))))
         (stacked (< (- width values-x) (* 30 (plist-get metrics :char))))
         (text-x (if stacked x values-x))
         (inserted nil))
    (cl-flet ((line (&rest parts)
                (push (apply #'concat drover-list--line-start (append parts '("\n"))) inserted)))
      (pcase-dolist (`(,label ,text ,lines ,face) details)
        (let* ((room (- width text-x))
               (texts (if (eql lines 1)
                          (list (drover-list--truncate (drover-list--one-line text) room))
                        (drover-list--wrap text room lines)))
               (texts (mapcar (lambda (text) (if face (drover-face text face) text)) texts)))
          (if stacked
              (line (drover-list--align x) label)
            (line (drover-list--align x) label (drover-list--align values-x) (or (car texts) ""))
            (setq texts (cdr texts)))
          (dolist (text texts)
            (line (drover-list--align text-x) text)))))
    (insert (apply #'concat (nreverse inserted)))))

(defun drover-items--note-line (text metrics &optional face)
  "Return TEXT as a line of the side list saying something, cut to METRICS.
In FACE, dimmed by default."
  (drover-list--truncate (drover-face text (or face 'drover-dim)) (plist-get metrics :width)))

;;;;; Drafts

;; The side list shows the drafts of the session above its items: those
;; still to send, and those that went lately (see `drover-drafts').
;; Claude Code in a terminal shows no draft its agent writes; here the
;; user reads it, opens it in a buffer of its own (RET), approves it,
;; sends it or discards it.

(declare-function drover-drafts--key "drover-drafts" (session))
(declare-function drover-drafts--list "drover-drafts" (key))
(declare-function drover-drafts--there-p "drover-drafts" (key))
(declare-function drover-drafts-shown "drover-drafts" (list))
(declare-function drover-drafts-line "drover-drafts" (draft))
(declare-function drover-drafts-details "drover-drafts" (draft))
(declare-function drover-drafts-edit "drover-drafts" ())
(declare-function drover-drafts-send-now "drover-drafts" ())
(declare-function drover-drafts-approve-toggle "drover-drafts" ())
(declare-function drover-drafts-discard-at-point "drover-drafts" ())
(declare-function drover-drafts-remove-file-at-point "drover-drafts" ())
(declare-function drover-drafts-edit-recipients "drover-drafts" ())
(declare-function drover-remote-drafts-want "drover-remote-drafts" (key))
(defvar drover-drafts-at-point-function)
(defvar drover-drafts-files-count)

(defun drover-items--insert-drafts (metrics shown)
  "Insert the drafts of the session the side list shows, drawn with METRICS.
Those to show (see `drover-drafts-shown'), each a row, its details
under it, hidden unless its value is among SHOWN.  The drafts of a
session of another host are read from there when not yet.  Return
non-nil when there were some."
  (when-let* ((record (drover-items--view-record))
              ((require 'drover-drafts nil t))
              (key (drover-drafts--key record))
              (list (progn
                      (when (and (drover-drafts--there-p key) (featurep 'drover-remote)
                                 (require 'drover-remote-drafts nil t))
                        (drover-remote-drafts-want key))
                      (drover-drafts--list key)))
              (drafts (drover-drafts-shown list)))
    (drover-items--insert-note 'drafts (drover-items--note-line "Drafts" metrics))
    (dolist (draft drafts)
      (let ((value (cons 'draft (plist-get draft :id))))
        (magit-insert-section (drover-items-draft-section value (not (member value shown)))
          (drover-list--insert-heading (drover-list--truncate (drover-drafts-line draft) (plist-get metrics :width)))
          (drover-items--insert-detail-lines
           (mapcar (pcase-lambda (`(,label . ,text))
                     (list label text (pcase label ((or "Text" "Plan") 30) ("Files" (* 2 drover-drafts-files-count)) (_ 3)) nil))
                   (drover-drafts-details draft))
           metrics))))
    (drover-items--insert-note 'items (drover-items--note-line "Items" metrics))
    t))

(defun drover-items--draft-at-point ()
  "Return the draft of the row at point in the side list, or nil.
As (SESSION . NUMBER)."
  (when-let* ((row (drover-items--row-at-point))
              ((cl-typep row 'drover-items-draft-section))
              (record (drover-items--view-record)))
    (cons record (cdr (oref row value)))))

(defun drover-items--drafts-changed (key _number)
  "Draw the side list again when it shows the drafts of KEY.
On `drover-drafts-changed-hook'.  Hidden, it is drawn as it is shown
again."
  (when-let* ((buffer (drover-items--buffer)))
    (with-current-buffer buffer
      (when-let* ((record (drover-items--view-record))
                  ((equal (drover-drafts--key record) key)))
        (if (drover-items--shown-p)
            (drover-items--draw)
          (setq drover-items--stale t))))))

(add-hook 'drover-drafts-changed-hook #'drover-items--drafts-changed)

;;;;; Drawing

(defun drover-items--rows ()
  "Return the sections of the rows of the side list, in order.
Those of its items, and of the lines saying something of the list."
  (and magit-root-section (oref magit-root-section children)))

(defun drover-items--sections ()
  "Return the sections of the items of the side list, in order."
  (seq-filter (lambda (section) (cl-typep section 'drover-items-item-section))
              (drover-items--rows)))

(defun drover-items--row-at-point ()
  "Return the section of the row of the side list at point, or nil."
  (let ((section (magit-current-section)))
    (while (and section (oref section parent) (not (eq (oref section parent) magit-root-section)))
      (setq section (oref section parent)))
    (and section (not (eq section magit-root-section)) section)))

(defun drover-items--quote-region (start end)
  "Return the items of the side list between START and END, quoted.
As a prompt quotes them.  The value of `drover-prompt-quote-function'
in the side list: each item whose line or details the region touches,
whole and once, shown with its details or not, as `drover-items-quote'
writes them; nil when it touches none, as on a line that is no item."
  (when-let* ((key (drover-items--shown-key))
              (list (drover-items--list key))
              (numbers (seq-keep (lambda (section)
                                   (and (<= (oref section start) end)
                                        (> (oref section end) start)
                                        (oref section value)))
                                 (drover-items--sections))))
    (drover-items-quote (drover-items--view-record) list
                        (seq-filter (lambda (item) (memql (plist-get item :id) numbers))
                                    (plist-get list :items)))))

(defun drover-items--insert-note (value &rest lines)
  "Insert LINES as a row of the side list that is no item, named VALUE.
A section of its own, as an item's line is: point reaches it, where its
highlight shows it, as it reaches every line of the side list."
  (magit-insert-section (drover-items-note-section value)
    (drover-list--insert-heading (string-join lines "\n"))))

(defun drover-items--section (number)
  "Return the section of the item NUMBER in the side list, or nil."
  (seq-find (lambda (section) (eql (oref section value) number)) (drover-items--sections)))

(defun drover-items--id-at-point ()
  "Return the number of the item at point in the side list, or nil."
  (let ((section (magit-current-section)))
    (while (and section (not (cl-typep section 'drover-items-item-section)))
      (setq section (oref section parent)))
    (and section (oref section value))))

(defun drover-items--item-at-point ()
  "Return the item at point in the side list, or signal."
  (let ((number (or (drover-items--id-at-point) (user-error "No item at point"))))
    (or (when-let* ((key (drover-items--shown-key)))
          (drover-items--find (drover-items--list key) number))
        (user-error "No item %d" number))))

(defun drover-items--seek (list)
  "Look for the headings of the items of LIST found nowhere yet.
Once for each session shown; each found has the side list drawn again.
The headings of another host's list are that host's to look for."
  (let ((buffer (current-buffer)))
    (dolist (item (and (not (plist-get list :host)) (plist-get list :items)))
      (when-let* ((id (plist-get item :heading))
                  ((not (gethash id drover-items--sought)))
                  ((null (drover-items-heading-info item))))
        (puthash id t drover-items--sought)
        (drover-task-org-find id (lambda (marker)
                                   (drover-with-reporting "items side list"
                                     (when marker
                                       (set-marker marker nil)
                                       (when (buffer-live-p buffer)
                                         (with-current-buffer buffer
                                           (drover-items--draw)))))))))))

(defun drover-items--draw ()
  "Draw the side list anew for the session it shows, point kept on its row.
What follows the user and the sessions is set up again, should it have
been lost while the side list lived (see `drover-items--watch').
A line per item (see `drover-items--line'), its details under it,
hidden unless they showed; a session without a list has one line
saying so, and so
has a session of another host whose list is not read yet, or cannot be
\(see `drover-items--there-note').  The session is not named: the side
list shows the list of the session the user is on.  Every line that is
no item is a row too (see `drover-items--insert-note').  Such a list
is asked of its host whenever the side list is drawn without it (see
`drover-items--want-there'), whatever the host could tell as the session
was first shown."
  (let* ((inhibit-read-only t)
         ;; Drawing, often from a timer, must not end the user's region.
         (deactivate-mark nil)
         (record (drover-items--view-record))
         (key (drover-items--shown-key))
         (there (and key (drover-items--there-p key)))
         (list (progn
                 (when there
                   (drover-items--want-there key))
                 (and key (drover-items--list key))))
         (items (plist-get list :items))
         (windows (get-buffer-window-list nil 'nomini t))
         (here (when-let* ((row (drover-items--row-at-point))) (oref row value)))
         (starts (mapcar (lambda (window)
                           (cons window (count-lines (point-min) (window-start window))))
                         windows))
         (shown (seq-keep (lambda (section) (and (not (oref section hidden)) (oref section value)))
                          (seq-filter (lambda (section)
                                        (or (cl-typep section 'drover-items-item-section)
                                            (cl-typep section 'drover-items-draft-section)))
                                      (drover-items--rows)))))
    (drover-items--watch)
    ;; Before measuring, which is for the width the fringes leave.
    (mapc #'drover-list--set-up-side-window windows)
    (drover-list--measure-begin)
    (when (and list (drover-items--refresh list))
      (drover-items--told-changed list))
    (when list
      (drover-items-want-archived list))
    (drover-items-with-serving
      (let ((metrics (drover-items--metrics items))
            ;; Its session not listed now is drawn again once it is.
            (keys (delq nil (delete-dups (list drover-items--view-session
                                               (and record (drover-session-key record)))))))
        (setq drover-items--width (plist-get metrics :width)
              drover-items--stale nil)
        (drover-forget-sections)
        (erase-buffer)
        (setq magit-root-section nil)
        (let ((magit-section-inhibit-markers t))
          (magit-insert-section (drover-items-root)
            (cond
             ((null drover-items--view-session)
              (drover-items--insert-note 'no-session (drover-items--note-line "No session" metrics)))
             ((and (null list) there)
              ;; Why another host tells no list may take several lines.
              (apply #'drover-items--insert-note 'there
                     (mapcar (lambda (line) (drover-face line 'drover-dim))
                             (drover-list--wrap (drover-items--there-note key record) (plist-get metrics :width) 6))))
             ((and (null items) (drover-items--insert-drafts metrics shown)))
             ((null items)
              (drover-items--insert-note 'none (drover-items--note-line "No items" metrics)))
             (t
              (drover-items--insert-drafts metrics shown)
              (dolist (item items)
                (pcase-let ((`(,line . ,whole) (drover-items--line item metrics)))
                  (dolist (session (drover-items-sessions item))
                    (push (drover-session-key session) keys))
                  (magit-insert-section (drover-items-item-section (plist-get item :id)
                                                                   (not (memq (plist-get item :id) shown)))
                    (drover-list--insert-heading line)
                    (drover-items--insert-details item metrics whole))))))))
        (drover-list--use-markers)
        ;; Magit hides the bodies of the sections made hidden once told to.
        (magit-section-show magit-root-section)
        (setq drover-items--drawn
              (list (drover-fetched-serial) keys
                    (seq-keep (lambda (item) (plist-get item :heading)) items)))))
    (let ((position (if-let* ((section (and here (seq-find (lambda (row) (equal (oref row value) here))
                                                           (drover-items--rows)))))
                        (oref section start)
                      (if-let* ((first (car (drover-items--sections))))
                          (oref first start)
                        (point-min)))))
      (goto-char position)
      (dolist (window windows)
        (set-window-point window position)
        (set-window-start window (save-excursion
                                   (goto-char (point-min))
                                   (forward-line (alist-get window starts 0))
                                   (point))
                          t)))
    (when (eq (window-buffer) (current-buffer))
      (goto-char (window-point)))
    (magit-section-update-highlight t)
    (drover-list--set-highlight-windows)
    (set-buffer-modified-p nil)
    (when list
      (drover-items--seek list))))

(defun drover-items--shown-p ()
  "Return the buffer of the side list of items when a window shows it.
Nil otherwise."
  (when-let* ((buffer (drover-items--buffer))
              ((get-buffer-window buffer 'visible)))
    buffer))

(defun drover-items--refresh-views (key)
  "Draw the side list again when it shows the list of KEY.
On `drover-items-changed-hook'.  Hidden, it is drawn as it is shown
again; while it is drawn, it is not drawn anew."
  (when-let* (((not drover-items--drawing))
              (buffer (drover-items--buffer))
              ((equal (with-current-buffer buffer (drover-items--shown-key)) key)))
    (with-current-buffer buffer
      (if (drover-items--shown-p)
          (drover-items--draw)
        (setq drover-items--stale t)))))

(add-hook 'drover-items-changed-hook #'drover-items--refresh-views)

(defun drover-items--on-change ()
  "Draw the side list again when the sessions it draws changed.
On `drover-changed-hook': the session whose list it shows, a session
serving the heading of one of its items, one that came to serve one,
or the archived sessions drover fetched.  Hidden, it draws as it is
shown again."
  (drover-with-reporting "items side list"
    (when-let* ((buffer (drover-items--buffer)))
      (with-current-buffer buffer
        (if (not (drover-items--shown-p))
            (setq drover-items--stale t)
          (pcase-let ((`(,serial ,keys ,headings) drover-items--drawn))
            ;; A list of this host: its sessions are this host's to know.
            (unless (drover-items--there-p (drover-items--shown-key))
              (drover-items-fetch-gone keys))
            (when (or (eq drover-changed-sessions t)
                      (not (eql serial (drover-fetched-serial)))
                      (seq-some (lambda (key)
                                  (or (member key keys)
                                      (when-let* ((headings)
                                                  (session (drover-index-session key)))
                                        (member (drover-task-id-of session) headings))))
                                drover-changed-sessions))
              (drover-items--draw))))))))

(defun drover-items--window-changed (window)
  "Draw the side list of WINDOW again when the room of its lines changed.
Or what it shows, while no window showed it.  On its
`window-size-change-functions' and `window-buffer-change-functions'."
  (drover-with-reporting "items side list"
    (when (buffer-live-p (window-buffer window))
      (with-current-buffer (window-buffer window)
        (when (derived-mode-p 'drover-items-mode)
          (drover-list--set-up-side-window window)
          (drover-items-keep-fresh)
          (when (or drover-items--stale
                    (not (eql drover-items--width (drover-list--line-width))))
            (drover-items--draw)))))))

(defun drover-items--face-changed (&rest _)
  "Measure the texts of the side list anew, and draw it again.
Its faces or a theme changed, which its lines, laid out in pixels,
depend on, and the highlight of its row at point.  On its
`text-scale-mode-hook' and `buffer-face-mode-hook', and on
`enable-theme-functions' and `disable-theme-functions'."
  (drover-with-reporting "items side list"
    (when-let* ((buffer (drover-items--buffer)))
      (with-current-buffer buffer
        (setq drover-list--widths nil)
        (drover-list--remap-highlight)
        (if (drover-items--shown-p)
            (drover-items--draw)
          (setq drover-items--stale t))))))

(defun drover-items--revert (&rest _)
  "Read the headings of the items again, and draw the side list anew.
The value of `revert-buffer-function' in the side list.  The list of a
session of another host is read from its host again, and drawn once it
answered."
  (clrhash drover-items--sought)
  (when-let* ((key (drover-items--shown-key))
              ((drover-items--there-p key)))
    (let ((drover-items--drawing t))
      (drover-items--read-there key)))
  (drover-items--draw))

;;;;; The session the user is on

(defun drover-items--prompt-p (buffer)
  "Return non-nil when BUFFER is drover's prompt (see `drover-prompt-mode')."
  (and (local-variable-p 'drover-prompt-mode buffer)
       (buffer-local-value 'drover-prompt-mode buffer)))

(defun drover-items--beside (window)
  "Return the window WINDOW, showing drover's prompt, sits beside, or nil.
The main window of its frame, where the user works beside the lists
\(see `drover-list--main-window'); when that is WINDOW itself, a prompt
shown in an ordinary window, the window of the frame used most recently
before it that shows neither a list nor a side window."
  (let* ((frame (window-frame window))
         (main (drover-list--main-window frame)))
    (if (and main (not (eq main window)))
        main
      (let ((best nil))
        (dolist (other (window-list frame 'nomini))
          (unless (or (eq other window)
                      (window-parameter other 'window-side)
                      (drover-list--view-window-p other)
                      (and best (<= (window-use-time other) (window-use-time best))))
            (setq best other)))
        best))))

(defun drover-items--prompt-session (window)
  "Return the session the prompt WINDOW shows is written beside, or nil.
The session shown in the window the prompt sits beside (see
`drover-items--beside' and `drover-shown-session'); when that window
shows none, the session the prompt was set to go to (see
`drover-prompt-edit-for')."
  (or (when-let* ((beside (drover-items--beside window)))
        (drover-shown-session (window-buffer beside)))
      (and (fboundp 'drover-prompt--chosen-target)
           (drover-prompt--chosen-target (window-buffer window)))))

(defun drover-items--session-on ()
  "Return the session the user is on, or nil when nothing tells one.
By the buffer of the selected window:
- a list of sessions, drover's sidebar or list or another front end's,
  tells the session at point there;
- drover's prompt tells the session shown in the window it sits beside,
  else the session it was set to go to (see
  `drover-items--prompt-session');
- any other buffer tells the session it shows: its own, or the one a
  front end shows in it (see `drover-shown-session').
A buffer showing no session tells none, and neither does the side list
of items itself: it then keeps showing what it shows."
  (let* ((window (selected-window))
         (buffer (window-buffer window)))
    (cond ((eq buffer (drover-items--buffer)) nil)
          ((with-current-buffer buffer (drover-session-list-p))
           (with-current-buffer buffer
             (drover-session-at-point t)))
          ((drover-items--prompt-p buffer) (drover-items--prompt-session window))
          (t (drover-shown-session buffer)))))

(defun drover-items--session-named ()
  "Return the session `drover-items' is called on, or nil.
The session the user is on (see `drover-items--session-on'); when
nothing tells one, the session at point in the list of drover shown on
the selected frame, the most recently used of several, as the dispatch
menu acts on it from a buffer telling no session."
  (or (drover-items--session-on)
      (when-let* ((window (drover--shown-list-window)))
        (with-selected-window window
          (drover-session-at-point t)))))

(defun drover-items--there-note (key session)
  "Return the line the side list shows instead of the list of KEY.
KEY is the key of the list of a session of another host, SESSION that
session, nil when it is not listed here.  Its list does not show: it is
being read from its host, or cannot be, and why (see
`drover-remote-items-key-state'); else it has none."
  (cond ((featurep 'drover-remote-items)
         (or (drover-remote-items-key-state key) "No items"))
        (session (format "Its list is kept on %s" (drover-host-label (drover-session-host session))))
        (t "Its list is kept on another host")))

(defun drover-items--read-there (key)
  "Ask its host for the list of KEY, the key of a session of another host.
Without waiting: the side list is drawn again once it answered (see
`drover-remote-items-read-key')."
  (when (and (featurep 'drover-remote) (require 'drover-remote-items nil t))
    (drover-remote-items-read-key key)))

(defun drover-items--want-there (key)
  "Have the list of KEY read from its host unless it stands read, as it is drawn.
KEY is the key of a session of another host.  The side list is drawn
for many reasons, and must show the list whatever its host could tell
when the session was first shown: not connected then, not known yet to
keep lists, or the side list made by an older drover, which read
nothing (see `drover-remote-items-want').  Its line is not drawn again
for the reading that starts: it tells it already."
  (when (and (featurep 'drover-remote) (require 'drover-remote-items nil t))
    (let ((drover-items--drawing t))
      (drover-remote-items-want key))))

(defun drover-items--show-session (session)
  "Have the side list, the current buffer, show the list of SESSION.
And draw it.  The list of a session of another host is read from its
host meanwhile: what that host told last shows until it answers."
  (setq drover-items--view-session (drover-session-key session)
        drover-items--view-key (drover-items--key session))
  (clrhash drover-items--sought)
  ;; Another list: what showed its details, and where point was, are not its own.
  (let ((inhibit-read-only t))
    (drover-forget-sections)
    (erase-buffer)
    (setq magit-root-section nil))
  (when (drover-session-host session)
    ;; Drawn next: the reading that starts draws nothing by itself.
    (let ((drover-items--drawing t))
      (drover-items--read-there drover-items--view-key)))
  (drover-items--draw))

(defun drover-items--follow ()
  "Have the side list show the list of the session the user is on.
When it shows in a window, and that session is another than the one it
shows (see `drover-items--session-on'); where nothing tells a session,
it keeps what it shows.  Not while a minibuffer is active, whose
windows are provisional, as a buffer previewed is."
  (when-let* ((buffer (drover-items--shown-p))
              ((zerop (minibuffer-depth)))
              (session (drover-items--session-on))
              ((not (equal (drover-session-key session)
                           (buffer-local-value 'drover-items--view-session buffer)))))
    (with-current-buffer buffer
      (drover-items--show-session session))))

(defvar drover-items--follow-timer nil
  "Timer having the side list follow the session the user is on, or nil.")

(defun drover-items--follow-now ()
  "Have the side list follow the session the user is on, from its timer."
  (drover-with-reporting "items side list"
    (setq drover-items--follow-timer nil)
    (drover-items--follow)))

(defun drover-items--follow-soon (&rest _)
  "Have the side list follow the session the user is on, once Emacs is idle.
On `post-command-hook', `window-selection-change-functions' and
`window-buffer-change-functions', while the side list lives: the
session is looked for once a burst of commands ended, and only while a
window shows the side list."
  (drover-with-reporting "items side list"
    (when (and (null drover-items--follow-timer) (drover-items--shown-p))
      (setq drover-items--follow-timer (run-with-idle-timer 0.1 nil #'drover-items--follow-now)))))

(defun drover-items--watch ()
  "Follow the user, the sessions, the themes and Org while the side list lives.
As its mode starts, and again each time it is drawn: these hooks are
global, and nothing else puts them back for a side list that lives on.
Seen on 2026-11-28: a side list alive for days had lost them, followed
nothing, and showed another session's list only once hidden and shown
again."
  (drover-items-keep-fresh)
  (add-hook 'post-command-hook #'drover-items--follow-soon)
  (add-hook 'window-selection-change-functions #'drover-items--follow-soon)
  (add-hook 'window-buffer-change-functions #'drover-items--follow-soon)
  (add-hook 'drover-changed-hook #'drover-items--on-change)
  (add-hook 'enable-theme-functions #'drover-items--face-changed)
  (add-hook 'disable-theme-functions #'drover-items--face-changed))

(defun drover-items--unwatch (&optional whatever)
  "Stop following the user, the sessions and the themes.
On the `kill-buffer-hook' and `change-major-mode-hook' of a buffer of
the side list's mode: when that buffer is the side list, or no side
list lives.  Another buffer of its mode going, as one made to look at
the mode, leaves the side list followed.  With WHATEVER non-nil, the
side list living or not."
  (drover-with-reporting "items side list"
    (when (or whatever (memq (drover-items--buffer) (list nil (current-buffer))))
      (remove-hook 'post-command-hook #'drover-items--follow-soon)
      (remove-hook 'window-selection-change-functions #'drover-items--follow-soon)
      (remove-hook 'window-buffer-change-functions #'drover-items--follow-soon)
      (remove-hook 'drover-changed-hook #'drover-items--on-change)
      (remove-hook 'enable-theme-functions #'drover-items--face-changed)
      (remove-hook 'disable-theme-functions #'drover-items--face-changed)
      (when (timerp drover-items--follow-timer)
        (cancel-timer drover-items--follow-timer))
      (setq drover-items--follow-timer nil))))

;;;; Commands of the side list

(defun drover-items--move (count)
  "Move COUNT rows down the side list, up when negative.
A row is an item, or a line saying something of the list (see
`drover-items--insert-note')."
  (let* ((sections (drover-items--rows))
         (current (drover-items--row-at-point))
         (index (and current (seq-position sections current)))
         (target (cond ((null sections) nil)
                       ((null index) (if (> count 0) (car sections) (car (last sections))))
                       (t (nth (+ index count) sections)))))
    (if (and target (or (null index) (>= (+ index count) 0)))
        (goto-char (oref target start))
      (message (if (> count 0) "No next item" "No previous item")))))

(defun drover-items-next (&optional count)
  "Move to the next row, an item or a line above them, or COUNT rows further."
  (interactive "p" drover-items-mode)
  (drover-items--move (or count 1)))

(defun drover-items-previous (&optional count)
  "Move to the previous row, an item or a line above them, or COUNT rows back."
  (interactive "p" drover-items-mode)
  (drover-items--move (- (or count 1))))

(defun drover-items-set-goes (key number goes)
  "Say the item NUMBER of the list of KEY goes to GOES, and keep it.
The user's choice, GOES one of `drover-items-destinations'; KEY is the
key of a conversation of this host.  Return the list."
  (let* ((list (drover-items--list key))
         (now (float-time)))
    (setf (plist-get list :items)
          (mapcar (lambda (other)
                    (if (eql (plist-get other :id) number)
                        (plist-put (plist-put other :goes goes) :updated now)
                      other))
                  (plist-get list :items)))
    (setf (plist-get list :updated) now)
    (drover-items--keep)
    (drover-items--changed key)
    list))

(defun drover-items--set-goes (item goes)
  "Say ITEM, of the list the side list shows, goes to GOES, the user's choice.
The list of a session of another host is its host's to change: it is
asked to, and what it keeps shows once it answered (see
`drover-remote-items-set-goes')."
  (let ((key (drover-items--shown-key)))
    (if (drover-items--there-p key)
        (drover-remote-items-set-goes (or (drover-items--view-record)
                                          (user-error "The session of this list is gone"))
                                      (plist-get item :id) goes)
      (drover-items-set-goes key (plist-get item :id) goes))))

(defun drover-items--turned (item step)
  "Return where ITEM goes STEP places further among the destinations, or nil.
Nil, said in the echo area, for an item done or decided, which goes
nowhere."
  (if-let* ((goes (drover-items-goes item)))
      ;; One another session took turns from where one that stays does.
      (nth (mod (+ (or (seq-position drover-items-destinations goes) 0) step) (length drover-items-destinations))
           drover-items-destinations)
    (message "Item %d is %s: it goes nowhere" (plist-get item :id) (drover-items-item-status item))
    nil))

(defun drover-items--turned-label (item next)
  "Return how to name NEXT, where ITEM was just said to go.
An item another session took, said to stay, is still with that session."
  (alist-get (if (and (eq next 'keep) (drover-items--took-p item)) 'taken next)
             drover-items--destination-labels))

(defun drover-items--turn (step)
  "Have the item at point go STEP places further among the destinations."
  (let ((item (drover-items--item-at-point)))
    (when-let* ((next (drover-items--turned item step)))
      (drover-items--set-goes item next)
      (message "Item %d goes %s" (plist-get item :id) (drover-items--turned-label item next)))))

(defun drover-items-turn (session number step)
  "Have the item NUMBER of the list of SESSION go STEP places further.
Among `drover-items-destinations', the user's choice, from wherever the
list shows other than the side list, as the table of a session's
buffer.  The list of a session of another host is its host's to
change: it is asked to, and what it keeps shows once it answered.
Return where the item goes now, or nil when it goes nowhere; signal a
`user-error' when the list holds no such item."
  (let* ((key (drover-items--key session))
         (item (or (drover-items--find (drover-items--list key) number)
                   (user-error "The list of %s holds no item %d" (drover-session-display-title session) number))))
    (when-let* ((next (drover-items--turned item step)))
      (if (drover-items--there-p key)
          (drover-remote-items-set-goes session number next)
        (drover-items-set-goes key number next))
      (message "Item %d goes %s" number (drover-items--turned-label item next))
      next)))

(defun drover-items-goes-next ()
  "Have the item at point go to the next place.
Here, a subagent, a new session, a fork, later, then here again."
  (interactive nil drover-items-mode)
  (drover-items--turn 1))

(defun drover-items-goes-previous ()
  "Have the item at point go to the place before.
Later, a fork, a new session, a subagent, here, then later again."
  (interactive nil drover-items-mode)
  (drover-items--turn -1))

(defun drover-items--show-heading (marker)
  "Show the Org heading at MARKER where the user works, and select it.
From a side window, in the window where the user works, as sessions
opened from the sidebar show there."
  (let ((buffer (marker-buffer marker))
        (position (marker-position marker)))
    (set-marker marker nil)
    (when-let* ((window (drover-list--target-window)))
      (select-window window))
    (pop-to-buffer-same-window buffer)
    (goto-char position)
    (org-fold-show-context)))

(defun drover-items-follow ()
  "Show the heading of the item at point, else open its link.
Where the user works: from the side window, in the window beside it.
On a draft, edit it in a buffer of its own (see `drover-drafts-edit')."
  (interactive nil drover-items-mode)
  (if (drover-items--draft-at-point)
      (drover-drafts-edit)
    (drover-items--follow-item)))

(defun drover-items--follow-item ()
  "Show the heading of the item at point, else open its link."
  (let ((item (drover-items--item-at-point)))
    (cond
     ((plist-get item :heading)
      (let ((id (plist-get item :heading)))
        (if-let* ((marker (drover-task-org-marker id)))
            (drover-items--show-heading marker)
          (drover-task-org-find id (lambda (marker)
                                     (drover-with-reporting "items side list"
                                       (if (null marker)
                                           (drover-message "No heading of ID %s is found" id)
                                         (drover-items--show-heading marker))))))))
     ((plist-get item :link)
      (when-let* ((window (drover-list--target-window)))
        (select-window window))
      (org-link-open-from-string (drover-items-link-text item)))
     (t (user-error "Item %d has no heading and no link" (plist-get item :id))))))

(defun drover-items-open-session ()
  "Open the session working on the item at point, where the user works.
The session that took the item, else the one serving its heading; with
several, read which, the one that took it first, then those serving
its heading, the live ones first (see `drover-items-sessions').  From
the side window, it shows in the window beside it, as sessions opened
from the sidebar do."
  (interactive nil drover-items-mode)
  (let* ((item (drover-items--item-at-point))
         (sessions (drover-items-with-serving (drover-items-sessions item)))
         (session (cond
                   ((null sessions)
                    (user-error "No session works on item %d" (plist-get item :id)))
                   ((null (cdr sessions)) (car sessions))
                   (t (require 'drover-attention)
                      (drover-read-session (format "Session of item %d: " (plist-get item :id)) sessions)))))
    (drover-items--open-session session)))

(defun drover-items--open-session (session)
  "Show SESSION, one working on an item, where the user works, and select it.
One drover lists opens as the sidebar opens its sessions (see
`drover-open'); one it lists no more, archived since or of an older
drover, opens by its conversation, as an agent-session link does (see
`drover-links-open')."
  (if-let* ((listed (and (drover-session-backend session)
                         (drover-index-session (drover-session-key session)))))
      (drover-open listed)
    (let ((conversation (or (drover-links-conversation session)
                            (user-error "Drover lists %s no more, and knows no conversation of it"
                                        (drover-session-display-title session)))))
      (when-let* ((window (drover-list--target-window)))
        (select-window window))
      (drover-links-open conversation))))

(defun drover-items-click (event)
  "Select the side list and go to the item of the row clicked.
The mouse drags no region there.  EVENT is the click."
  (interactive "e")
  (let* ((posn (event-start event))
         (window (posn-window posn))
         (position (posn-point posn)))
    (when (and (window-live-p window) (null (posn-area posn)) (integerp position))
      (select-window window)
      (goto-char (or (drover-list--row-start position) position)))))

(defun drover-items-quit ()
  "Hide the side list of items; the choices made stay, applied or not."
  (interactive nil drover-items-mode)
  (if (window-parameter nil 'window-side)
      (drover-items--hide-side (selected-window))
    (quit-window)))

(defvar-keymap drover-items-mode-map
  :doc "Keys of the side list of the items of a session.
The mouse drags no region, and a double or triple click does no more
than the click it starts with, as in the sidebar."
  :parent magit-section-mode-map
  "n" #'drover-items-next
  "p" #'drover-items-previous
  "<down>" #'drover-items-next
  "<up>" #'drover-items-previous
  "<remap> <next-line>" #'drover-items-next
  "<remap> <previous-line>" #'drover-items-previous
  "<right>" #'drover-items-goes-next
  "<left>" #'drover-items-goes-previous
  "RET" #'drover-items-follow
  "o" #'drover-items-open-session
  "C-c C-c" #'drover-items-apply-or-send
  "C-c C-a" #'drover-drafts-approve-toggle
  "C-c '" #'drover-drafts-edit
  "C-c C-k" #'drover-drafts-discard-at-point
  "C-c C-d" #'drover-drafts-remove-file-at-point
  "C-c C-t" #'drover-drafts-edit-recipients
  "t" #'drover-items-work-through
  "q" #'drover-items-quit
  "*" #'drover-items
  "g" #'revert-buffer
  "<mouse-1>" #'drover-items-click
  "<down-mouse-1>" #'ignore
  "<drag-mouse-1>" #'ignore
  "<double-mouse-1>" #'ignore
  "<triple-mouse-1>" #'ignore)

(define-derived-mode drover-items-mode magit-section-mode "Drover items"
  "Major mode of the side list of the items of a session.
\\<drover-items-mode-map>
It shows the list of the session you are on, of this host or another,
in the look of the sidebar: an item a line.  Each
line begins with the icon of the item's status
\(`drover-items-status-icons'), then, for an item that leaves the
session, the icon of where it goes (`drover-items-destination-icons'),
that of another session for one a session took already, as a piece
sent to another session is,
its number and its title; at its end, the glyphs of its sessions, the one that
took it and those serving its heading, as lists draw their statuses.
\\[drover-items-next] and \\[drover-items-previous] move between the lines.
\\[drover-items-goes-next] and \\[drover-items-goes-previous] change where the item at point goes:
it stays here, runs in a subagent of the session, goes to a new
session, to a fork of the session, or is saved for later; one done or
decided goes nowhere.  The icon of where it goes shows highlighted
while the session is still to be told, which \\[drover-items-apply] does,
asking where the heading of each item saved for later goes.
\\[drover-items-work-through] has the session list its items, then work
through them: it sends /threads, then /turns once the turn of /threads
ended (see `drover-items-work-through-prompts').
\\[magit-section-toggle] shows the details of an item under its line,
\\[drover-items-follow] its heading, else opens its link, \\[drover-items-open-session] the session working
on it, \\[revert-buffer] reads the headings again, and \\[drover-items-quit] hides the side
list, the choices kept.

\\{drover-items-mode-map}"
  :group 'drover
  :interactive nil
  (setq-local drover-items--sought (make-hash-table :test #'equal))
  (setq-local revert-buffer-function #'drover-items--revert)
  (setq-local drover-session-at-point-function #'drover-items--session-at-point)
  (setq-local drover-beside-session-p t)
  (setq-local drover-main-window-function #'drover-list--target-window)
  (setq-local magit-section-cache-visibility nil)
  (setq-local drover-prompt-quote-function #'drover-items--quote-region)
  (setq-local drover-drafts-at-point-function #'drover-items--draft-at-point)
  (drover-list-sidebar-look)
  (add-hook 'window-size-change-functions #'drover-items--window-changed nil t)
  (add-hook 'window-buffer-change-functions #'drover-items--window-changed nil t)
  (add-hook 'text-scale-mode-hook #'drover-items--face-changed nil t)
  (add-hook 'buffer-face-mode-hook #'drover-items--face-changed nil t)
  (add-hook 'kill-buffer-hook #'drover-items--unwatch nil t)
  (add-hook 'change-major-mode-hook #'drover-items--unwatch nil t)
  (drover-items--watch))

;;;; Showing and hiding

(defun drover-items--show-side ()
  "Show the side list of items in a side window of the selected frame.
On the side opposite to the sidebar's, with the sidebar's width, slot
and settings (see `drover-list--display-alist'), for the session the
user is on; return the window.  An ordinary window of the frame showing
its buffer stops showing it, so that it is laid out for the side
window's width."
  (drover-start)
  (let ((buffer (drover-items--buffer t))
        (session (drover-items--session-named)))
    (dolist (window (get-buffer-window-list buffer nil (selected-frame)))
      (unless (window-parameter window 'window-side)
        (quit-window nil window)))
    (let ((window (or (drover-items--side-window)
                      (display-buffer-in-side-window
                       buffer (drover-list--display-alist (list :side (drover-items--side))))
                      (user-error "No room for the list of items"))))
      (drover-list--set-up-side-window window)
      (with-current-buffer buffer
        (if (and session (not (equal (drover-session-key session) drover-items--view-session)))
            (drover-items--show-session session)
          (drover-items--draw)))
      window)))

(defun drover-items--hide-side (window)
  "Delete WINDOW, the side window of the side list of items."
  (delete-window window))

;;;###autoload
(defun drover-items (&optional select)
  "Toggle the side list of the items of the session you are on.
Show it, without selecting it, when the selected frame lacks it, and
hide it otherwise, as `drover-list-side' does the sidebar.  With prefix
argument SELECT, select it instead, showing it first if needed; in the
side list, select the window where you work instead, so that the same
key moves back and forth.

It shows in a side window on the side opposite to the sidebar's, in the
sidebar's look, the list its agent gave drover of the session you are
on (see `drover-anvil'): the session the selected window shows, the one
at point in a list of sessions, or the one shown beside drover's
prompt; when the selected window tells none, the session at point in
the list of drover shown on the frame.  It then follows the session you
are on as you move to a session's buffer, to the prompt or to a list,
and keeps what it shows elsewhere (see `drover-items--session-on').
See `drover-items-mode' for what it shows and its keys.  A session
without a list has one line saying so.  The list of a session of
another host shows as one of this host: its host keeps it, and takes
each change."
  (interactive "P")
  (let ((window (drover-items--side-window)))
    (cond (select
           (if (and window (eq window (selected-window)))
               (when-let* ((main (drover-list--main-window)))
                 (select-window main))
             (select-window (drover-items--show-side))))
          (window (drover-items--hide-side window))
          (t (drover-items--show-side)))))

;;;###autoload
(defun drover-items-work-through (session)
  "Have SESSION list its items, then work through them.
Send it the prompts of `drover-items-work-through-prompts', /threads
then /turns by default, one after the other: the first once its running
turn ended, at once when none runs, the next once the turn the first
starts ended, whatever the session showed meanwhile, so that the side
list shows the items between the two.  Both are scheduled prompts (see
`drover-schedule-chain'): listed in the queue, kept through a restart
of Emacs, and sent out of every window.  A session of another host has
its host keep and send them.  Once the chain is queued, here or by
SESSION's host, SESSION has its turn back, as a prompt sent gives it
\(see `drover-handed-off-functions'), its buffer buried as auto-bury
says: unless SESSION or a subagent of it waits for the user's answer,
which the chain waits behind too."
  (interactive (list (drover-session-at-point)))
  (let ((waits (drover-items--waits-on-user-p session)))
    (drover-schedule-chain session drover-items-work-through-prompts)
    (unless waits
      (drover-note-handed-off session 'prompt 'drover))))

(defun drover-items--waits-on-user-p (session)
  "Return non-nil when SESSION, or a subagent of it, waits for the user's answer.
SESSION's turn waits for the user (see `drover-session-turn-status'), or
a session of its tree has a request to answer (see
`drover-session-to-answer')."
  (and session
       (or (eq (drover-session-turn-status session) 'waiting)
           (drover-session-to-answer session))
       t))

;;;; Applying

(defun drover-items--to-send-p (item)
  "Return non-nil when the session is to be told where ITEM goes.
An item leaving it, or going to a subagent of it, unless the session was
told so already, or saved with a heading, which leaves nothing to do."
  (let ((goes (drover-items-goes item)))
    (and (memq goes '(subagent session fork save))
         (not (eq (car (plist-get item :sent)) goes))
         (not (and (eq goes 'save) (plist-get item :heading))))))

(defun drover-items--needs-place-p (item)
  "Return non-nil when the place of the heading of ITEM is to be asked.
An item the session is to be told of, that gets a heading, and has none
yet: one saved for later.  An item going to a subagent, to a new session
or to a fork gets none."
  (and (drover-items--to-send-p item)
       (eq (drover-items-goes item) 'save)
       (not (plist-get item :heading))))

(defun drover-items--place-text (place)
  "Return where a heading goes, PLACE, as the prompt's items tell it.
Nil, a place left to the agent, as a host that reads no place leaves
it, is where the work keeps its tasks."
  (cond ((null place) "where this work keeps its tasks")
        ((plist-get place :id)
         (format "under `%s` (the heading \"%s\")" (plist-get place :uri) (plist-get place :name)))
        (t (format "under `%s` (the top of %s)" (plist-get place :uri)
                   (abbreviate-file-name (plist-get place :file))))))

(defun drover-items--prompt-item (item)
  "Return the lines of ITEM in the prompt telling where items go.
Where it goes; for an item going to a new session or a fork, the
heading it has, which its session starts from; for an item saved for
later, where its heading goes."
  (let* ((goes (drover-items-goes item))
         (heading (plist-get item :heading))
         (its-heading (if heading
                          (format "  It has a heading, [[id:%s][%s]]: start it from that heading." heading
                                  (or (plist-get item :heading-title) (plist-get item :title)))
                        ""))
         (where (pcase goes
                  ('subagent "to a subagent of this session.")
                  ('session (concat "to a new session." its-heading))
                  ('fork (concat "to a fork of this session." its-heading))
                  ('save (format "saved for later.  Its heading goes %s."
                                 (drover-items--place-text (plist-get item :place)))))))
    (concat (format "- Item %d, \"%s\" (%s): %s" (plist-get item :id) (plist-get item :title)
                    (drover-items-item-status item) where)
            (if-let* ((link (drover-items-link-text item))) (concat "\n  Link: " link) "")
            (if-let* ((next (plist-get item :next))) (concat "\n  Next step: " next) "")
            (if-let* ((note (plist-get item :note)))
                (concat "\n  Note: " (string-replace "\n" "\n  " note))
              ""))))

(defun drover-items-prompt-text (items)
  "Return the prompt telling a session where ITEMS, of its list, go.
Made from `drover-items-prompt'."
  (format-spec drover-items-prompt
               `((?i . ,(mapconcat #'drover-items--prompt-item items "\n")))))

(defun drover-items--put (key number property value)
  "Set PROPERTY of the item NUMBER of the list of KEY to VALUE, and keep it.
KEY is the key of the list's conversation."
  (let ((list (drover-items--list key)))
    (setf (plist-get list :items)
          (mapcar (lambda (item)
                    (if (eql (plist-get item :id) number) (plist-put item property value) item))
                  (plist-get list :items)))
    (drover-items--keep)))

(defun drover-items-tell (session key)
  "Tell SESSION, of this host, where the items of its list, of KEY, go.
One prompt tells it of each item it is to be told of (see
`drover-items--to-send-p' and `drover-items-prompt'), as the prompt of
a hand-off goes (see `drover-handoff-send').  Those items are marked
sent; with none to tell of, nothing is sent.  Return (COUNT . WAITS):
how many items SESSION is told of, and non-nil when its
prompt waits for its turn to end."
  (let* ((list (drover-items--list key))
         (now (float-time))
         (sending (seq-filter #'drover-items--to-send-p (plist-get list :items)))
         (waits (and sending
                     (drover-handoff-send session (drover-items-prompt-text sending)
                                          drover-items-origin))))
    (setf (plist-get list :items)
          (mapcar (lambda (item)
                    (if (memq item sending)
                        (plist-put item :sent (cons (drover-items-goes item) now))
                      item))
                  (plist-get list :items)))
    (setf (plist-get list :updated) now)
    (drover-items--keep)
    (drover-items--changed key)
    (cons (length sending) waits)))

(defun drover-items--told-message (title count waits)
  "Say that the session TITLE is told where COUNT items go.
WAITS is non-nil when its prompt waits for its turn to end."
  (if (> count 0)
      (drover-message "%s is told where %d item%s go%s%s" title count
                      (if (> count 1) "s" "") (if (> count 1) "" "es")
                      (if waits ", once its turn ends" ""))
    (drover-message "No item of %s is to be told of: nothing sent" title)))

(defun drover-items--place-prompt (item)
  "Return the question asking where the heading of ITEM goes."
  (format "Item %d, %s, its heading goes under" (plist-get item :id)
          (drover-bound-line (plist-get item :title) 50)))

(defun drover-items--apply-there (session title list)
  "Have the host of SESSION, another host's, apply where the items of LIST go.
TITLE names SESSION.  The place of the heading of each item saved for
later is asked here, among this host's refile targets, a heading alone:
it goes to SESSION's host by its Org ID, which that host finds it by
\\(see `drover-handoff-read-place').  That host then keeps the places,
tells its session and answers, without being waited for: what it did is
told once it answers, and a place it cannot use, or any other refusal,
with its reason (see `drover-remote-items-apply')."
  (let ((host (drover-host-label (drover-session-host session))))
    (when-let* ((why (if (and (featurep 'drover-remote) (require 'drover-remote-items nil t))
                         (drover-remote-items-refusal session "apply")
                       (format "%s runs on %s, and `drover-remote-mode' is off" title host))))
      (user-error "%s" why))
    (let ((places (mapcar (lambda (item)
                            (cons (plist-get item :id)
                                  (drover-handoff-read-place (drover-items--place-prompt item) session t)))
                          (seq-filter #'drover-items--needs-place-p (plist-get list :items)))))
      (drover-message "Asking %s to tell %s where its items go…" host title)
      (drover-remote-items-apply
       session places
       (lambda (result)
         (drover-with-reporting "items of another host"
           (if-let* ((why (plist-get result :failure)))
               (drover-warn "%s is not told where its items go: %s" title why)
             (drover-items--told-message title (plist-get result :count) (plist-get result :waits)))))))))

(defun drover-items-apply-or-send ()
  "Send the draft at point, or apply where the items of the list go.
See `drover-drafts-send-now' and `drover-items-apply'."
  (interactive nil drover-items-mode)
  (if (drover-items--draft-at-point)
      (drover-drafts-send-now)
    (call-interactively #'drover-items-apply)))

(defun drover-items-apply ()
  "Apply where the items of the list the side list shows go.
See `drover-items-apply-session'."
  (interactive nil drover-items-mode)
  (unless (drover-items--shown-key)
    (user-error "No list of items here"))
  (drover-items-apply-session (or (drover-items--view-record) (user-error "The session of this list is gone"))))

(defun drover-items-apply-session (session)
  "Apply where the items of the list of SESSION go.
Where the heading of each item saved for later goes, with no heading
yet, is asked first, as Org's refile asks a place, the place chosen
last offered (see `drover-handoff-read-place'); an item going to a
subagent, to a new session or to a fork gets no heading, and no place
is asked for it.  Then one prompt tells the session where each of those
items goes (see `drover-items-prompt'), as the prompt of a hand-off
goes: out of every window, never over a draft, and once a running turn
ended.  The items it told of are marked sent.  With no item to tell
of, nothing is sent.  Drover writes no heading.

The list of a session of another host is applied by its host, which
keeps it: the places are asked here, headings alone, and go there by
their Org IDs; that host tells its session, and what it did, or why it
refused, is told once it answers (see `drover-items--apply-there')."
  (let* ((key (drover-items--key session))
         (title (drover-bound-line (format "%s" (drover-session-display-title session)) 80))
         (list (or (drover-items--list key)
                   ;; Another host's, not read: why, as the side list says.
                   (user-error "%s" (or (and (drover-session-host session)
                                             (featurep 'drover-remote-items)
                                             (drover-remote-items-state session))
                                        (format "%s has no list of items" title))))))
    (if (drover-session-host session)
        (drover-items--apply-there session title list)
      ;; Refused before any place is asked: a session no prompt reaches.
      (unless (drover-supports-p session :submit)
        (user-error "%s takes no prompt from drover: its harness, %s, cannot be told where its items go"
                    title (drover-backend-label (drover-session-backend session))))
      (drover-schedule-session-target session)
      (drover-items--refresh list)
      (dolist (item (seq-filter #'drover-items--needs-place-p (plist-get list :items)))
        (drover-items--put key (plist-get item :id) :place
                           (drover-handoff-read-place (drover-items--place-prompt item) session)))
      (pcase-let ((`(,count . ,waits) (drover-items-tell session key)))
        (drover-items--told-message title count waits)))))

;;;; Restoring

(defun drover-items-restore ()
  "Read the lists, as drover first starts."
  (drover-items-load))

;; Loaded over the drover that showed each list in a buffer of its own,
;; those buffers go: the side list shows their lists.
(dolist (buffer (buffer-list))
  (when (and (eq (buffer-local-value 'major-mode buffer) 'drover-items-mode)
             (not (equal (buffer-name buffer) drover-items-buffer-name)))
    (kill-buffer buffer)))

(defun drover-items--redraw-loaded ()
  "Draw the side list an older drover made again, once this one loaded.
Its buffer lives through an update of drover: what it shows is what that
drover could show, as nothing of the list of another host's session,
and nothing else draws it again while its session does not change.
Hidden, it is drawn as a window shows it."
  (drover-with-reporting "items side list"
    (when-let* ((buffer (drover-items--buffer)))
      (with-current-buffer buffer
        (when (derived-mode-p 'drover-items-mode)
          ;; What follows the user and the sessions may be gone with the older drover.
          (drover-items--watch)
          (if (drover-items--shown-p)
              (drover-items--draw)
            (setq drover-items--stale t)))))))

;; Once Emacs is idle: the files of an update load one after another.
(when (get-buffer drover-items-buffer-name)
  (run-with-idle-timer 1 nil #'drover-items--redraw-loaded))

(defun drover-items-unload-function ()
  "Stop following the user and the sessions.
The lists stay in their file."
  (remove-hook 'drover-items-changed-hook #'drover-items--refresh-views)
  (drover-items--unwatch t)
  (when (timerp drover-items--fresh-timer)
    (cancel-timer drover-items--fresh-timer))
  (setq drover-items--fresh-timer nil)
  (remove-hook 'drover-conversation-deleted-functions #'drover-items--conversation-deleted)
  (dolist (timer (list drover-items--sweep-timer drover-items--sweep-waiting))
    (when (timerp timer)
      (cancel-timer timer)))
  (setq drover-items--sweep-timer nil
        drover-items--sweep-waiting nil)
  nil)

(provide 'drover-items)
;;; drover-items.el ends here
