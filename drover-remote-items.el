;;; drover-remote-items.el --- The items of the sessions of other hosts  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: tools, convenience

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

;; The list of the items of a session (see `drover-items') is kept by
;; the host running the session, in its items.eld: its agent gives it
;; there, the headings of its items are in that host's Org files, and
;; the prompt applying the user's choices goes through that host's
;; queue.  This file has another host read it, show it and change it,
;; as its own.
;;
;; The owner answers five requests of its peers telling the capability
;; `items': `items', the list of one of its sessions, and, followed
;; with :follow, the sessions whose lists wait for a review, then a
;; message `items' naming each list as it changes; `items-goes', where
;; the user says an item goes; `items-apply', the choices applied, with
;; the place of each heading, an Org ID this host must find among its
;; own Org files; `items-set', the items an agent of the peer gives;
;; and `items-places', the headings it offers as places to a peer that
;; reads none, such as a phone.  Reading takes `read' access; the
;; others `act', as a prompt sent does.  What a peer asks is checked as
;; it comes, and performed in no window, asking nothing.
;;
;; The viewer keeps what each host told, in memory: the lists it read,
;; by the key here of their session, and the reviews waiting, which
;; rows show.  A list is read as the side list shows its session, and
;; again as its host tells it changed; a change asked shows at once, and
;; what the host kept once it answers.  Nothing is waited for.
;;
;; What a view shows must not depend on when it was drawn.  A list
;; wanted while its host cannot tell it, not connected or not known yet
;; to keep lists, is remembered, and read once its host can: as it
;; grants access, on each connection kept.  A list is named by its
;; session's key alone, so that it is read before its session is listed
;; here, as a host coming back grants access before its sessions
;; arrive.  A read that failed is tried again for a list a view shows,
;; following a host that did not answer too, and a change or a read
;; never answered stops counting after a while.
;;
;; Neither end loads `drover-items' before it has a list to tell or to
;; show: a host of no list answers that it has none, and the rows of a
;; host showing none tell the reviews through this file.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)
(require 'drover-remote)

(declare-function spyglass-connection-clock-offset "ext:spyglass-conn" (connection))
(declare-function spyglass-connection-live-p "ext:spyglass-conn" (connection))
(declare-function drover-items-load "drover-items" ())
(declare-function drover-items-file "drover-items" ())
(declare-function drover-items-list-of "drover-items" (session))
(declare-function drover-items--list "drover-items" (key))
(declare-function drover-items--key "drover-items" (session))
(declare-function drover-items--there-p "drover-items" (key))
(declare-function drover-items--find "drover-items" (list number))
(declare-function drover-items--bound "drover-items" (item))
(declare-function drover-items--refresh "drover-items" (list))
(declare-function drover-items--told-changed "drover-items" (list))
(declare-function drover-items--changed "drover-items" (key))
(declare-function drover-items-shows-p "drover-items" (key))
(declare-function drover-items--put "drover-items" (key number property value))
(declare-function drover-items--session-keys "drover-items" (key))
(declare-function drover-items--serving-table "drover-items" ())
(declare-function drover-items--needs-place-p "drover-items" (item))
(declare-function drover-items--table-lists "drover-items" (cl-x) t)
(declare-function drover-items-heading-told "drover-items" (item))
(declare-function drover-items-sessions "drover-items" (item))
(declare-function drover-items-item-status "drover-items" (item))
(declare-function drover-items-closed-p "drover-items" (item))
(declare-function drover-items-want-archived "drover-items" (list))
(declare-function drover-items-find-headings "drover-items" (list callback))
(declare-function drover-items-set-goes "drover-items" (key number goes))
(declare-function drover-items-tell "drover-items" (session key))
(declare-function drover-items-check "drover-items" (session given callback))
(declare-function drover-items-set "drover-items" (session items review))
(declare-function drover-items-keep-fresh "drover-items" ())
(declare-function drover-items-fetch-gone "drover-items" (keys))
(declare-function drover-handoff-note-place "drover-handoff" (place))
(declare-function drover-task-id-of "drover-task" (session))
(declare-function drover-task-info "drover-task" (id))
(declare-function drover-task-org-find "drover-task-org" (id callback))
(declare-function drover-task-org-refused-p "drover-task-org" (file))
(declare-function drover-task-org-place-id "drover-task-org" (marker))
(declare-function drover-task-org-read "drover-task-org" (marker))
(declare-function anvil-org--find-allowed-file "ext:anvil-org" (filename))
(defvar drover-items-limit)
(defvar drover-items-fields)
(defvar drover-items-statuses)
(defvar drover-items-destinations)
(defvar drover-items-title-limit)
(defvar drover-items-next-limit)
(defvar drover-items-note-lines)
(defvar drover-items-note-limit)
(defvar drover-items-link-limit)
(defvar drover-items--id-regexp)
(defvar drover-items--serving)
(defvar drover-items-followed-functions)
(defvar drover-items-changed-hook)
(defvar drover-handoff-places)
(defvar drover-list-review-function)

(defconst drover-remote-items-reviews-limit 200
  "Sessions at most whose review waiting a host tells its peers.")

(defconst drover-remote-items-sessions-limit 10
  "Sessions a host tells of an item at most.
The one that took it, then those serving its heading.")

(defconst drover-remote-items-places-limit 30
  "Headings at most a host offers a peer as places.")

(defconst drover-remote-items-watched-limit 100
  "The lists of this host followed for peers at most, those they read last.
See `drover-remote-items--watched'.")

(defvar drover-remote-items-check-delay 1
  "Seconds before the followers are told of a list its sessions changed.
A session changes several times in a row: the list is told once.")

(defvar drover-remote-items-poll-interval 30
  "Seconds before the list of another host the side list shows is read again.
Though its host told no change: a change told may be lost, and a host of
an older drover tells neither a heading changing state nor a session
serving one.  See `drover-remote-items-keep-fresh'.")

(defconst drover-remote-items-lists-limit 50
  "Lists of the sessions of other hosts this host keeps at most, those read last.")

(defconst drover-remote-items-field-limit 4000
  "Characters at most of a field of an item an agent gives another host.
More than a list keeps of any field: what the host keeps of it is
bounded there, as for its own agents.")

(defconst drover-remote-items-wait 10
  "Seconds at most a host waits for the archived sessions it fetches.
Before telling a list asked with :wait, whose items tell the sessions
serving their headings, those archived since too.")

(defvar drover-remote-items-retry-delays '(5 15 60)
  "Seconds before each new try of a request for lists that failed.
The read of a list a view shows, and following a host: its Nth failure
in a row waits the Nth delay; past the last, nothing is tried until
its host grants access again, its list changes, or the user asks.")

(defconst drover-remote-items-timeout 60
  "Seconds a host may take to keep the items given, or to apply choices.
It looks for headings among its Org files, from a process.")

(defun drover-remote-items--load ()
  "Load what keeps and shows lists of items, which this file needs then."
  (require 'drover-items)
  (require 'drover-handoff)
  (require 'drover-task-org))

(defun drover-remote-items--kept-p ()
  "Return non-nil when this host may keep lists: it read them, or has their file."
  (or (featurep 'drover-items)
      (file-exists-p (expand-file-name "items.eld" drover-state-directory))))

;;;; On the owner

(defvar drover-remote-items--followers (make-hash-table :test #'eq :weakness 'key)
  "Connections whose peers follow this host's lists of items.")

(defvar drover-remote-items--changed nil
  "The keys of the lists changed that the followers are not told of yet.")

(defvar drover-remote-items--timer nil
  "The timer telling the followers the lists that changed, or nil.")

(defvar drover-remote-items--check-timer nil
  "The timer telling the followers the lists whose sessions changed, or nil.")

(defvar drover-remote-items--told (make-hash-table :test #'equal)
  "Since when the list of each session waits for a review, as last told.
By the key of the session, for those told the followers in a message
`items' (see `drover-remote-items--sessions-changed').")

(defvar drover-remote-items--watched (make-hash-table :test #'equal)
  "The lists of this host peers read, by the key of their conversation.
Each a plist of what a list told depends on, so that its followers are
told when it would be told otherwise though nothing changed the list
kept: :digest, the digest last told the followers (see
`drover-remote-items--digest'); :read, when a peer read it last; and, as
of that read, :serial, `drover-fetched-serial', :keys, the keys of the
sessions told with its items, and :headings, the Org IDs of their
headings.  `drover-remote-items-watched-limit' at most, those read
last.")

(defvar drover-remote-items--checks nil
  "The keys of the watched lists to tell the followers of when told otherwise now.")

(defun drover-remote-items--wire-key (key)
  "Return KEY, of a session of this host, as it travels, or nil."
  (when-let* ((id (drover-remote--wire-id (cdr key))))
    (vector (symbol-name (car key)) id)))

(defun drover-remote-items--session (message)
  "Return the session of this host MESSAGE's :key names, as it serves it, or nil."
  (when-let* ((key (drover-remote--key (plist-get message :key))))
    (car (drover-remote--served key))))

(defun drover-remote-items--allowed (peer what)
  "Return why PEER may not WHAT, changing a list of this host's, or nil.
A line; changing a list takes `act' access, as sending a prompt does."
  (let ((access (drover-remote--access peer)))
    (unless (drover-remote--allows-p access "send")
      (drover-remote--refuse-action peer what
                                    (format "%s has %s access" (drover-remote--label peer) access)))))

(defun drover-remote-items--wire-session (session)
  "Return SESSION, serving the heading of an item, as it travels.
:k is its key on its host, :h that host when it is not this one."
  (let* ((host (drover-session-host session))
         (key (if host (drover-session-id session) (drover-session-key session))))
    (list :k (or (and (consp key) (symbolp (car key)) (drover-remote-items--wire-key key)) :false)
          :h (or (drover-remote--plain host) :false)
          :ti (or (drover-remote--plain (drover-bound-line (format "%s" (drover-session-display-title session)) 160))
                  "")
          :st (symbol-name (or (drover-session-status session) 'idle))
          :ar (if (drover-session-archived session) t :false))))

(defun drover-remote-items--wire-item (item &optional sessions)
  "Return ITEM, of a list of this host, as it travels to peers.
With the status this host computes of it, what it found of its heading
and its sessions, the one that took it and those serving its heading:
SESSIONS when given, as `drover-items-sessions' tells them."
  (let ((told (drover-items-heading-told item))
        (link (plist-get item :link))
        (place (plist-get item :place))
        (sent (plist-get item :sent))
        (sessions (or sessions (drover-items-sessions item))))
    (cl-flet ((text (value) (or (drover-remote--plain value) :false)))
      (list :n (plist-get item :id)
            :ti (or (drover-remote--plain (plist-get item :title)) "")
            :st (symbol-name (drover-items-item-status item))
            :ln (if (and link (stringp (car link)))
                    (vector (drover-remote--plain (car link)) (text (cdr link)))
                  :false)
            :nx (text (plist-get item :next))
            :nt (text (plist-get item :note))
            :h (text (plist-get item :heading))
            :ht (text (car told))
            :hf (if (cdr told) t :false)
            :g (if (plist-get item :goes) (symbol-name (plist-get item :goes)) :false)
            :pl (if place
                    (list :uri (or (drover-remote--plain (plist-get place :uri)) "")
                          :name (or (drover-remote--plain (plist-get place :name)) "")
                          :id (text (plist-get place :id)))
                  :false)
            :sn (if (and sent (symbolp (car sent)) (drover-remote--number (cdr sent)))
                    (vector (symbol-name (car sent)) (cdr sent))
                  :false)
            :ss (vconcat (mapcar #'drover-remote-items--wire-session
                                 (seq-take sessions drover-remote-items-sessions-limit)))
            :c (or (drover-remote--number (plist-get item :created)) :false)
            :u (or (drover-remote--number (plist-get item :updated)) :false)))))

(defun drover-remote-items--digest (asked updated items)
  "Return the digest of a list as told: ASKED, UPDATED and ITEMS, as they travel.
A short string, another whenever a peer would be told something else of
the list: an item, the status a heading gives one, a session serving
one or its status.  A peer holding the list reads it again when told a
digest that is not the one of the list it holds."
  (secure-hash 'md5 (encode-coding-string (prin1-to-string (list asked updated items)) 'utf-8 t)))

(defun drover-remote-items--told-list (list)
  "Return what LIST, of this host, tells peers now, as a plist.
:asked, :updated and :items as they travel, :digest, their digest, and
what they depend on, as `drover-remote-items--watched' keeps it: :serial,
:keys and :headings."
  (let* ((drover-items--serving (or drover-items--serving
                                    (and (plist-get list :items) (drover-items--serving-table))))
         (keys nil)
         (items (vconcat
                 (mapcar (lambda (item)
                           (let ((sessions (drover-items-sessions item)))
                             (dolist (session sessions)
                               (push (drover-session-key session) keys))
                             (drover-remote-items--wire-item item sessions)))
                         (plist-get list :items))))
         (asked (or (drover-remote--number (plist-get list :asked)) :false))
         (updated (or (drover-remote--number (plist-get list :updated)) 0)))
    (list :asked asked :updated updated :items items
          :digest (drover-remote-items--digest asked updated items)
          :serial (drover-fetched-serial)
          :keys (delete-dups keys)
          :headings (seq-uniq (seq-keep (lambda (item) (plist-get item :heading)) (plist-get list :items))))))

(defun drover-remote-items--wire-list (record list &optional more told)
  "Return LIST, of the session RECORD of this host, as it travels to peers.
MORE is non-nil while the archived sessions serving its headings are
still fetched: asked again, it may tell more of them.  TOLD is what
`drover-remote-items--told-list' told of LIST, when the caller has it."
  (let ((told (or told (drover-remote-items--told-list list))))
    (list :k (drover-remote-items--wire-key (drover-session-key record))
          :ti (or (drover-remote--plain (drover-bound-line (format "%s" (drover-session-display-title record)) 300))
                  "")
          :a (plist-get told :asked)
          :u (plist-get told :updated)
          :d (plist-get told :digest)
          :more (if more t :false)
          :items (plist-get told :items))))

(defun drover-remote-items--following-p ()
  "Return non-nil when a peer connected follows this host's lists.
The connections that ended are forgotten; with none left, so are the
lists peers read."
  (dolist (connection (hash-table-keys drover-remote-items--followers))
    (unless (spyglass-connection-live-p connection)
      (remhash connection drover-remote-items--followers)))
  (or (> (hash-table-count drover-remote-items--followers) 0)
      (progn (clrhash drover-remote-items--watched)
             (setq drover-remote-items--checks nil)
             nil)))

(defun drover-remote-items--watch (key told)
  "Note that a peer read the list of the conversation KEY, told TOLD.
TOLD is of `drover-remote-items--told-list'.  The followers are told
from then on when the list would be told otherwise: its headings are
looked at every few seconds (see `drover-items-followed-functions'), and
the sessions told with it are followed (see
`drover-remote-items--sessions-changed').  A list told otherwise than
its followers were last told is told them soon: the peer reading has
it, the others do not."
  (let ((watch (gethash key drover-remote-items--watched)))
    (when (and watch (not (equal (plist-get watch :digest) (plist-get told :digest))))
      (drover-remote-items--check key))
    (puthash key (list :digest (if watch (plist-get watch :digest) (plist-get told :digest))
                       :read (float-time)
                       :serial (plist-get told :serial)
                       :keys (plist-get told :keys)
                       :headings (plist-get told :headings))
             drover-remote-items--watched)
    (when (> (hash-table-count drover-remote-items--watched) drover-remote-items-watched-limit)
      (let ((oldest nil))
        (maphash (lambda (other watch)
                   (when (and (not (equal other key))
                              (or (null oldest) (< (plist-get watch :read) (cdr oldest))))
                     (setq oldest (cons other (plist-get watch :read)))))
                 drover-remote-items--watched)
        (when oldest
          (remhash (car oldest) drover-remote-items--watched))))
    (add-hook 'drover-items-followed-functions #'drover-remote-items--followed-keys)
    (drover-items-keep-fresh)))

(defun drover-remote-items--followed-keys ()
  "Return the keys of the lists of this host peers read, while one follows.
For `drover-items-followed-functions': their headings are looked at
every few seconds, so that a state changing in Org here shows there."
  (and (drover-remote-items--following-p)
       (hash-table-keys drover-remote-items--watched)))

(defun drover-remote-items--check (key)
  "Tell the followers of the list of KEY soon, if it is told otherwise now.
Than they were last told: a second later, several checks made once."
  (cl-pushnew key drover-remote-items--checks :test #'equal)
  (unless drover-remote-items--check-timer
    (setq drover-remote-items--check-timer
          (run-at-time drover-remote-items-check-delay nil #'drover-remote-items--tell))))

(defun drover-remote-items--wire-reviews ()
  "Return the sessions of this host whose lists wait for a review, as they travel.
A vector of [KEY SINCE], `drover-remote-items-reviews-limit' at most."
  (let ((reviews nil)
        (count 0))
    (when (drover-remote-items--kept-p)
      (drover-remote-items--load)
      (maphash (lambda (key list)
                 (when-let* ((asked (drover-remote--number (plist-get list :asked))))
                   (dolist (session (drover-items--session-keys key))
                     (when-let* (((< count drover-remote-items-reviews-limit))
                                 ((drover-remote--served session))
                                 (wire (drover-remote-items--wire-key session)))
                       (cl-incf count)
                       (push (vector wire asked) reviews)))))
               (drover-items--table-lists (drover-items-load))))
    (vconcat (nreverse reviews))))

(defun drover-remote-items--await-archived (then)
  "Call THEN once the archived sessions fetched arrived.
Or after `drover-remote-items-wait' seconds: a backend may never answer."
  (let ((deadline (+ (float-time) drover-remote-items-wait))
        (timer nil))
    (setq timer
          (run-at-time 0.2 0.2
                       (lambda ()
                         (drover-with-reporting "remote items"
                           (when (or (> (float-time) deadline)
                                     (not (drover-fetch-pending-p drover-remote-items-wait)))
                             (cancel-timer timer)
                             (funcall then))))))))

(defun drover-remote-items--on-read (connection message reply)
  "Tell CONNECTION's peer, through REPLY, what MESSAGE asks of this host's lists.
With its :key, the list of that session, false when it has none, once
its headings were looked for; with :wait, once the archived sessions
serving them arrived too.  With :follow, the sessions whose lists wait
for a review, and the peer is told as a list changes, in messages
`items'."
  (condition-case err
      (let* ((follow (eq (plist-get message :follow) t))
             (reviews (and follow (list :reviews (drover-remote-items--wire-reviews))))
             (record (drover-remote-items--session message)))
        (when follow
          (puthash connection t drover-remote-items--followers)
          (add-hook 'drover-items-changed-hook #'drover-remote-items--list-changed)
          (add-hook 'drover-changed-hook #'drover-remote-items--sessions-changed))
        (cond
         ((null (plist-get message :key)) (funcall reply reviews))
         ((not record) (funcall reply nil "no such session here"))
         ((not (drover-remote-items--kept-p)) (funcall reply (append reviews (list :list :false))))
         (t
          (drover-remote-items--load)
          (let ((list (drover-items-list-of record))
                (key (drover-session-key record)))
            (if (null list)
                (funcall reply (append reviews (list :list :false)))
              (let ((pending (drover-items-want-archived list))
                    (tell (lambda ()
                            (drover-with-reporting "remote items"
                              ;; As they are now: the session may have changed meanwhile.
                              (let* ((record (or (car (drover-remote--served key)) record))
                                     (list (or (drover-items-list-of record) list))
                                     (told (drover-remote-items--told-list list)))
                                (drover-remote-items--watch (plist-get list :key) told)
                                (funcall reply
                                         (append reviews
                                                 (list :list (drover-remote-items--wire-list
                                                              record list
                                                              (drover-fetch-pending-p drover-remote-items-wait)
                                                              told)))))))))
                (drover-items-find-headings
                 list (lambda ()
                        (drover-with-reporting "remote items"
                          (if (and pending (eq (plist-get message :wait) t))
                              (drover-remote-items--await-archived tell)
                            (funcall tell)))))))))))
    (error (funcall reply nil (drover-error-message err)))))

(defun drover-remote-items--list-changed (key)
  "Tell the peers following this host's lists that the list of KEY changed.
A tenth of a second later, several changes told once.  For
`drover-items-changed-hook': KEY is the key of a conversation of this
host; a list of another host changing here is that host's to tell."
  (drover-with-reporting "remote items"
    (when (and (> (hash-table-count drover-remote-items--followers) 0)
               (not (drover-items--there-p key)))
      (cl-pushnew key drover-remote-items--changed :test #'equal)
      (unless drover-remote-items--timer
        (setq drover-remote-items--timer (run-at-time 0.1 nil #'drover-remote-items--tell))))))

(defun drover-remote-items--untold (session)
  "Return the key of the list of SESSION when its review is untold, else nil.
SESSION is the key of a session.  Its review is untold when this host
serves SESSION, its list waits for a review, and the followers were not
told so of SESSION."
  (when-let* ((record (car (drover-remote--served session)))
              (key (drover-items--key record))
              (asked (plist-get (drover-items--list key) :asked))
              ((not (equal (gethash session drover-remote-items--told) asked))))
    key))

(defun drover-remote-items--watched-changed ()
  "Check the lists peers read whose sessions changed, and tell them if need be.
As the side list of this host is drawn again (see
`drover-items--on-change'): a session told with an item changed, one
came to serve the heading of an item, or the archived sessions were
fetched.  The list is told otherwise only when what is told of those
sessions changed: see `drover-remote-items--check'."
  ;; One archived is told as archived once the archived sessions are fetched again.
  (when (and (consp drover-changed-sessions)
             (seq-some (lambda (session) (null (drover-index-session session))) drover-changed-sessions))
    (let ((keys nil))
      (maphash (lambda (_key watch) (setq keys (append (plist-get watch :keys) keys)))
               drover-remote-items--watched)
      (drover-items-fetch-gone keys)))
  (maphash (lambda (key watch)
             (when (or (eq drover-changed-sessions t)
                       (not (eql (plist-get watch :serial) (drover-fetched-serial)))
                       (seq-some (lambda (session)
                                   (or (member session (plist-get watch :keys))
                                       (when-let* ((headings (plist-get watch :headings))
                                                   (record (drover-index-session session)))
                                         (member (drover-task-id-of record) headings))))
                                 drover-changed-sessions))
               (drover-remote-items--check key)))
           drover-remote-items--watched))

(defun drover-remote-items--sessions-changed ()
  "Tell the followers the reviews of the sessions that came to show a list.
A list is its conversation's, and the session showing a conversation
changes: a terminal resuming it takes the place of the record of its
transcript, under another key, which the followers were told nothing
of.  And the lists peers read whose sessions changed are checked (see
`drover-remote-items--watched-changed').  For `drover-changed-hook',
while a peer follows and lists are kept."
  (drover-with-reporting "remote items"
    (when (and (drover-remote-items--following-p)
               (featurep 'drover-items))
      (drover-remote-items--watched-changed)
      (let ((untold nil))
        (if (eq drover-changed-sessions t)
            (maphash (lambda (key list)
                       (when (plist-get list :asked)
                         (when (seq-some #'drover-remote-items--untold (drover-items--session-keys key))
                           (push key untold))))
                     (drover-items--table-lists (drover-items-load)))
          (dolist (session drover-changed-sessions)
            (when-let* ((key (drover-remote-items--untold session)))
              (push key untold))))
        (mapc #'drover-remote-items--list-changed untold)))))

(defun drover-remote-items--tell ()
  "Tell the followers the lists that changed: their sessions, and their reviews.
A message `items' each: :k, the keys of the sessions showing its
conversation that this host serves, :a, since when it waits for a
review, or false, :u, when it changed last, and, for a list a peer
read, :d, the digest of what is told of it now (see
`drover-remote-items--digest').  A list kept as it was whose sessions
changed (see `drover-remote-items--check') is told only when its digest
is another than the one last told."
  (drover-with-reporting "remote items"
    (dolist (timer (list drover-remote-items--timer drover-remote-items--check-timer))
      (when (timerp timer)
        (cancel-timer timer)))
    (setq drover-remote-items--timer nil
          drover-remote-items--check-timer nil)
    (let* ((changed (nreverse drover-remote-items--changed))
           (checks (seq-difference (nreverse drover-remote-items--checks) changed)))
      (setq drover-remote-items--changed nil
            drover-remote-items--checks nil)
      (when (and (featurep 'drover-items) (drover-remote-items--following-p))
        ;; The sessions serving headings are gathered once for all the lists told.
        (let ((drover-items--serving
               (and (seq-some (lambda (key) (gethash key drover-remote-items--watched)) (append changed checks))
                    (drover-items--serving-table))))
          (dolist (key (append changed checks))
            (let* ((list (drover-items--list key))
                   (watch (gethash key drover-remote-items--watched))
                   (told (and watch list (drover-remote-items--told-list list)))
                   (sessions (vconcat (seq-keep (lambda (session)
                                                  (and (drover-remote--served session)
                                                       (drover-remote-items--wire-key session)))
                                                (seq-take (drover-items--session-keys key) 8)))))
              (when (and watch (null list))
                (remhash key drover-remote-items--watched))
              (when (and (length> sessions 0)
                         (or (member key changed)
                             (and told (not (equal (plist-get told :digest) (plist-get watch :digest))))))
                (let ((message (append (list :t "items" :k sessions
                                             :a (or (drover-remote--number (plist-get list :asked)) :false)
                                             :u (or (drover-remote--number (plist-get list :updated)) 0))
                                       (and told (list :d (plist-get told :digest))))))
                  (when told
                    (puthash key (list :digest (plist-get told :digest) :read (plist-get watch :read)
                                       :serial (plist-get told :serial) :keys (plist-get told :keys)
                                       :headings (plist-get told :headings))
                             drover-remote-items--watched))
                  (dolist (session (drover-items--session-keys key))
                    (if (plist-get list :asked)
                        (puthash session (plist-get list :asked) drover-remote-items--told)
                      (remhash session drover-remote-items--told)))
                  (dolist (connection (hash-table-keys drover-remote-items--followers))
                    (drover-remote--send connection message)))))))))))

(defun drover-remote-items--once (state id reply perform)
  "Perform a peer's request of identifier ID once, in STATE, answering REPLY.
PERFORM is called with a function of an outcome and what more to
answer: the outcome, a plist, (:failure WHY) for a refusal, is kept for
the request asked again after its stream ended, which gets it rather
than be performed twice; what more, such as the list, goes to those
waiting now alone."
  (let ((known (and (stringp id) (gethash id (drover-remote--state-outcomes state)))))
    (cond
     ((not (and (stringp id) (string-match-p drover-remote--id-regexp id)))
      (funcall reply nil "no identifier"))
     ((and known (car known)) (drover-remote--new-reply reply (cdr known)))
     (known (setcdr known (cons reply (cdr known))))
     (t
      (drover-remote--begin-outcome state id reply)
      (funcall perform
               (lambda (outcome &optional more)
                 (let ((entry (gethash id (drover-remote--state-outcomes state))))
                   (puthash id (cons t outcome) (drover-remote--state-outcomes state))
                   (dolist (pending (cdr entry))
                     (drover-with-reporting "remote items"
                       (drover-remote--new-reply pending (append outcome more)))))))))))

(defun drover-remote-items--later (finish function &rest arguments)
  "Call FUNCTION with ARGUMENTS, then FINISH, from a timer.
Out of the filter of the stream the request came by.  FINISH is the
function of `drover-remote-items--once': an error tells it why."
  (run-at-time 0 nil
               (lambda ()
                 (drover-with-reporting "remote items"
                   (condition-case err
                       (apply function (append arguments (list finish)))
                     (error (funcall finish (list :failure (or (drover-bound-line (drover-error-message err))
                                                               "failed")))))))))

(defun drover-remote-items--on-goes (peer message reply)
  "Say for PEER where the item MESSAGE names goes, and tell REPLY the list.
MESSAGE's :key names the session, :n the item's number and :goes one of
`drover-items-destinations'.  An item done or decided goes nowhere."
  (condition-case err
      (let ((why (drover-remote-items--allowed peer "say where an item goes"))
            (record (drover-remote-items--session message)))
        (cond
         (why (funcall reply nil why))
         ((not record) (funcall reply nil "no such session here"))
         (t
          (drover-remote-items--load)
          (let* ((key (drover-items--key record))
                 (list (drover-items--list key))
                 (number (plist-get message :n))
                 (goes (car (memq (drover-remote--symbol (plist-get message :goes)) drover-items-destinations)))
                 (item (and list (natnump number) (drover-items--find list number))))
            (when list
              (drover-items--refresh list))
            (cond
             ((not goes) (funcall reply nil "no such place for an item"))
             ((not item) (funcall reply nil "its list holds no such item"))
             ((drover-items-closed-p item)
              (funcall reply nil (format "item %d is %s: it goes nowhere" number (drover-items-item-status item))))
             (t (funcall reply (list :list (drover-remote-items--wire-list
                                            record (drover-quietly (drover-items-set-goes key number goes)))))))))))
    (error (funcall reply nil (drover-error-message err)))))

(defun drover-remote-items--places-given (value)
  "Return the places VALUE gives, received with a request `items-apply'.
An alist (NUMBER . PLACE), PLACE a plist of :id, an Org ID, or nil for a
place left to the agent, and :name; `invalid' when VALUE is none."
  (cond
   ((null value) nil)
   ((not (and (vectorp value) (<= (length value) drover-items-limit))) 'invalid)
   (t
    (let ((places nil)
          (invalid nil))
      (seq-doseq (entry value)
        (let ((number (and (consp entry) (keywordp (car entry)) (plist-get entry :n)))
              (id (and (consp entry) (plist-get entry :id))))
          (if (and (natnump number)
                   (or (memq id '(nil :false))
                       (and (stringp id) (string-match-p drover-items--id-regexp id))))
              (push (cons number (list :id (and (stringp id) id)
                                       :name (drover-remote--line (plist-get entry :name) 1000)))
                    places)
            (setq invalid t))))
      (if invalid 'invalid (nreverse places))))))

(defun drover-remote-items--place (number given marker)
  "Return the place of the heading at MARKER, for the item NUMBER, or why not.
GIVEN is what the peer gave, a plist of :id and :name.  A place as
`drover-handoff-read-place' returns one, or a line: this host found no
such heading, or its agent may not write under it."
  (if (null marker)
      (format "item %d: %s finds no heading of ID %s in its Org files" number (drover-host-label nil)
              (plist-get given :id))
    (let* ((buffer (marker-buffer marker))
           (file (buffer-file-name (or (buffer-base-buffer buffer) buffer))))
      (unwind-protect
          (cond
           ((or (null file) (drover-task-org-refused-p file))
            (format "item %d: %s writes no heading in %s" number (drover-host-label nil)
                    (if file (abbreviate-file-name file) "that buffer")))
           ((and (fboundp 'anvil-org--find-allowed-file)
                 (not (ignore-errors (anvil-org--find-allowed-file (expand-file-name file)))))
            (format "item %d: Anvil's Org tools on %s do not write %s" number (drover-host-label nil)
                    (abbreviate-file-name file)))
           (t
            (let ((id (drover-task-org-place-id marker)))
              (list :uri (concat "org-id://" id)
                    :name (or (plist-get given :name)
                              (drover-bound-line (format "%s" (plist-get (drover-task-org-read marker) :title)) 300)
                              id)
                    :file file :id id))))
        (set-marker marker nil)))))

(defun drover-remote-items--find-places (given then)
  "Look for the headings of GIVEN among this host's Org files, then call THEN.
GIVEN is an alist (NUMBER . PLACE) of places naming an Org ID.  THEN
gets the alist (NUMBER . PLACE) of those found, as items keep places,
and the lines telling why the others are none."
  (let ((left (length given))
        (places nil)
        (problems nil))
    (if (null given)
        (funcall then nil nil)
      (pcase-dolist (`(,number . ,place) given)
        (drover-task-org-find
         (plist-get place :id)
         (lambda (marker)
           (drover-with-reporting "remote items"
             (let ((found (condition-case err
                              (drover-remote-items--place number place marker)
                            (error (format "item %d: %s" number (drover-error-message err))))))
               (if (stringp found)
                   (push found problems)
                 (push (cons number found) places)))
             (when (zerop (cl-decf left))
               (funcall then places (nreverse problems))))))))))

(defun drover-remote-items--apply (peer message finish)
  "Apply for PEER where the items of the list MESSAGE names go, then call FINISH.
MESSAGE's :key names the session, its :places the place of the heading
of each item that needs one (see `drover-items--needs-place-p'): an Org
ID this host must find among its Org files, or none, which leaves the
place to the session's agent.  The session is then told as this host's
own user's choices tell it (see `drover-items-tell').  FINISH is the
function of `drover-remote-items--once'."
  (drover-remote-items--load)
  (let* ((record (drover-remote-items--session message))
         (key (and record (drover-items--key record)))
         (list (and key (drover-items--list key)))
         (given (drover-remote-items--places-given (plist-get message :places)))
         (title (and record (drover-bound-line (format "%s" (drover-session-display-title record)) 80))))
    (cond
     ((not record) (funcall finish (list :failure "no such session here")))
     ((not list) (funcall finish (list :failure (format "%s has no list of items" title))))
     ((eq given 'invalid) (funcall finish (list :failure "places of no known shape")))
     ((not (drover-supports-p record :submit))
      (funcall finish (list :failure (format "%s takes no prompt from drover: its harness, %s, cannot be told where its items go"
                                             title (drover-backend-label (drover-session-backend record))))))
     (t
      (drover-items--refresh list)
      (let* ((needing (seq-filter #'drover-items--needs-place-p (plist-get list :items)))
             (numbers (mapcar (lambda (item) (plist-get item :id)) needing))
             (missing (seq-remove (lambda (number) (assq number given)) numbers)))
        (if missing
            (funcall finish (list :refused (vector (format "%s needs a place for the heading of item%s %s: read its list again"
                                                           title (if (cdr missing) "s" "")
                                                           (mapconcat #'number-to-string missing ", ")))))
          (drover-remote-items--find-places
           (seq-filter (lambda (entry) (and (memq (car entry) numbers) (plist-get (cdr entry) :id))) given)
           (lambda (places problems)
             (if problems
                 (progn
                   (drover-remote--refuse-action peer "apply the items of a session" (car problems))
                   (funcall finish (list :refused (vconcat problems))))
               (condition-case err
                   (progn
                     (dolist (number numbers)
                       (drover-items--put key number :place (alist-get number places)))
                     (dolist (place places)
                       (drover-handoff-note-place (cdr place)))
                     (pcase-let ((`(,count . ,waits) (drover-quietly (drover-items-tell record key))))
                       (drover-remote--event peer 'items "applied the items of %s: told of %d" title count)
                       (funcall finish (list :sent count :waits (if waits t :false))
                                (list :list (drover-remote-items--wire-list record (drover-items--list key))))))
                 (error (funcall finish (list :failure (or (drover-bound-line (drover-error-message err))
                                                           "failed"))))))))))))))

(defun drover-remote-items--given (value)
  "Return the items VALUE gives, received with a request `items-set'.
As `drover-items-check' takes them: each a plist of :index and the
fields given, :unknown, the names of fields that are none, and
:malformed for an item that is no object.  A field's text is cut to
`drover-remote-items-field-limit' characters; a value that is neither a
text nor a number is t, which no field takes.  `invalid' when VALUE is
no array of `drover-items-limit' items at most."
  (cond
   ((null value) nil)
   ((not (and (vectorp value) (<= (length value) drover-items-limit))) 'invalid)
   (t
    (let ((index 0))
      (mapcar
       (lambda (object)
         (cl-incf index)
         (if (not (and (consp object) (keywordp (car object))))
             (list :index index :malformed t)
           (let ((given (list :index index))
                 (unknown (plist-get object :unknown)))
             (dolist (key drover-items-fields)
               (when (plist-member object key)
                 (let ((field (plist-get object key)))
                   (setq given
                         (plist-put given key
                                    (cond ((stringp field)
                                           (string-limit field drover-remote-items-field-limit))
                                          ((integerp field) field)
                                          ((memq field '(nil :false)) nil)
                                          (t t)))))))
             (when (eq (plist-get object :malformed) t)
               (setq given (plist-put given :malformed t)))
             (when (vectorp unknown)
               (when-let* ((names (seq-keep (lambda (name) (drover-remote--line name 40)) (seq-take unknown 20))))
                 (setq given (plist-put given :unknown names))))
             given)))
       value)))))

(defun drover-remote-items--set (peer message finish)
  "Keep for PEER the items MESSAGE gives the list of one of this host's sessions.
MESSAGE's :key names the session, its :items the items, as an agent of
PEER gave them (see `drover-remote-items--given'), and :review, false
to keep the list without asking the user to review it.  They are
checked here, where their links and headings are (see
`drover-items-check'): what refuses them is told, each item named, and
nothing kept.  FINISH is the function of `drover-remote-items--once'."
  (drover-remote-items--load)
  (let* ((record (drover-remote-items--session message))
         (given (drover-remote-items--given (plist-get message :items)))
         (review (not (eq (plist-get message :review) :false)))
         (title (and record (drover-bound-line (format "%s" (drover-session-display-title record)) 80))))
    (cond
     ((not record) (funcall finish (list :failure "no such session here")))
     ((eq given 'invalid) (funcall finish (list :failure "items of no known shape")))
     ((and (null given) (null (drover-items-list-of record)))
      (funcall finish (list :failure (format "%s has no list yet: give its items" title))))
     (t
      (drover-items-check
       record given
       (lambda (result)
         (drover-with-reporting "remote items"
           (condition-case err
               (if (cdr result)
                   (funcall finish (list :refused (vconcat (mapcar (lambda (problem)
                                                                     (drover-bound-line problem 600))
                                                                   (seq-take (cdr result) 200)))))
                 (let ((list (drover-quietly (drover-items-set record (car result) review))))
                   (drover-remote--event peer 'items "gave the list of %s %d item%s" title (length given)
                                         (if (length= given 1) "" "s"))
                   (funcall finish (list :kept (length given))
                            (list :list (drover-remote-items--wire-list record list)))))
             (error (funcall finish (list :failure (or (drover-bound-line (drover-error-message err))
                                                       "failed"))))))))))))

(defun drover-remote-items--places (record)
  "Return the headings this host offers as places for the items of RECORD.
Plists of :id and :name, the likeliest first: the heading of the task
RECORD serves, the places its items have, then the places chosen last
on this host (see `drover-handoff-places')."
  (drover-remote-items--load)
  (let ((places nil)
        (seen nil))
    (cl-flet ((add (id name)
                (when (and (stringp id) (string-match-p drover-items--id-regexp id) (not (member id seen)))
                  (push id seen)
                  (push (list :id id :name (or (drover-bound-line (and (stringp name) name) 300) id)) places))))
      (when-let* (((require 'drover-task nil t))
                  (id (drover-task-id-of record))
                  (info (drover-task-info id)))
        (add (plist-get info :id) (plist-get info :title)))
      (dolist (item (plist-get (drover-items-list-of record) :items))
        (when-let* ((place (plist-get item :place)))
          (add (plist-get place :id) (plist-get place :name))))
      (dolist (place drover-handoff-places)
        (add (plist-get place :id) (plist-get place :name))))
    (seq-take (nreverse places) drover-remote-items-places-limit)))

(defun drover-remote-items--on-places (peer message reply)
  "Tell PEER, through REPLY, the places this host offers for a session's items.
MESSAGE's :key names the session.  For a peer that reads no place as
Org's refile reads one, such as a phone: each is a heading of this
host's Org files, by its Org ID and its name."
  (condition-case err
      (let ((why (drover-remote-items--allowed peer "read the places of headings"))
            (record (drover-remote-items--session message)))
        (cond
         (why (funcall reply nil why))
         ((not record) (funcall reply nil "no such session here"))
         (t (funcall reply
                     (list :places (vconcat (mapcar (lambda (place)
                                                      (list :id (drover-remote--plain (plist-get place :id))
                                                            :name (drover-remote--plain (plist-get place :name))))
                                                    (drover-remote-items--places record))))))))
    (error (funcall reply nil (drover-error-message err)))))

;;;###autoload
(defun drover-remote-items-answer (state peer connection message reply)
  "Answer PEER's request MESSAGE about this host's lists of items, through REPLY.
STATE is the remote layer's, CONNECTION the one MESSAGE came by."
  (pcase (plist-get message :op)
    ("items" (drover-remote-items--on-read connection message reply))
    ("items-goes" (drover-remote-items--on-goes peer message reply))
    ("items-places" (drover-remote-items--on-places peer message reply))
    ((and (or "items-apply" "items-set") op)
     (let ((what (if (equal op "items-apply") "apply the items of a session" "give a session's list its items")))
       (if-let* ((why (drover-remote-items--allowed peer what)))
           (funcall reply nil why)
         (drover-remote-items--once
          state (plist-get message :id) reply
          (lambda (finish)
            (drover-remote-items--later finish
                                        (if (equal op "items-apply")
                                            #'drover-remote-items--apply
                                          #'drover-remote-items--set)
                                        peer message))))))
    (_ (funcall reply nil "unknown request"))))

;;;; On the viewer

(defvar drover-remote-items--lists (make-hash-table :test #'equal)
  "What each host told of the lists of its sessions, by the session's key here.
Each a plist: :list, the list as `drover-remote-items--decode' reads
it, nil for a session without one; :read, when it was told, a float
time, nil until then; :asked, when it was asked, while not answered;
:failure, why its host did not tell it, a line; :tries, how many reads
in a row failed; :pending, how many changes asked of its host are not
answered, and :since, when the last was asked: the answer to the last
tells the list as its host keeps it then.  An entry without :read is of
a list a view wants: it is read once its host can tell it.")

(defvar drover-remote-items--follows (make-hash-table :test #'equal)
  "How following the lists of each host stands, by its name.
Each a plist: :tries, how many requests to follow it failed in a row,
and :timer, the timer of the next try.")

(defvar drover-remote-items--reviews (make-hash-table :test #'equal)
  "The sessions of each host whose lists wait for a review, by the host's name.
Each a hash table of since when, by the session's key there.")

(defun drover-remote-items--offset (peer)
  "Return how far PEER's clock is ahead of this host's, in seconds."
  (or (when-let* ((connection (drover-remote--peer-connection peer)))
        (spyglass-connection-clock-offset connection))
      0))

(defun drover-remote-items--entry (key)
  "Return what the host of the session KEY told of its list, a plist, or nil."
  (gethash key drover-remote-items--lists))

(defun drover-remote-items--note (key &rest properties)
  "Keep PROPERTIES of what the host of the session KEY told of its list.
The lists read longest ago go past `drover-remote-items-lists-limit'."
  (let ((entry (copy-sequence (gethash key drover-remote-items--lists))))
    (cl-loop for (property value) on properties by #'cddr
             do (setq entry (plist-put entry property value)))
    (puthash key entry drover-remote-items--lists)
    (when (> (hash-table-count drover-remote-items--lists) drover-remote-items-lists-limit)
      (let ((oldest nil))
        (maphash (lambda (other entry)
                   (unless (or (equal other key) (> (drover-remote-items--pending entry) 0))
                     ;; One wanted and never read is as old as its last asking.
                     (let ((time (or (plist-get entry :read) (plist-get entry :asked) 0)))
                       (when (or (null oldest) (< time (cdr oldest)))
                         (setq oldest (cons other time))))))
                 drover-remote-items--lists)
        (when oldest
          (remhash (car oldest) drover-remote-items--lists))))
    entry))

(defun drover-remote-items-list (key)
  "Return the list its host told of the session KEY, a key here, or nil.
Nil until it was read, and for a session without a list."
  (plist-get (drover-remote-items--entry key) :list))

(defun drover-remote-items--key-peer (key)
  "Return the peer owning the session KEY, a key here, or nil."
  (seq-find (lambda (peer) (eq (drover-remote--peer-backend peer) (car key)))
            (drover-remote--peers)))

(defun drover-remote-items--key-label (key)
  "Return how views name the host of the session KEY, a key here.
Its peer's label; for a host that is no peer, its name, as its backend
is named after it."
  (if-let* ((peer (drover-remote-items--key-peer key)))
      (drover-remote--label peer)
    (drover-host-label (string-remove-prefix "remote:" (symbol-name (car key))))))

(defun drover-remote-items--wire (key)
  "Return the owner's key of the session KEY, a key here, as it travels."
  (vector (symbol-name (cadr key)) (cddr key)))

(defun drover-remote-items--asked-p (entry)
  "Return non-nil while the read ENTRY tells was asked may still be answered.
A read is answered, or fails, within its request's time; one whose
answer never came, its request lost with the layer that made it, stops
counting past that."
  (when-let* ((asked (plist-get entry :asked)))
    (< (- (float-time) asked) (+ drover-remote-request-timeout drover-remote-items-wait 10))))

(defun drover-remote-items--pending (entry)
  "Return how many changes ENTRY tells were asked of its host and not answered.
Those asked longer ago than a request may take count no more: their
answers were lost, and the list would never be read again."
  (let ((pending (or (plist-get entry :pending) 0))
        (since (plist-get entry :since)))
    (if (and (> pending 0) since (< (- (float-time) since) drover-remote-items-timeout))
        pending
      0)))

(defun drover-remote-items-review-since (session)
  "Return since when the list of SESSION, of another host, waits for a review.
As its host told, on this host's clock; nil when it does not.  A lookup:
lists ask it of every row they draw."
  (when-let* ((reviews (gethash (drover-session-host session) drover-remote-items--reviews)))
    (gethash (drover-session-id session) reviews)))

(defun drover-remote-items--row-review (session)
  "Return since when the list of SESSION waits for a review, for a row of a list.
A value of `drover-list-review-function', of this file alone: the lists
of this host's sessions are told by `drover-items', which takes its
place as it loads."
  (and (drover-session-host session)
       (drover-remote-items-review-since session)))

(defun drover-remote-items--tell-rows ()
  "Have the rows of lists tell the reviews other hosts told wait.
When nothing tells them of reviews: without loading `drover-items',
which a host of no list has no use for, and which tells them itself
once loaded (see `drover-items-review-since')."
  (unless (bound-and-true-p drover-list-review-function)
    (setq drover-list-review-function #'drover-remote-items--row-review)))

(defun drover-remote-items--refusal (key &optional action)
  "Return why the list of the session KEY, a key here, cannot be read, or nil.
A line.  With ACTION, why it cannot be changed so.  See
`drover-remote-items-refusal'."
  (let ((peer (drover-remote-items--key-peer key))
        (label (drover-remote-items--key-label key)))
    (cond
     ((not peer) (format "%s is not a peer of this host" label))
     ((not (drover-remote--capable-p peer "items"))
      (format "%s runs an older drover, which keeps no list of items for other hosts: update it there" label))
     ((not (eq (drover-remote--peer-state peer) 'open)) (format "%s is not connected" label))
     ((and action (not (drover-remote--allows-p (or (drover-remote--peer-granted peer) 'read) "send")))
      (format "%s grants this host %s access" label (or (drover-remote--peer-granted peer) "read"))))))

(defun drover-remote-items-refusal (session &optional action)
  "Return why the list of SESSION, of another host, cannot be read, a line, or nil.
With ACTION, why it cannot be changed so: \"change\", \"give\" or
\"apply\", which sends SESSION a prompt.  Its host is not a peer, runs a
drover that keeps no list for others, named so, is not connected, or
grants no such access."
  (or (drover-remote-items--refusal (drover-session-key session) action)
      (and (equal action "apply")
           (drover-remote--refusal (drover-remote--peer (drover-session-host session)) session "send"))))

(defun drover-remote-items-key-state (key)
  "Return why the list of the session KEY, a key here, does not show, or nil.
A line: its host cannot tell it, and why, did not tell it, or is asked
for it.  Nil once its host told it, a list or that it has none; it then
shows as last told, whatever became of its host since."
  (let ((entry (drover-remote-items--entry key))
        (label (drover-remote-items--key-label key)))
    (cond
     ((plist-get entry :read) nil)
     ((drover-remote-items--refusal key))
     ((and (plist-get entry :failure) (not (drover-remote-items--asked-p entry)))
      (format "%s did not tell its list: %s" label (plist-get entry :failure)))
     (t (format "Reading its list on %s…" label)))))

(defun drover-remote-items-state (session)
  "Return why the list of SESSION, of another host, does not show, or nil.
See `drover-remote-items-key-state'."
  (drover-remote-items-key-state (drover-session-key session)))

(defun drover-remote-items--decode-sessions (name value)
  "Return VALUE, the sessions the host NAME told serve a heading, as plists.
Each of :key, its key here when this host can name it: one of NAME's,
of this host's, or of a peer's; :host, :title, :status and :archived."
  (and (vectorp value)
       (seq-keep
        (lambda (data)
          (when (and (consp data) (keywordp (car data)))
            (let* ((there (drover-remote--key (plist-get data :k)))
                   (told (plist-get data :h))
                   (host (and (stringp told) (string-match-p drover-remote--name-regexp told) told))
                   (other (and host (not (drover-host-local-p host)) (drover-remote--find-peer host))))
              (list :key (cond ((null there) nil)
                               ((null host) (drover-remote-session-key name there))
                               ((drover-host-local-p host) there)
                               (other (drover-remote-session-key (drover-remote--peer-name other) there)))
                    :host (cond ((null host) name)
                                ((drover-host-local-p host) nil)
                                (t host))
                    :title (or (drover-remote--line (plist-get data :ti) 160) "A session")
                    :status (drover-remote--status (plist-get data :st))
                    :archived (eq (plist-get data :ar) t)))))
        (seq-take value drover-remote-items-sessions-limit))))

(defun drover-remote-items--decode-item (name data offset)
  "Return DATA, an item the host NAME told, as an item of `drover-items', or nil.
Its times are moved OFFSET seconds.  Whatever it holds is checked and
bounded; :there holds what NAME found of its heading (see the plist of
lists of `drover-items')."
  (when-let* (((and (consp data) (keywordp (car data))))
              (number (plist-get data :n))
              ((and (natnump number) (< 0 number 1000000)))
              (status (car (memq (drover-remote--symbol (plist-get data :st)) drover-items-statuses))))
    (let* ((link (plist-get data :ln))
           (place (plist-get data :pl))
           (sent (plist-get data :sn))
           (note (plist-get data :nt))
           (heading (let ((id (plist-get data :h)))
                      (and (stringp id) (string-match-p drover-items--id-regexp id) id))))
      (drover-items--bound
       (list :id number
             :title (or (drover-remote--line (plist-get data :ti) drover-items-title-limit) "")
             :status status
             :link (and (vectorp link) (length= link 2)
                        (when-let* ((target (drover-remote--line (aref link 0) drover-items-link-limit)))
                          (cons target (drover-remote--line (aref link 1) 200))))
             :next (drover-remote--line (plist-get data :nx) drover-items-next-limit)
             :note (and (stringp note) (drover-bound-text note drover-items-note-lines drover-items-note-limit))
             :heading heading
             :heading-title (and heading (drover-remote--line (plist-get data :ht) 300))
             :goes (car (memq (drover-remote--symbol (plist-get data :g)) drover-items-destinations))
             :place (and (consp place) (keywordp (car place))
                         (when-let* ((uri (drover-remote--line (plist-get place :uri) 4000)))
                           (let ((id (plist-get place :id)))
                             (list :uri uri
                                   :name (or (drover-remote--line (plist-get place :name) 1000) "")
                                   :id (and (stringp id) (string-match-p drover-items--id-regexp id) id)))))
             :sent (and (vectorp sent) (length= sent 2)
                        (when-let* ((goes (car (memq (drover-remote--symbol (aref sent 0)) drover-items-destinations)))
                                    (time (drover-remote--time (aref sent 1) offset)))
                          (cons goes time)))
             :created (drover-remote--time (plist-get data :c) offset)
             :updated (drover-remote--time (plist-get data :u) offset)
             :there (list :host name
                          :found (eq (plist-get data :hf) t)
                          :sessions (drover-remote-items--decode-sessions name (plist-get data :ss))))))))

(defun drover-remote-items--told-digest (value)
  "Return VALUE, the digest a host told of a list, when it is one, else nil."
  (and (stringp value)
       (string-match-p "\\`[0-9a-f]\\{8,64\\}\\'" value)
       (substring-no-properties value)))

(defun drover-remote-items--decode (name data offset)
  "Return DATA, a list the host NAME told, as a list of `drover-items', or nil.
Its times are moved OFFSET seconds, NAME's clock being that far ahead.
:key is the key here of its session, :host NAME, :stamp when it changed
last as NAME told it, :digest the digest NAME told of it, nil from an
older drover (see `drover-remote-items--digest'), and :more non-nil
while NAME may tell more of the sessions serving its headings.  Nil
when DATA names no session."
  (when-let* (((and (consp data) (keywordp (car data))))
              (there (drover-remote--key (plist-get data :k))))
    (let ((items (plist-get data :items))
          (seen (make-hash-table :test #'eql)))
      (list :key (drover-remote-session-key name there)
            :host name
            :title (drover-remote--line (plist-get data :ti) 300)
            :asked (drover-remote--time (plist-get data :a) offset)
            :updated (or (drover-remote--time (plist-get data :u) offset) 0)
            :stamp (drover-remote--number (plist-get data :u))
            :digest (drover-remote-items--told-digest (plist-get data :d))
            :more (eq (plist-get data :more) t)
            :items (and (vectorp items)
                        (seq-keep (lambda (data)
                                    (when-let* ((item (drover-remote-items--decode-item name data offset))
                                                ((not (gethash (plist-get item :id) seen))))
                                      (puthash (plist-get item :id) t seen)
                                      item))
                                  (seq-take items drover-items-limit)))))))

(defun drover-remote-items--review (name there since)
  "Note that the list of the session THERE of the host NAME waits since SINCE.
THERE is its key on NAME; SINCE nil when it does not wait.  Its rows
are drawn again when that changed."
  (let ((reviews (or (gethash name drover-remote-items--reviews)
                     (puthash name (make-hash-table :test #'equal) drover-remote-items--reviews))))
    (unless (equal (gethash there reviews) since)
      (if (and since (or (gethash there reviews)
                         (< (hash-table-count reviews) (* 2 drover-remote-items-reviews-limit))))
          (puthash there since reviews)
        (remhash there reviews))
      (drover-remote-items--tell-rows)
      (drover-views-changed (list (drover-remote-session-key name there))))))

(defun drover-remote-items--install (key name data offset)
  "Keep DATA, the list the host NAME told of the session KEY, and show it.
DATA is as received, false for a session without a list; OFFSET is how
far NAME's clock is ahead.  Return the list, nil for none; `invalid'
when DATA is no list, which keeps nothing.  A list read before and told
the same again, by its digest, is kept and draws nothing."
  (let* ((list (and (consp data) (drover-remote-items--decode name data offset)))
         (entry (drover-remote-items--entry key))
         (digest (plist-get list :digest))
         ;; Read again and told the same: nothing to draw.
         (same (and digest (plist-get entry :read)
                    (equal digest (plist-get (plist-get entry :list) :digest)))))
    (if (and (consp data) (or (null list) (not (equal (plist-get list :key) key))))
        'invalid
      (drover-remote-items--note key :list list :read (float-time) :asked nil :failure nil :tries nil)
      (drover-remote-items--review name (cdr key) (plist-get list :asked))
      (unless same
        (drover-items--changed key))
      list)))

(defun drover-remote-items-read-key (key &optional callback wait)
  "Ask its host for the list of items of the session KEY, a key here.
Nothing is waited for.  Once it answered, the list is kept, lists and
the side list showing the session are drawn again, and CALLBACK, if
any, gets (:list LIST), LIST nil for a session without one, or
\(:failure WHY).  With WAIT, the host answers once the archived sessions
serving the headings of its items arrived there, ten seconds at most;
without, a list telling it may know more of them is asked again so,
once.

The session need not be listed here: a host coming back grants access
before its sessions arrive.  A host that cannot tell the list now, not
connected or not known to keep lists, is not asked: the list is
remembered as wanted, and read once its host can tell it (see
`drover-remote-items-follow').  A read that fails is tried again for a
list a view shows (see `drover-remote-items--retry')."
  (drover-remote-items--load)
  (let ((why (drover-remote-items--refusal key))
        (entry (drover-remote-items--entry key)))
    (if why
        (progn
          (unless entry
            (drover-remote-items--note key :read nil))
          (when callback
            (funcall callback (list :failure why))))
      (let* ((peer (drover-remote-items--key-peer key))
             (name (drover-remote--peer-name peer))
             (asked (float-time)))
        (drover-remote-items--note key :asked asked)
        ;; Its line tells it is read, unless the view asking is being drawn.
        (unless (or (plist-get entry :read) (bound-and-true-p drover-items--drawing))
          (drover-items--changed key))
        (drover-remote--request
         peer (append (list :op "items" :key (drover-remote-items--wire key))
                      (and wait (list :wait t)))
         (lambda (reply error)
           (drover-with-reporting "remote items"
             (let* ((entry (drover-remote-items--entry key))
                    (busy (> (drover-remote-items--pending entry) 0))
                    (list (cond (error nil)
                                ;; A change asked meanwhile shows; its answer tells the list.
                                (busy (plist-get entry :list))
                                (t (drover-remote-items--install key name (plist-get reply :list)
                                                                 (drover-remote-items--offset peer)))))
                    (failure (cond (error error)
                                   ((eq list 'invalid) "it told a list of no known shape"))))
               ;; A read asked since is still awaited.
               (when (equal (plist-get (drover-remote-items--entry key) :asked) asked)
                 (drover-remote-items--note key :asked nil))
               (when failure
                 (drover-remote-items--note key :failure failure)
                 (drover-items--changed key)
                 (drover-remote-items--retry key))
               (when (and (not failure) (not wait) (plist-get list :more))
                 (drover-remote-items-read-key key nil t))
               (when callback
                 (funcall callback (if failure (list :failure failure) (list :list list)))))))
         (+ (float-time) drover-remote-request-timeout (if wait drover-remote-items-wait 0)))))))

(defun drover-remote-items-read (session &optional callback wait)
  "Ask the host of SESSION, another host's, for its list of items.
CALLBACK and WAIT are as for `drover-remote-items-read-key', which see."
  (drover-remote-items-read-key (drover-session-key session) callback wait))

(defun drover-remote-items-want (key)
  "Have the list of the session KEY, a key here, read unless it stands read.
For a view drawing it: whenever the view is drawn, the list is read
when it never was, is not being read, and no read of it failed.  A host
that cannot tell it now is asked once it can."
  (let ((entry (drover-remote-items--entry key)))
    (unless (or (plist-get entry :read)
                (drover-remote-items--asked-p entry)
                (plist-get entry :failure))
      (drover-remote-items-read-key key))))

(defun drover-remote-items-keep-fresh (key)
  "Read the list of the session KEY again when it was read long ago.
KEY is a key here; for the side list showing that list, every few
seconds (see `drover-items--keep-fresh').  Its host tells each change,
which reads it again at once; this reads it every
`drover-remote-items-poll-interval' seconds all the same, for a change
told that was lost, and for a host of an older drover, which tells
neither a heading changing state in Org nor a session coming to serve
one.  Not while a read or a change is awaited, nor a list never read:
`drover-remote-items-want' reads that one."
  (let* ((entry (drover-remote-items--entry key))
         (read (plist-get entry :read)))
    (when (and read
               (> (- (float-time) read) drover-remote-items-poll-interval)
               (not (drover-remote-items--asked-p entry))
               (zerop (drover-remote-items--pending entry))
               (null (drover-remote-items--refusal key)))
      (drover-remote-items-read-key key))))

(defun drover-remote-items--retry (key)
  "Read the list of the session KEY again later, its read having failed.
Only a list never read that a view shows, whose line tells the failure:
after each of `drover-remote-items-retry-delays', unless it was read or
asked for meanwhile.  Its host granting access again, its list changing
there and the user asking read it too."
  (let* ((entry (drover-remote-items--entry key))
         (tries (or (plist-get entry :tries) 0))
         (delay (nth tries drover-remote-items-retry-delays)))
    (when (and delay
               (not (plist-get entry :read))
               (fboundp 'drover-items-shows-p)
               (drover-items-shows-p key))
      (drover-remote-items--note key :tries (1+ tries))
      (run-at-time delay nil
                   (lambda ()
                     (drover-with-reporting "remote items"
                       ;; Unloaded meanwhile, it keeps no list.
                       (let ((entry (and (featurep 'drover-remote-items)
                                         (drover-remote-items--entry key))))
                         (when (and entry
                                    (plist-get entry :failure)
                                    (not (plist-get entry :read))
                                    (not (drover-remote-items--asked-p entry)))
                           (drover-remote-items-read-key key)))))))))

(defun drover-remote-items--answered (key name reply offset)
  "Take REPLY, the answer of the host NAME to a change of the list of KEY.
Its list is kept once no other change asked is awaited.  OFFSET is how
far NAME's clock is ahead.  Return the list kept; nil while another
change is awaited, and for an answer without a list, as one given again
after its stream ended."
  (when (zerop (drover-remote-items--pending (drover-remote-items--entry key)))
    (let ((list (and (consp (plist-get reply :list))
                     (drover-remote-items--install key name (plist-get reply :list) offset))))
      (and (not (eq list 'invalid)) list))))

(defun drover-remote-items--read-again (key)
  "Ask its host again for the list of the session KEY, a key here."
  (drover-remote-items-read-key key))

(defun drover-remote-items--refused (reply)
  "Return why the host answering REPLY refused, lines, or nil when it did not.
Its :refused tells each reason, a line each: a place it cannot use, an
item it does not keep."
  (let ((refused (plist-get reply :refused)))
    (and (vectorp refused)
         (or (seq-keep (lambda (line) (drover-remote--line line 600)) (seq-take refused 200))
             (list "refused")))))

(defun drover-remote-items-set-goes (session number goes)
  "Have the host of SESSION say the item NUMBER of its list goes to GOES.
GOES is one of `drover-items-destinations', the user's choice.  It
shows here at once, and the host is asked without being waited for:
what it keeps shows once it answered the last change asked; a refusal
is warned of, and the list read from there again."
  (drover-remote-items--load)
  (when-let* ((why (drover-remote-items-refusal session "change")))
    (user-error "%s" why))
  (let* ((key (drover-session-key session))
         (name (drover-session-host session))
         (peer (drover-remote--peer name))
         (entry (drover-remote-items--entry key))
         (title (drover-bound-line (format "%s" (drover-session-display-title session)) 60)))
    (when-let* ((item (drover-items--find (plist-get entry :list) number)))
      (plist-put item :goes goes))
    (drover-remote-items--note key :pending (1+ (drover-remote-items--pending entry)) :since (float-time))
    (drover-items--changed key)
    (drover-remote--request
     peer (list :op "items-goes" :key (drover-remote--wire-key session) :n number :goes (symbol-name goes))
     (lambda (reply error)
       (drover-with-reporting "remote items"
         (let ((pending (max 0 (1- (drover-remote-items--pending (drover-remote-items--entry key))))))
           (drover-remote-items--note key :pending pending)
           (when error
             (drover-warn "Item %d of %s goes where it went: %s" number title error))
           (unless (or (drover-remote-items--answered key name (and (not error) reply)
                                                      (drover-remote-items--offset peer))
                       (> pending 0))
             (drover-remote-items--read-again key))))))))

(defun drover-remote-items-apply (session places callback)
  "Have the host of SESSION apply where the items of its list go.
PLACES is an alist (NUMBER . PLACE) of the place of the heading of each
item that needs one, as `drover-handoff-read-place' returns it: its
Org ID travels, which that host finds the heading by among its own Org
files, and its name; a nil PLACE leaves the place to the session's
agent.  Nothing is waited for: CALLBACK gets (:count COUNT :waits
WAITS) once the host told its session of COUNT items, WAITS non-nil
when the prompt waits for a turn to end, or (:failure WHY), WHY naming
each place it cannot use."
  (drover-remote-items--load)
  (let* ((key (drover-session-key session))
         (name (drover-session-host session))
         (why (drover-remote-items-refusal session "apply")))
    (if why
        (funcall callback (list :failure why))
      (let ((peer (drover-remote--peer name)))
        (drover-remote--request
         peer (list :op "items-apply" :id (drover-remote--action-id peer)
                    :key (drover-remote--wire-key session)
                    :places (vconcat (mapcar (lambda (entry)
                                               (list :n (car entry)
                                                     :id (or (drover-remote--plain (plist-get (cdr entry) :id)) :false)
                                                     :name (or (drover-remote--plain (plist-get (cdr entry) :name))
                                                               :false)))
                                             places)))
         (lambda (reply error)
           (drover-with-reporting "remote items"
             (let ((refused (and (not error) (drover-remote-items--refused reply))))
               (cond
                (error (funcall callback (list :failure error)))
                (refused (funcall callback (list :failure (string-join refused "; "))))
                (t
                 (unless (drover-remote-items--answered key name reply (drover-remote-items--offset peer))
                   (drover-remote-items--read-again key))
                 (funcall callback (list :count (if (natnump (plist-get reply :sent)) (plist-get reply :sent) 0)
                                         :waits (eq (plist-get reply :waits) t))))))))
         (+ (float-time) drover-remote-items-timeout))))))

(defun drover-remote-items--wire-given (given)
  "Return GIVEN, the items an agent gives, as they travel to the list's host.
GIVEN is as `drover-items-check' takes it.  Each item carries :i, its
place in the call, the fields given, an empty text for one cleared and
true for a value that is neither a text nor a number, :unknown and
:malformed."
  (vconcat
   (mapcar (lambda (item)
             (let ((wire (list :i (plist-get item :index))))
               (dolist (key drover-items-fields)
                 (when (plist-member item key)
                   (let ((value (plist-get item key)))
                     (setq wire
                           (nconc wire
                                  (list key
                                        (cond ((stringp value)
                                               (string-limit (substring-no-properties value)
                                                             drover-remote-items-field-limit))
                                              ((integerp value) value)
                                              ((memq value '(nil :json-false :false)) "")
                                              (t t))))))))
               (when (plist-get item :malformed)
                 (setq wire (nconc wire (list :malformed t))))
               (when-let* ((unknown (plist-get item :unknown)))
                 (setq wire (nconc wire (list :unknown (vconcat (mapcar (lambda (name) (format "%s" name))
                                                                        (seq-take unknown 20)))))))
               wire))
           (seq-take given drover-items-limit))))

(defun drover-remote-items-give (session given review callback)
  "Have the host of SESSION keep GIVEN, the items an agent gives its list.
GIVEN is as `drover-items-check' takes it; that host checks it, where
the links and headings of its items are, and keeps it.  REVIEW non-nil
asks its user to review the list.  Nothing is waited for: CALLBACK gets
\(:list LIST), the list as kept, or (:failure WHY), with :problems, what
refuses each item, strings, when that host refused the items."
  (drover-remote-items--load)
  (let* ((key (drover-session-key session))
         (name (drover-session-host session))
         (why (drover-remote-items-refusal session "give")))
    (if why
        (funcall callback (list :failure why))
      (let ((peer (drover-remote--peer name)))
        (drover-remote--request
         peer (list :op "items-set" :id (drover-remote--action-id peer)
                    :key (drover-remote--wire-key session)
                    :items (drover-remote-items--wire-given given)
                    :review (if review t :false))
         (lambda (reply error)
           (drover-with-reporting "remote items"
             (let ((refused (and (not error) (drover-remote-items--refused reply))))
               (cond
                (error (funcall callback (list :failure error)))
                (refused (funcall callback (list :failure (string-join refused "; ") :problems refused)))
                (t
                 (let ((offset (drover-remote-items--offset peer)))
                   (if-let* ((list (drover-remote-items--answered key name reply offset)))
                       (funcall callback (list :list list))
                     ;; Kept there, its answer given again without the list: read.
                     (drover-remote-items-read
                      session (lambda (result) (funcall callback result))))))))))
         (+ (float-time) drover-remote-items-timeout))))))

(defun drover-remote-items--peer-keys (name)
  "Return the keys here of the lists of the sessions of the host NAME.
Those read, and those a view wanted while NAME could not tell them."
  (let ((backend (drover-remote--backend-name name))
        (keys nil))
    (maphash (lambda (key _entry)
               (when (eq (car key) backend)
                 (push key keys)))
             drover-remote-items--lists)
    keys))

(defun drover-remote-items--store-reviews (name value offset)
  "Keep VALUE, the reviews the host NAME told wait, its clock OFFSET ahead.
VALUE is a vector of [KEY SINCE]; the rows of the sessions whose review
began or ended are drawn again."
  (let ((old (gethash name drover-remote-items--reviews))
        (new (make-hash-table :test #'equal))
        (changed nil))
    (when (vectorp value)
      (seq-doseq (entry (seq-take value drover-remote-items-reviews-limit))
        (when-let* (((and (vectorp entry) (length= entry 2)))
                    (there (drover-remote--key (aref entry 0)))
                    (since (drover-remote--time (aref entry 1) offset)))
          (puthash there since new))))
    (maphash (lambda (there since)
               (unless (equal (and old (gethash there old)) since)
                 (push there changed)))
             new)
    (when old
      (maphash (lambda (there _since)
                 (unless (gethash there new)
                   (push there changed)))
               old))
    (puthash name new drover-remote-items--reviews)
    (drover-remote-items--tell-rows)
    (when changed
      (drover-views-changed (mapcar (lambda (there) (drover-remote-session-key name there)) changed)))))

;;;###autoload
(defun drover-remote-items-follow (peer)
  "Follow PEER's lists of items: the reviews waiting now, and each change.
For the remote layer, as PEER grants this host access on the connection
kept with it: as it connects, as it comes back, as its drover starts
anew, updated perhaps to one keeping lists.  The lists of its sessions
held here are read at once, those a view wanted while PEER could not
tell them among them, and those read before, which may have changed
meanwhile; none waits for its session to be listed here, PEER granting
access before its sessions arrive.  A request to follow that fails is
made again, after each of `drover-remote-items-retry-delays', while the
connection stays."
  (drover-remote-items--follow peer nil))

(defun drover-remote-items--follow (peer again)
  "Follow PEER's lists of items; AGAIN non-nil for a request made again.
See `drover-remote-items-follow'."
  (let* ((name (drover-remote--peer-name peer))
         (connection (drover-remote--peer-connection peer))
         (follow (gethash name drover-remote-items--follows)))
    (when (timerp (plist-get follow :timer))
      (cancel-timer (plist-get follow :timer)))
    (puthash name (and again (list :tries (plist-get follow :tries))) drover-remote-items--follows)
    (dolist (key (drover-remote-items--peer-keys name))
      ;; While a change asked here is awaited, its answer tells the list.
      (when (zerop (drover-remote-items--pending (drover-remote-items--entry key)))
        (drover-remote-items-read-key key)))
    (drover-remote--request
     peer (list :op "items" :follow t)
     (lambda (reply error)
       (drover-with-reporting "remote items"
         (if error
             (drover-remote-items--follow-again name connection)
           (remhash name drover-remote-items--follows)
           (drover-remote-items--store-reviews name (plist-get reply :reviews)
                                               (drover-remote-items--offset peer)))))
     (+ (float-time) drover-remote-request-timeout)
     ;; A stream that ended brings another grant, which follows anew.
     t)))

(defun drover-remote-items--follow-again (name connection)
  "Ask the peer NAME to be followed again later, a request to having failed.
After the next of `drover-remote-items-retry-delays', while CONNECTION,
the one the request went by, is still the one kept with it: a peer that
did not answer is told of no list changing, and tells no review."
  (let* ((tries (or (plist-get (gethash name drover-remote-items--follows) :tries) 0))
         (delay (nth tries drover-remote-items-retry-delays)))
    (when delay
      (puthash name
               (list :tries (1+ tries)
                     :timer (run-at-time
                             delay nil
                             (lambda ()
                               (drover-with-reporting "remote items"
                                 (when-let* ((peer (drover-remote--peer name))
                                             ((eq connection (drover-remote--peer-connection peer)))
                                             ((spyglass-connection-live-p connection)))
                                   (drover-remote-items--follow peer t))))))
               drover-remote-items--follows))))

;;;###autoload
(defun drover-remote-items-on-message (peer message)
  "Take MESSAGE, PEER's `items' message: a list of its sessions changed.
Its :k names the sessions showing it, its :a since when it waits for a
review, its :u when it changed, and its :d the digest of what PEER
tells of it now.  The rows of those sessions tell the review; a list
read here that is told otherwise since is read again: by its digest,
which changes with the status a heading gives an item and with the
sessions serving one, else, PEER an older drover or the list read from
one, by when it changed."
  (let* ((name (drover-remote--peer-name peer))
         (since (drover-remote--time (plist-get message :a) (drover-remote-items--offset peer)))
         (stamp (drover-remote--number (plist-get message :u)))
         (digest (drover-remote-items--told-digest (plist-get message :d)))
         (sessions (plist-get message :k)))
    (when (vectorp sessions)
      (seq-doseq (wire (seq-take sessions 8))
        (when-let* ((there (drover-remote--key wire)))
          (drover-remote-items--review name there since)
          (let* ((key (drover-remote-session-key name there))
                 (entry (drover-remote-items--entry key)))
            ;; While a change asked here is awaited, its answer tells the list.
            (when (and entry
                       (zerop (drover-remote-items--pending entry))
                       (let ((held (plist-get entry :list)))
                         (if (and digest (plist-get held :digest))
                             (not (equal digest (plist-get held :digest)))
                           (not (and stamp (equal stamp (plist-get held :stamp)))))))
              (drover-remote-items--read-again key))))))))

(defun drover-remote-items-unload-function ()
  "Stop telling peers of this host's lists, and rows of other hosts' reviews.
The lists stay with the hosts keeping them."
  (remove-hook 'drover-items-changed-hook #'drover-remote-items--list-changed)
  (remove-hook 'drover-changed-hook #'drover-remote-items--sessions-changed)
  (remove-hook 'drover-items-followed-functions #'drover-remote-items--followed-keys)
  (dolist (timer (list drover-remote-items--timer drover-remote-items--check-timer))
    (when (timerp timer)
      (cancel-timer timer)))
  (maphash (lambda (_name follow)
             (when (timerp (plist-get follow :timer))
               (cancel-timer (plist-get follow :timer))))
           drover-remote-items--follows)
  (clrhash drover-remote-items--follows)
  (setq drover-remote-items--timer nil
        drover-remote-items--check-timer nil
        drover-remote-items--checks nil
        drover-remote-items--changed nil)
  (when (eq (bound-and-true-p drover-list-review-function) #'drover-remote-items--row-review)
    (setq drover-list-review-function nil))
  nil)

(provide 'drover-remote-items)
;;; drover-remote-items.el ends here
