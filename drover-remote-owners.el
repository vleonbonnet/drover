;;; drover-remote-owners.el --- Who owns the work other hosts keep  -*- lexical-binding: t; -*-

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

;; One owner per item, across hosts (see `drover-owners').  An item is
;; kept by the host that runs the session whose list holds it, and may
;; have been taken by a session of any host; a task is served by the
;; sessions of every host.  So a call of an agent's tool is checked on
;; every host holding the work it would take over: the host whose agent
;; calls asks each peer telling the capability `owners' with the
;; request `owners', and the peer answers what it holds, as it answers
;; its own agents (`drover-owners-held').  The request reads, and takes
;; `read' access.  What a peer answers names sessions by their links,
;; with their hosts, so that each host reads them as it names hosts.
;; Each host tells its bots, and which of its own sessions run one, so
;; that a refusal names the bot of an owner of any host.  The check
;; needs neither: the sessions that count as one owner run on one host,
;; the caller's, whose own records tell their agents.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)
(require 'drover-links)
(require 'drover-remote)
(require 'drover-remote-schedule)
(require 'drover-remote-handoff)
(require 'drover-owners)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 40))
  (load "drover-core" nil t))

(defconst drover-remote-owners-timeout 30
  "Seconds a peer has to tell who owns the work it holds.
It may wait for its archived sessions, `drover-owners-fetch-wait'
seconds, and look for headings with ripgrep.")

(defconst drover-remote-owners-limit 50
  "Pieces of owned work a host tells at most; it tells how many more.")

(defconst drover-remote-owners-headings 20
  "Headings a request names at most.")

(defconst drover-remote-owners-bots 50
  "Bots a host tells at most, among the agents it runs.")

;;;; Sessions as they travel

(defun drover-remote-owners--link (session)
  "Return the link naming SESSION, named as owners are, with its host, or nil.
This host's own sessions name it, so that every host reads them alike."
  (when (and (plist-get session :engine) (plist-get session :id))
    (drover-links-link (list :engine (plist-get session :engine) :id (plist-get session :id)
                             :host (or (plist-get session :host) drover-host)))))

(defun drover-remote-owners--session (link title)
  "Return the session LINK names, with TITLE, named as owners are, or nil.
LINK is what a peer told, its host named; read with no `intern', as
`drover-remote-handoff--named' reads one: this host's own sessions have
no host."
  (drover-remote-handoff--named link (drover-remote--line title 300)))

(defun drover-remote-owners--bot (value)
  "Return VALUE, the name of a bot a peer told, a line, or nil for none."
  (when-let* ((name (drover-remote--line value 200))
              ((not (string-blank-p name))))
    name))

(defun drover-remote-owners--bots (value)
  "Return VALUE, the bots a peer told, as names, or nil for none.
`drover-remote-owners-bots' at most; what is no name is dropped."
  (and (vectorp value)
       (seq-uniq (seq-keep #'drover-remote-owners--bot
                           (seq-take (append value nil) drover-remote-owners-bots)))))

;;;; On the host keeping the work

(defun drover-remote-owners--subject (message)
  "Return the subject MESSAGE, a request `owners', names, or why not, a line.
:s, the link of a session, or :h, the IDs of headings; else, with :b
true, (:bots), the host's bots alone."
  (let ((link (plist-get message :s))
        (ids (plist-get message :h)))
    (cond
     ((stringp link)
      (if-let* ((session (drover-remote-owners--session link nil)))
          (list :session session)
        "no session of known shape"))
     ((and (vectorp ids) (<= 1 (length ids) drover-remote-owners-headings)
           (seq-every-p (lambda (id) (and (stringp id) (string-match-p drover-items--id-regexp id))) ids))
      (list :headings (seq-uniq (append ids nil))))
     ((and (null ids) (eq (plist-get message :b) t))
      (list :bots))
     (t "neither a session nor headings"))))

(defun drover-remote-owners--encode (entry)
  "Return ENTRY, owned work of `drover-owners-check', as it travels.
The bot of its owner is told for a session of this host alone, which
this host's list of bots tells of."
  (let* ((owner (plist-get entry :owner))
         (list (plist-get entry :list))
         (host (plist-get owner :host))
         (bot (and (or (null host) (drover-host-local-p host))
                   (drover-remote--plain (plist-get owner :bot)))))
    (list :k (symbol-name (plist-get entry :kind))
          :o (or (drover-remote-owners--link owner) :false)
          :ot (or (drover-remote--plain (plist-get owner :title)) :false)
          :oa (if (plist-get owner :archived) t :false)
          :og (if (plist-get owner :gone) t :false)
          :ob (or bot :false)
          :n (or (plist-get entry :number) :false)
          :ti (or (drover-remote--plain (plist-get entry :title)) :false)
          :st (symbol-name (plist-get entry :status))
          :l (or (and list (drover-remote-owners--link list)) :false)
          :lt (or (and list (drover-remote--plain (plist-get list :title))) :false)
          :h (or (plist-get entry :heading) :false))))

;;;###autoload
(defun drover-remote-owners-answer (peer message reply)
  "Answer PEER's request `owners', MESSAGE, through REPLY.
With what this host holds of the open work MESSAGE names, as it tells
its own agents (see `drover-owners-held'): {owned, the work, cut, how
many more it holds, b, the agents of this host that are bots}; asked
for its bots alone, at once, owning nothing.  Out of the stream's
filter, in no window, asking nothing."
  (let ((subject (drover-remote-owners--subject message))
        (name (drover-remote--peer-name peer))
        (bots (vconcat (seq-take (drover-owners-bots) drover-remote-owners-bots))))
    (cond
     ((stringp subject)
      (funcall reply nil subject))
     ((equal subject '(:bots))
      (drover-remote--event peer 'owners "told its %d bots" (length bots))
      (funcall reply (list :owned [] :cut 0 :b bots)))
     (t
      (run-at-time
       0 nil
       (lambda ()
         (drover-with-reporting "remote owners"
           (drover-quietly
             (drover-owners-held
              subject
              (lambda (entries)
                (drover-with-reporting "remote owners"
                  (if (stringp entries)
                      (funcall reply nil entries)
                    (when-let* ((peer (drover-remote--peer name)))
                      (drover-remote--event peer 'owners "told who owns %d pieces of work" (length entries)))
                    (funcall reply
                             (list :owned (vconcat (mapcar #'drover-remote-owners--encode
                                                           (seq-take entries drover-remote-owners-limit)))
                                   :cut (max 0 (- (length entries) drover-remote-owners-limit))
                                   :b bots))))))))))))))

;;;; On the host whose agent calls

(defun drover-remote-owners--message (subject)
  "Return the request `owners' asking who owns the work of SUBJECT.
A session that tells no conversation yet cannot be named for another
host: the request then names none, and its peers tell nothing."
  (pcase subject
    (`(:session ,session) (list :op "owners" :s (or (drover-remote-owners--link session) :false)))
    (`(:headings ,ids) (list :op "owners"
                             :h (vconcat (seq-take ids drover-remote-owners-headings))))))

(defun drover-remote-owners-bots (name callback)
  "Ask the peer NAME which of its agents are bots; call CALLBACK once.
For a call starting a session there running an agent: a session running
one of its host's bots counts as that bot (see `drover-owners').
CALLBACK gets (:bots NAMES), or (:failure WHY), a line: the peer is not
connected, does not answer within `drover-remote-owners-timeout'
seconds, or runs a drover that tells no bots.  Nothing is waited for."
  (let ((peer (drover-remote--peer name)))
    (cond
     ((null peer)
      (funcall callback (list :failure "it is not a peer of this host")))
     ((drover-remote--viewer-p peer)
      (funcall callback (list :failure "it owns no sessions")))
     ((not (eq (drover-remote--peer-state peer) 'open))
      (funcall callback (list :failure "it is not connected")))
     (t
      (drover-remote--request
       peer (list :op "owners" :b t)
       (lambda (reply error)
         (drover-with-reporting "remote owners"
           (funcall callback
                    (cond
                     (error (list :failure error))
                     ((vectorp (plist-get reply :b))
                      (list :bots (drover-remote-owners--bots (plist-get reply :b))))
                     (t (list :failure "it told no bots"))))))
       (+ (float-time) drover-remote-owners-timeout))))))

(defun drover-remote-owners--decode (data &optional host)
  "Return DATA, owned work a peer told, as `drover-owners-check' tells it, or nil.
What does not read is dropped; texts are bounded, and only the names of
statuses known are interned.  HOST is the peer that told it: the bot of
its owner is kept for a session of HOST alone, each host telling of its
own bots."
  (when (and (listp data) (keywordp (car-safe data)))
    (let* ((kind (pcase (plist-get data :k) ("item" 'item) ("task" 'task)))
           (owner (drover-remote-owners--session (plist-get data :o) (plist-get data :ot)))
           (owner (or owner (and (stringp (plist-get data :ot))
                                 (list :title (drover-remote--line (plist-get data :ot) 300)))))
           (status (seq-find (lambda (known) (equal (symbol-name known) (plist-get data :st)))
                             drover-items-statuses))
           (heading (let ((id (plist-get data :h)))
                      (and (stringp id) (string-match-p drover-items--id-regexp id) id)))
           (number (drover-remote--count (plist-get data :n)))
           (bot (drover-remote-owners--bot (plist-get data :ob))))
      (when (and kind owner status
                 (if (eq kind 'task) heading number))
        (when (eq (plist-get data :oa) t)
          (setq owner (append owner (list :archived t))))
        (when (eq (plist-get data :og) t)
          (setq owner (append owner (list :gone t))))
        (when (and bot host (plist-get owner :host) (string-equal-ignore-case (plist-get owner :host) host))
          (setq owner (append owner (list :bot bot))))
        (append (list :kind kind :owner owner :status status
                      :title (drover-remote--line (plist-get data :ti) 300)
                      :heading heading)
                (and (eq kind 'item)
                     (list :number number
                           :list (or (drover-remote-owners--session (plist-get data :l) (plist-get data :lt))
                                     (list :title (or (drover-remote--line (plist-get data :lt) 300)
                                                      "A session"))))))))))

(defun drover-remote-owners-gather (subject callback)
  "Ask every peer who owns the open work SUBJECT names, and call CALLBACK once.
SUBJECT is as `drover-owners-check' takes it.  CALLBACK gets a list of
plists, one by peer, of :host, its name, :label, and :owned, the work
it holds, as `drover-owners-check' tells it, with :bots, the agents of
the peer that are bots, names, or :failure, why it told nothing: a peer
not connected, or one not answering within
`drover-remote-owners-timeout' seconds.  A peer of an older drover
tells no bots.  A peer owning no sessions, as a phone, is not asked;
nor is any for a session that tells no conversation yet, which no link
names for another host.  Return a function stopping the asking."
  (let ((message (drover-remote-owners--message subject)))
    (if (eq (plist-get message :s) :false)
        (progn
          (funcall callback
                   (mapcar (lambda (peer)
                             (list :host (drover-remote--peer-name peer) :label (drover-remote--label peer)
                                   :failure "the session tells no conversation yet, which names it for another host"))
                           (seq-remove #'drover-remote--viewer-p (drover-remote--peers))))
          #'ignore)
      (drover-remote-schedule-gather
       message
       :told
       (lambda (name reply _offset)
         (let ((owned (plist-get reply :owned)))
           (if (vectorp owned)
               (list :owned (seq-keep (lambda (data) (drover-remote-owners--decode data name))
                                      (append owned nil))
                     :bots (drover-remote-owners--bots (plist-get reply :b)))
             "it told no owner")))
       (lambda (hosts)
         (funcall callback
                  (mapcar (lambda (host)
                            (if-let* ((told (plist-member host :told)))
                                (append (list :host (plist-get host :host) :label (plist-get host :label))
                                        (cadr told))
                              host))
                          hosts)))
       drover-remote-owners-timeout))))

(provide 'drover-remote-owners)
;;; drover-remote-owners.el ends here
