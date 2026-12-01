;;; drover-remote-handoff.el --- Pieces handed over between hosts  -*- lexical-binding: t; -*-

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

;; The user writes a prompt on one host that quotes a session another
;; host runs, and says that session is to know its piece was handed
;; over (see `drover-handoff').  The list of the session's items and the
;; notices it is given are its host's to keep: this file has the host
;; where the user writes ask the owner, and the owner do what it does
;; for its own user (`drover-handoff-note').
;;
;; The owner answers one request of its peers telling the capability
;; `handoff': `handoff', naming one of its sessions, the piece quoted
;; from it, and the session that took the piece, by its link.  It finds
;; the piece's item with its own cheap model, notes the session on it,
;; and gives its session the notice, which starts no turn.  The request
;; takes `act' access, as a prompt sent does, and is performed once, in
;; no window, asking nothing.
;;
;; The same capability tells three more things the owner reads: an
;; action `send' asking that the lines /handoff of its prompt be
;; replaced there (:handoff), as a phone asks, which holds no
;; instruction; the session an item is given with (`items-set'); and
;; the status of a session's turn, when its status shows another
;; (:turn of a record).  A host telling `handoff-lines' replaces
;; those lines for two requests more, when asked alike: `new', before
;; the session it starts takes its prompt, and `schedule', as the prompt
;; it keeps goes (see :handoff-lines of a prompt of `drover-schedule').

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)
(require 'drover-links)
(require 'drover-remote)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 40))
  (load "drover-core" nil t))

(declare-function drover-remote-items--once "drover-remote-items" (state id reply perform))
(declare-function drover-remote-items--later "drover-remote-items" (finish function &rest arguments))
(declare-function drover-remote-items--session "drover-remote-items" (message))
(declare-function drover-handoff-note "drover-handoff" (session piece named callback))
(declare-function drover-handoff-expand "drover-handoff" (text))

(defconst drover-remote-handoff-timeout 120
  "Seconds a host may take to note a piece handed over.
Its cheap model finds the piece's item.")

(defconst drover-remote-handoff-piece-limit 20000
  "Characters at most of a piece handed over that travels to its session's host.")

;;;; On the owner

(defun drover-remote-handoff--named (to title)
  "Return the session the link TO names, as an item keeps one, or nil.
TO is what a peer told: agent-session:ENGINE/ID, or
agent-session://HOST/ENGINE/ID naming the session's host, the peer's
own included.  TITLE is the session's.  Its engine is one this host knows
by name: nothing is interned.  HOST naming this host is left out; one
naming a peer of this host is that peer's name here."
  (when (and (stringp to) (length< to 1024)
             (string-match "\\`agent-session:\\(?://\\([^/]+\\)/\\)?\\([^/]+\\)/\\(.+\\)\\'" to))
    (let* ((host (match-string 1 to))
           (engine (intern-soft (match-string 2 to)))
           (id (match-string 3 to))
           (other (and host (not (drover-host-local-p host)) (drover-remote--find-peer host))))
      (when (and engine
                 (or (null host) (string-match-p drover-remote--name-regexp host)))
        (list :engine engine :id id
              :host (cond ((or (null host) (drover-host-local-p host)) nil)
                          (other (drover-remote--peer-name other))
                          (t host))
              :title title)))))

(defun drover-remote-handoff--note (peer message finish)
  "Note for PEER that a piece of one of this host's sessions was handed over.
MESSAGE's :key names the session, its :piece the text quoted from it,
its :to the session that took it, by its link, and :title that
session's title.  The piece is noted in the session's list and the
session given its notice, as for this host's own user (see
`drover-handoff-note').  FINISH is the function of
`drover-remote-items--once': it gets :n, the number of the piece's item,
:ti, its title, and :added, true for a new item; or a failure."
  (let* ((record (drover-remote-items--session message))
         (piece (plist-get message :piece))
         (piece (and (stringp piece) (not (string-blank-p piece))
                     (string-limit piece drover-remote-handoff-piece-limit)))
         (named (drover-remote-handoff--named (plist-get message :to)
                                              (drover-remote--line (plist-get message :title) 300))))
    (cond
     ((not record) (funcall finish (list :failure "no such session here")))
     ((not piece) (funcall finish (list :failure "no piece")))
     ((not named) (funcall finish (list :failure "the session that took the piece is named by no link")))
     (t
      (require 'drover-handoff)
      (drover-quietly
        (drover-handoff-note
         record piece named
         (lambda (kept)
           (drover-with-reporting "remote hand-off"
             (if-let* ((why (plist-get kept :failure)))
                 (funcall finish (list :failure why))
               (drover-remote--event peer 'items "handed a piece of %s over: item %d"
                                     (drover-bound-line (format "%s" (drover-session-display-title record)) 80)
                                     (plist-get kept :number))
               (funcall finish (list :n (plist-get kept :number)
                                     :ti (or (drover-remote--plain (plist-get kept :title)) "")
                                     :added (if (plist-get kept :added) t :false))))))))))))

;;;###autoload
(defun drover-remote-handoff-answer (state peer message reply)
  "Answer PEER's request `handoff', MESSAGE, through REPLY.
STATE is the remote layer's.  It takes `act' access, as a prompt sent
does, and the same identifier notes once."
  (let ((access (drover-remote--access peer)))
    (if (not (drover-remote--allows-p access "send"))
        (funcall reply nil (drover-remote--refuse-action
                            peer "note a piece handed over"
                            (format "%s has %s access" (drover-remote--label peer) access)))
      (require 'drover-remote-items)
      (drover-remote-items--once
       state (plist-get message :id) reply
       (lambda (finish)
         (drover-remote-items--later finish #'drover-remote-handoff--note peer message))))))

(defun drover-remote-handoff-expand (text)
  "Return TEXT, a prompt a peer sends, its lines /handoff replaced here.
As `drover-handoff-expand' replaces them, with this host's instruction:
for a peer holding none, as a phone."
  (require 'drover-handoff)
  (car (drover-handoff-expand text)))

;;;; On the host where the user writes

(defun drover-remote-handoff-refusal (session)
  "Return why the host of SESSION notes no piece handed over, a line, or nil.
Its host is not a peer, runs a drover that notes none for others, named
so, is not connected, or grants no access to act."
  (let* ((name (drover-session-host session))
         (peer (drover-remote--peer name))
         (label (if peer (drover-remote--label peer) (drover-host-label name))))
    (cond
     ((not peer) (format "%s is not a peer of this host" label))
     ((not (drover-remote--capable-p peer "handoff"))
      (format "%s runs an older drover, which notes no piece handed over for other hosts: update it there" label))
     ((not (eq (drover-remote--peer-state peer) 'open)) (format "%s is not connected" label))
     ((not (drover-remote--allows-p (or (drover-remote--peer-granted peer) 'read) "send"))
      (format "%s grants this host %s access" label (or (drover-remote--peer-granted peer) "read"))))))

(defun drover-remote-handoff-over (session piece named callback)
  "Have the host of SESSION note that PIECE, quoted from it, was handed over.
NAMED is the session that took the piece, as an item keeps one: its
link travels, naming its host, this one for a session of this host.
SESSION's host notes the piece in the list it keeps, and gives SESSION
its notice (see `drover-handoff-note').  Nothing is waited for: CALLBACK
gets what was kept, a plist of :number, :title and :added, or (:failure
WHY)."
  (let* ((name (drover-session-host session))
         (why (drover-remote-handoff-refusal session))
         (engine (plist-get named :engine))
         (id (plist-get named :id)))
    (cond
     (why (funcall callback (list :failure why)))
     ((not (and engine id))
      (funcall callback (list :failure "the session that took it tells no conversation yet, which names it for another host")))
     (t
      (let ((peer (drover-remote--peer name)))
        (drover-remote--request
         peer (list :op "handoff" :id (drover-remote--action-id peer)
                    :key (drover-remote--wire-key session)
                    :piece (string-limit (substring-no-properties piece) drover-remote-handoff-piece-limit)
                    :to (drover-links-link (list :engine engine :id id
                                                 :host (or (plist-get named :host) drover-host)))
                    :title (or (drover-remote--plain (plist-get named :title)) :false))
         (lambda (reply error)
           (drover-with-reporting "remote hand-off"
             (funcall callback
                      (cond
                       (error (list :failure error))
                       ((not (natnump (plist-get reply :n)))
                        (list :failure (format "%s told no item" (drover-remote--label peer))))
                       (t (list :number (plist-get reply :n)
                                :title (or (drover-remote--line (plist-get reply :ti) 200) "")
                                :added (eq (plist-get reply :added) t)))))))
         (+ (float-time) drover-remote-handoff-timeout)))))))

(provide 'drover-remote-handoff)
;;; drover-remote-handoff.el ends here
