;;; drover-remote-budget.el --- The spend caps other hosts own  -*- lexical-binding: t; -*-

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

;; A host whose `drover-budget-sources' names a budget owns it (see
;; `drover-budget-mode'): it reads it, and it alone tells the user as
;; the budget passes a threshold.  This file has it tell its budgets to
;; the peers telling the capability `budgets', and those peers show
;; them.
;;
;; The owner answers the request `budgets' with what it owns (see
;; `drover-budget-wire'), and with :follow tells it again as it
;; changes, in messages `budgets'.  The viewer, while
;; `drover-budget-mode' is on, follows each peer owning sessions that
;; tells `budgets' and grants it access, once a connection, and keeps
;; what each told, in memory, its times moved to this host's clock; a
;; peer not connected keeps its budgets as last told, with when it was
;; last heard from.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)
(require 'drover-remote)
(require 'drover-budget)

(declare-function spyglass-connection-clock-offset "ext:spyglass-conn" (connection))
(declare-function spyglass-connection-live-p "ext:spyglass-conn" (connection))

(defconst drover-remote-budget-limit 16
  "Budgets at most a host takes of a peer.")

;;;; On the owner

(defvar drover-remote-budget--followers (make-hash-table :test #'eq :weakness 'key)
  "Connections whose peers follow this host's budgets.")

(defvar drover-remote-budget--timer nil
  "Timer telling the followers the budgets changed, coalescing the changes.")

(defun drover-remote-budget--on-budgets (connection message reply)
  "Tell CONNECTION's peer, through REPLY, the budgets this host owns.
With MESSAGE's :follow, the peer is told them again as they change, in
`budgets' messages."
  (when (eq (plist-get message :follow) t)
    (puthash connection t drover-remote-budget--followers)
    (add-hook 'drover-budget-changed-hook #'drover-remote-budget--changed))
  (funcall reply (list :budgets (drover-budget-wire))))

(defun drover-remote-budget--changed ()
  "Tell the peers following this host's budgets that they changed.
Half a second later, the changes meanwhile told at once.  For
`drover-budget-changed-hook'."
  (unless drover-remote-budget--timer
    (setq drover-remote-budget--timer
          (run-at-time 0.5 nil
                       (lambda ()
                         (drover-with-reporting "remote budgets"
                           (setq drover-remote-budget--timer nil)
                           (when (> (hash-table-count drover-remote-budget--followers) 0)
                             (let ((budgets (drover-budget-wire)))
                               (dolist (connection (hash-table-keys drover-remote-budget--followers))
                                 (if (spyglass-connection-live-p connection)
                                     (drover-remote--send connection (list :t "budgets" :budgets budgets))
                                   (remhash connection drover-remote-budget--followers)))))))))))

;;;###autoload
(defun drover-remote-budget-answer (connection message reply)
  "Answer a peer's request MESSAGE about this host's budgets, through REPLY.
CONNECTION is the one MESSAGE came by."
  (pcase (plist-get message :op)
    ("budgets" (drover-remote-budget--on-budgets connection message reply))
    (_ (funcall reply nil "unknown request"))))

;;;; On the viewer

(defvar drover-remote-budget--followed (make-hash-table :test #'equal)
  "The connection each peer's budgets are followed on, by the peer's name.")

(defun drover-remote-budget--name (value)
  "Return VALUE, a budget's name received, or nil when it is none."
  (and (stringp value) (string-match-p "\\`[A-Za-z0-9_.-]\\{1,40\\}\\'" value) value))

(defun drover-remote-budget--time (value offset)
  "Return VALUE, a time of a peer's clock received, on this host's, or nil.
OFFSET is how far the peer's clock is ahead."
  (when-let* ((time (drover-remote--number value)))
    (- time offset)))

(defun drover-remote-budget--decode (host data offset)
  "Return DATA, a budget HOST told, as (SOURCE . ENTRY), or nil.
Its times are moved back by OFFSET, how far HOST's clock is ahead.  A
budget of no known shape is left out."
  (when-let* (((plistp data))
              (name (drover-remote-budget--name (plist-get data :n)))
              (spend (drover-remote--number (plist-get data :sp)))
              (read (drover-remote-budget--time (plist-get data :rd) offset)))
    (let ((max (drover-remote--number (plist-get data :mx)))
          (told (plist-get data :th)))
      (cons (list :name name :host host
                  :label (or (drover-remote--line (plist-get data :l) 120) name))
            (list :spend spend
                  :max (and max (> max 0) max)
                  :reset (drover-remote-budget--time (plist-get data :rs) offset)
                  :read read
                  :told (and (vectorp told)
                             (sort (seq-filter #'drover-remote--number (seq-take told 8)) #'<))
                  :period (drover-remote-budget--time (plist-get data :pe) offset)
                  :failure (drover-remote--line (plist-get data :f) 200))))))

(defun drover-remote-budget--offset (peer)
  "Return how far PEER's clock is ahead of this host's, in seconds."
  (or (when-let* ((connection (drover-remote--peer-connection peer)))
        (spyglass-connection-clock-offset connection))
      0))

(defun drover-remote-budget--store (peer budgets)
  "Keep BUDGETS, what PEER told of the budgets it owns, and show them."
  (when (vectorp budgets)
    (let ((name (drover-remote--peer-name peer))
          (offset (drover-remote-budget--offset peer)))
      (drover-budget-peer-told
       name (seq-keep (lambda (data) (drover-remote-budget--decode name data offset))
                      (seq-take budgets drover-remote-budget-limit))))))

;;;###autoload
(defun drover-remote-budget-follow (peer)
  "Follow PEER's budgets, as it tells them now and as they change.
Once a connection, only while `drover-budget-mode' is on, and PEER
tells `budgets'."
  (let ((name (drover-remote--peer-name peer))
        (connection (drover-remote--peer-connection peer)))
    (when (and connection
               (bound-and-true-p drover-budget-mode)
               (member "budgets" (drover-remote--peer-caps peer))
               (not (eq (gethash name drover-remote-budget--followed) connection)))
      (puthash name connection drover-remote-budget--followed)
      (drover-remote--request
       peer (list :op "budgets" :follow t)
       (lambda (reply error)
         (drover-with-reporting "remote budgets"
           (if error
               (remhash name drover-remote-budget--followed)
             (drover-remote-budget--store peer (plist-get reply :budgets)))))))))

;;;###autoload
(defun drover-remote-budget-follow-all ()
  "Follow the budgets of every connected peer owning sessions that grants access."
  (dolist (peer (drover-remote--peers))
    (when (and (eq (drover-remote--peer-state peer) 'open)
               (not (drover-remote--viewer-p peer))
               (not (eq (drover-remote--peer-granted peer) 'none)))
      (drover-remote-budget-follow peer))))

;;;###autoload
(defun drover-remote-budget-on-message (peer message)
  "Take MESSAGE, PEER's `budgets' message: the budgets it owns as they are now."
  (drover-remote-budget--store peer (plist-get message :budgets)))

(defun drover-remote-budget--state-changed (peer state)
  "Note whether PEER, now in STATE, is connected, for its budgets shown.
For `drover-remote-state-functions'."
  (drover-budget-peer-heard (drover-remote--peer-name peer)
                            (unless (eq state 'open)
                              (or (drover-remote--peer-heard peer) (float-time)))))

(add-hook 'drover-remote-state-functions #'drover-remote-budget--state-changed)

(defun drover-remote-budget-unload-function ()
  "Stop telling peers of this host's budgets, and showing theirs."
  (remove-hook 'drover-budget-changed-hook #'drover-remote-budget--changed)
  (remove-hook 'drover-remote-state-functions #'drover-remote-budget--state-changed)
  (when (timerp drover-remote-budget--timer)
    (cancel-timer drover-remote-budget--timer))
  (setq drover-remote-budget--timer nil)
  nil)

(provide 'drover-remote-budget)
;;; drover-remote-budget.el ends here
