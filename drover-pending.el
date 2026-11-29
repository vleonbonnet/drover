;;; drover-pending.el --- Prompts sent to a session waiting on its user  -*- lexical-binding: t; -*-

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

;; A session waiting for its user to answer a permission request or a
;; question reads no prompt until the request is settled.  A prompt sent
;; to it then asks what to do, whatever its front end and its host:
;;
;;   send     dismiss the requests, the agents asking told why, then send
;;   queue    send it to wait, unread, until the requests are settled
;;   answer   answer the request now; the prompt stays
;;   cancel   keep the prompt
;;   discard  delete the prompt; it is in the kill ring
;;
;; Sending is offered for sessions whose backend dismisses requests (its
;; :dismiss).  `drover-pending-check' asks, as a backend's :check, and
;; returns the token its :send hands `drover-pending-deliver', which
;; dismisses first or queues as chosen; `drover-pending-waits' is the
;; matching :waits.  opencode.el asks the same of its own sessions, so the
;; OpenCode backend runs its check rather than this one.  A session of
;; another host is asked about here, and its owner dismisses or queues as
;; told (see `drover-remote').

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'drover-core)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 44))
  (load "drover-core" nil t))

(declare-function drover-schedule-session-target "drover-schedule" (session))
(declare-function drover-schedule-deliver "drover-schedule" (target prompt &rest properties))

(defconst drover-pending-choices
  '((?s dismiss "send" "Dismiss the requests and send now; the agents asking go on, told why")
    (?q queue "queue" "Send it to wait, unread, until the requests are settled")
    (?a answer "answer" "Answer the request now; the prompt stays")
    (?c cancel "cancel" "Keep the prompt")
    (?d discard "discard" "Delete the prompt; it goes to the kill ring"))
  "What may be done with a prompt for a session waiting on its user.
Each entry is (KEY CHOICE NAME HELP), CHOICE the symbol it returns.")

(defun drover-pending-p (session)
  "Return non-nil when a prompt sent to SESSION would wait on its user."
  (eq (drover-session-status session) 'waiting))

(defun drover-pending-describe (session)
  "Return the sentence telling that a prompt for SESSION waits on its requests."
  (let* ((requests (drover-session-requests session))
         (one (null (cdr requests)))
         (kind (plist-get (car requests) :kind))
         (summary (and one (drover-bound-line (format "%s" (or (plist-get (car requests) :summary) "")) 60))))
    (format-message "%s waits for your answer to %s%s; it reads the prompt only once %s answered or dismissed."
                    (drover-bound-line (format "%s" (drover-session-display-title session)) 40)
                    (cond ((not one) (format "%d requests" (length requests)))
                          ((eq kind 'permission) "a permission request")
                          (t "a question"))
                    (if (and summary (not (string-empty-p summary))) (format-message " (`%s')" summary) "")
                    (cond ((not one) "they are")
                          ((eq kind 'permission) "the request is")
                          (t "the question is")))))

(defun drover-pending-ask (session)
  "Ask what to do with a prompt for SESSION, which waits on its user.
Return `dismiss', `queue', `cancel' or `discard'.  Sending, which
dismisses the requests first, is offered only when SESSION's backend
dismisses them; answering opens the request (see `drover-respond') and
returns `cancel', the prompt kept."
  (let* ((choices (seq-remove (lambda (entry)
                                (and (eq (nth 1 entry) 'dismiss)
                                     (not (drover-supports-p session :dismiss))))
                              drover-pending-choices))
         (key (car (read-multiple-choice
                    (drover-pending-describe session)
                    (mapcar (lambda (entry) (list (nth 0 entry) (nth 2 entry) (nth 3 entry))) choices))))
         (choice (nth 1 (assq key choices))))
    (if (eq choice 'answer)
        (progn (drover-respond session) 'cancel)
      choice)))

(defun drover-pending-check (session _text _options)
  "Ask what to do with a prompt for SESSION while it waits on its user.
A backend's :check: nil when SESSION waits on nothing, `cancel' or
`discard' as chosen, else the token (:pending CHOICE), CHOICE `dismiss'
or `queue', for :send to hand `drover-pending-deliver' and :waits to
read (see `drover-pending-waits')."
  (when (drover-pending-p session)
    (pcase (drover-pending-ask session)
      ((and choice (or 'cancel 'discard)) choice)
      (choice (list :pending choice)))))

(defun drover-pending-choice (token)
  "Return what TOKEN, of `drover-pending-check', chose: `dismiss', `queue' or nil."
  (and (consp token) (plist-get token :pending)))

(defun drover-pending-waits (_session token)
  "Return non-nil when the prompt sent with TOKEN waits on a request.
TOKEN is what `drover-pending-check' returned.  A backend's :waits."
  (eq (drover-pending-choice token) 'queue))

(defun drover-dismiss-requests (session then else)
  "Dismiss the requests SESSION waits on, then call THEN, or ELSE with a line.
Through its backend's :dismiss, which tells the agents asking that the
user dismissed them."
  (if-let* ((why (drover-unsupported-message session :dismiss)))
      (funcall else why)
    (drover--call-confirming session :dismiss then else)))

(defun drover-pending-queue (session text)
  "Send TEXT to SESSION through the queue of prompts, once it can take it.
The queue (see `drover-schedule-deliver') submits it once SESSION's
front end takes a prompt without touching a draft, so once its requests
are settled; it saves the prompt meanwhile.  Return the prompt queued,
or nil when it could not be, which is told."
  (condition-case err
      (progn
        (require 'drover-schedule)
        (drover-schedule-deliver (drover-schedule-session-target session) text
                                 :hidden t :origin "queued behind its requests"))
    ((error user-error)
     (drover-warn "Could not queue the prompt for %s: %s; it is in the kill ring"
                  (drover-session-display-title session) (drover-error-message err))
     nil)))

(defun drover-pending-deliver (session text token send)
  "Submit TEXT to SESSION as TOKEN, of `drover-pending-check', chose.
SEND is a function of no argument submitting TEXT now, as the backend's
:send does.  With `dismiss', the requests SESSION waits on are dismissed
first; with `queue', TEXT goes through the queue of prompts instead (see
`drover-pending-queue'); otherwise SEND is called."
  (pcase (drover-pending-choice token)
    ('dismiss
     (drover-dismiss-requests
      session
      (lambda () (drover-with-reporting "send past requests" (funcall send)))
      (lambda (message)
        (drover-warn "Could not dismiss the requests of %s: %s; the prompt is in the kill ring"
                     (drover-session-display-title session) message))))
    ('queue (drover-pending-queue session text))
    (_ (funcall send))))

;;;###autoload
(defun drover-dismiss (sessions)
  "Dismiss the requests SESSIONS wait on, a session or a list of sessions.
Each agent asking is told that the user dismissed its permission request
or its question, and goes on.  Interactively, SESSIONS are the selected
sessions waiting on their user whose backend dismisses requests, or the
session at point (see `drover--selected-for'), after confirmation."
  (interactive (let ((sessions (drover--selected-for :dismiss #'drover-pending-p "waits on its user")))
                 (drover--confirm "Dismiss the requests of" sessions)
                 (list sessions)))
  (drover--act sessions :dismiss "Dismissed the requests of %s" :verb "Dismissing"))

(provide 'drover-pending)
;;; drover-pending.el ends here
