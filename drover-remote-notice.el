;;; drover-remote-notice.el --- Notices to other hosts' sessions  -*- lexical-binding: t; -*-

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

;; A notice (see `drover-notice') is kept, and given to its session, by
;; the host that runs the session.  This file has a host ask the owner
;; of a session to give it one, and the owner do what it does for a
;; notice of its own.
;;
;; The owner answers one request of its peers, telling the capability
;; `notice': `notice', naming one of its sessions and the text.  It takes
;; `act' access, as a prompt sent does, though it starts no turn, and is
;; performed once.  `drover-notice-give' of the core calls it for a
;; session of another host.

;;; Code:

(require 'subr-x)
(require 'drover-core)
(require 'drover-remote)
(require 'drover-remote-handoff)

(declare-function drover-remote-items--once "drover-remote-items" (state id reply perform))
(declare-function drover-remote-items--later "drover-remote-items" (finish function &rest arguments))
(declare-function drover-remote-items--session "drover-remote-items" (message))

;;;; On the owner

(defun drover-remote-notice--take (peer message finish)
  "Give the session MESSAGE names the notice PEER tells it.
MESSAGE's :key names a session of this host, :text the notice, bounded
as any (see `drover-notice').  FINISH is the function of
`drover-remote-items--once': it gets :kept, true, or a failure."
  (let ((record (drover-remote-items--session message))
        (text (plist-get message :text)))
    (cond
     ((not record) (funcall finish (list :failure "no such session here")))
     ((not (and (stringp text) (not (string-blank-p text))))
      (funcall finish (list :failure "an empty notice tells nothing")))
     (t
      (drover-notice record text)
      (drover-remote--event peer 'notice "gave %s a notice"
                            (drover-bound-line (format "%s" (drover-session-display-title record)) 80))
      (funcall finish (list :kept t))))))

;;;###autoload
(defun drover-remote-notice-answer (state peer message reply)
  "Answer PEER's request `notice', MESSAGE, through REPLY.
STATE is the remote layer's.  It takes `act' access, and the same
identifier gives one notice."
  (let ((access (drover-remote--access peer)))
    (if (not (drover-remote--allows-p access "send"))
        (funcall reply nil (drover-remote--refuse-action
                            peer "give a session a notice"
                            (format "%s has %s access" (drover-remote--label peer) access)))
      (require 'drover-remote-items)
      (drover-remote-items--once
       state (plist-get message :id) reply
       (lambda (finish)
         (drover-remote-items--later finish #'drover-remote-notice--take peer message))))))

;;;; On the host that tells

(defun drover-remote-notice-give (session text callback)
  "Have the host of SESSION give it the notice TEXT.
Nothing is waited for: CALLBACK is called once, with nil when that host
keeps the notice, else with why it does not, a line."
  (if-let* ((why (drover-remote-handoff-refusal session)))
      (funcall callback why)
    (let ((peer (drover-remote--peer (drover-session-host session))))
      (drover-remote--request
       peer (list :op "notice" :id (drover-remote--action-id peer)
                  :key (drover-remote--wire-key session)
                  :text (or (drover-bound-text (string-trim (substring-no-properties text))
                                               drover-notice-lines drover-notice-limit)
                            ""))
       (lambda (reply error)
         (drover-with-reporting "remote notice"
           (funcall callback
                    (cond (error error)
                          ((not (eq (plist-get reply :kept) t))
                           (format "%s did not say it kept the notice" (drover-remote--label peer)))))))))))

(provide 'drover-remote-notice)
;;; drover-remote-notice.el ends here
