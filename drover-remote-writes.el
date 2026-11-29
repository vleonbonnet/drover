;;; drover-remote-writes.el --- What other hosts write on this host's headings  -*- lexical-binding: t; -*-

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

;; A host fanning out a task of another one, its owner for that task,
;; tells where each attempt works, and its notes, in requests
;; `task-write', which the other host writes on the task's heading (see
;; `drover-task-remote-write').  Those it cannot deliver, that host not
;; connected, wait in `drover-state-directory', saved, and go in order
;; once its connection is kept (see `drover-remote--use').

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)
(require 'drover-remote)

(declare-function drover-task-remote-write "drover-task" (peer message))

(defconst drover-remote-writes-limit 200
  "Writes on its headings kept for a peer not connected, at most: the oldest go.")

(defconst drover-remote-writes--version 1
  "Version of the format of the file of writes not delivered.")

(defvar drover-remote-writes--writes 'unread
  "The writes on peers' headings not delivered yet, or `unread'.
An alist (PEER . WRITES), WRITES oldest first, each a plist of :task,
:props, (NAME . VALUE) each, and :note.")

(defvar drover-remote-writes--sending nil
  "The peers a write is being delivered to now.")

(defun drover-remote-writes-file ()
  "Return the file keeping the writes on peers' headings not delivered yet."
  (expand-file-name "remote-task-writes.eld" drover-state-directory))

(defun drover-remote-writes--write-p (write)
  "Return non-nil when WRITE is a write on a heading, as the file keeps them."
  (and (plistp write) (stringp (plist-get write :task))
       (proper-list-p (plist-get write :props))
       (seq-every-p (lambda (property) (and (consp property) (stringp (car property))
                                            (or (null (cdr property)) (stringp (cdr property)))))
                    (plist-get write :props))
       (or (null (plist-get write :note)) (stringp (plist-get write :note)))))

(defun drover-remote-writes--load ()
  "Return the writes not delivered yet, read from their file the first time."
  (when (eq drover-remote-writes--writes 'unread)
    (setq drover-remote-writes--writes
          (condition-case err
              (seq-filter (lambda (entry)
                            (and (consp entry) (stringp (car entry)) (proper-list-p (cdr entry))
                                 (seq-every-p #'drover-remote-writes--write-p (cdr entry))))
                          (drover-read-data (drover-remote-writes-file) drover-remote-writes--version :writes))
            (error (drover-warn "The writes on peers' headings were not read: %s" (drover-error-message err))
                   nil))))
  drover-remote-writes--writes)

(defun drover-remote-writes--save ()
  "Write the writes not delivered yet to their file."
  (condition-case err
      (drover-write-data (drover-remote-writes-file) "Writes on peers' headings not delivered yet"
                         drover-remote-writes--version :writes (drover-remote-writes--load))
    (error (drover-warn "The writes on peers' headings were not saved: %s" (drover-error-message err)))))

(defun drover-remote-writes-tell (name task properties note)
  "Have the peer NAME write PROPERTIES and NOTE on the heading of its TASK.
PROPERTIES, (NAME . VALUE) each, VALUE nil removing it, and NOTE, a
LOGBOOK note or nil, as `drover-task-org-write' takes them: where the
attempts of a fan-out this host runs for NAME work.  Kept, saved, until
NAME took it, in order with the others (see
`drover-remote-writes-deliver').  Return non-nil."
  (let* ((writes (drover-remote-writes--load))
         (entry (or (assoc name writes)
                    (car (push (list name) drover-remote-writes--writes))))
         (queue (append (cdr entry) (list (list :task task :props properties :note note)))))
    (when (length> queue drover-remote-writes-limit)
      (drover-warn "%s has not taken %d writes on its headings: the oldest go"
                   (drover-host-label name) (length queue))
      (setq queue (last queue drover-remote-writes-limit)))
    (setcdr entry queue)
    (drover-remote-writes--save)
    (drover-remote-writes-deliver name)
    t))

(defun drover-remote-writes-deliver (name)
  "Deliver to the peer NAME the writes on its headings it has not taken, in order.
One at a time, as a request `task-write', each dropped once NAME
answered, written or refused; a request failing, NAME gone, leaves it
and those after for when its connection is kept anew."
  (let ((peer (drover-remote--peer name))
        (entry (assoc name (drover-remote-writes--load))))
    (when (and peer (cdr entry) (not (member name drover-remote-writes--sending))
               (eq (drover-remote--peer-state peer) 'open))
      (push name drover-remote-writes--sending)
      (let ((write (cadr entry)))
        (drover-remote--request
         peer (list :op "task-write" :task (plist-get write :task)
                    :props (vconcat (mapcar (lambda (property) (vector (car property) (or (cdr property) :false)))
                                            (plist-get write :props)))
                    :note (or (plist-get write :note) :false))
         (lambda (reply error)
           (setq drover-remote-writes--sending (delete name drover-remote-writes--sending))
           (when-let* ((peer (drover-remote--peer name)))
             (when (and error (string-match-p "unknown request" error))
               (drover-remote--event peer 'error "its drover takes no write on its headings: dropped"))
             (when (plist-get reply :refused)
               (drover-remote--event peer 'error "refused a write on its heading: %s"
                                     (drover-bound-line (format "%s" (plist-get reply :refused))))))
           (when (or reply (and error (string-match-p "unknown request" error)))
             (when-let* ((entry (assoc name (drover-remote-writes--load))))
               (setcdr entry (delq write (cdr entry))))
             (drover-remote-writes--save)
             (drover-remote-writes-deliver name)))
         (+ (float-time) 60) t)))))

(defun drover-remote-writes-on-write (name message reply)
  "Write on its heading what the peer NAME tells of its attempts in MESSAGE.
Through REPLY: (:ok t) once written, (:refused WHY) when it may not."
  (if (not (locate-library "drover-task"))
      (funcall reply (list :refused "this host has no tasks"))
    (require 'drover-task)
    (let ((why (drover-task-remote-write name message)))
      (funcall reply (if why (list :refused why) (list :ok t))))))

(provide 'drover-remote-writes)
;;; drover-remote-writes.el ends here
