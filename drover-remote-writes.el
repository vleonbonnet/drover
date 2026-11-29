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
;; once its connection is kept (see `drover-remote--use'), or again
;; after a while when a request failed.  It tells that host too, in a
;; message `fanout-changed', as such a fan-out changes, for the
;; comparison shown there to ask for it anew.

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

(defconst drover-remote-writes-backoff '(5 15 30 60 120 300)
  "Seconds before a write a connected peer did not take goes again, by attempt.
The last repeats.")

(defvar drover-remote-writes--retries nil
  "The writes waiting to go again, an alist (PEER TIMER . FAILURES).")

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
answered, written or refused; a request failing leaves it and those
after, asked again after `drover-remote-writes-backoff' while NAME stays
connected, else once its connection is kept anew."
  (let ((peer (drover-remote--peer name))
        (entry (assoc name (drover-remote-writes--load))))
    (when (and peer (cdr entry) (not (member name drover-remote-writes--sending))
               (eq (drover-remote--peer-state peer) 'open))
      (drover-remote-writes--cancel-retry name)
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
           (if (or reply (and error (string-match-p "unknown request" error)))
               (progn
                 (setq drover-remote-writes--retries (assoc-delete-all name drover-remote-writes--retries))
                 (when-let* ((entry (assoc name (drover-remote-writes--load))))
                   (setcdr entry (delq write (cdr entry))))
                 (drover-remote-writes--save)
                 (drover-remote-writes-deliver name))
             (drover-remote-writes--retry name)))
         (+ (float-time) 60) t)))))

(defun drover-remote-writes--cancel-retry (name)
  "Cancel the timer delivering the writes of the peer NAME again.
Its failures are kept, for the next delay."
  (when-let* ((entry (assoc name drover-remote-writes--retries))
              ((timerp (cadr entry))))
    (cancel-timer (cadr entry))
    (setf (cadr entry) nil)))

(defun drover-remote-writes--retry (name)
  "Deliver the writes of the peer NAME again later, the more it failed the later.
After the next delay of `drover-remote-writes-backoff', while NAME is
connected; otherwise its connection kept anew delivers them."
  (let* ((entry (or (assoc name drover-remote-writes--retries)
                    (car (push (cons name (cons nil 0)) drover-remote-writes--retries))))
         (failures (cddr entry))
         (delay (nth (min failures (1- (length drover-remote-writes-backoff))) drover-remote-writes-backoff)))
    (drover-remote-writes--cancel-retry name)
    (setcdr (cdr entry) (1+ failures))
    (setf (cadr entry)
          (run-at-time delay nil
                       (lambda ()
                         (drover-with-reporting "remote writes"
                           (when-let* ((entry (assoc name drover-remote-writes--retries)))
                             (setf (cadr entry) nil))
                           (drover-remote-writes-deliver name)))))))

(defconst drover-remote-writes-changed-delay 1.0
  "Seconds the changes of a fan-out are gathered before its peer is told.")

(defvar drover-remote-writes--changed (make-hash-table :test #'equal)
  "The timers telling peers their fan-outs changed, by (PEER . TASK).")

(defun drover-remote-writes-changed (name task)
  "Tell the peer NAME, soon, that the fan-out this host runs of its TASK changed.
In one message `fanout-changed' for the changes of
`drover-remote-writes-changed-delay' seconds; nothing while NAME is not
connected, whose comparison asks anew as it comes back."
  (let ((key (cons name task)))
    (unless (gethash key drover-remote-writes--changed)
      (puthash key
               (run-at-time drover-remote-writes-changed-delay nil
                            (lambda ()
                              (drover-with-reporting "remote fan-out"
                                (remhash key drover-remote-writes--changed)
                                (when-let* ((peer (drover-remote--peer name))
                                            (connection (drover-remote--peer-connection peer))
                                            ((eq (drover-remote--peer-state peer) 'open)))
                                  (drover-remote--send connection (list :t "fanout-changed" :task task))))))
               drover-remote-writes--changed))))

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
