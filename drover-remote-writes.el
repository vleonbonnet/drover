;;; drover-remote-writes.el --- Writes on the headings of tasks, wherever they are held  -*- lexical-binding: t; -*-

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
;; tells where each attempt works, and its notes, on the task's
;; heading, wherever that heading is: this host writes them itself when
;; it holds the heading (see `drover-task-write'); otherwise a peer
;; holding it writes them, as requests `task-write' tell (see
;; `drover-task-remote-write').  The holder is found as the writes go:
;; the peer the fan-out runs for, when its drover says it holds the
;; heading (capability "headings", request `heading'), or, an older
;; drover of a desktop, as it always was; else any connected peer
;; telling "headings" that holds it, such as the Emacs of a phone.  The
;; phone's app, telling no "headings", is never chosen.  The writes no
;; holder took wait in `drover-state-directory', saved, by task, and go
;; in order as a peer connects (see `drover-remote--use'), or again
;; after a while when a request failed.  It tells the peer the fan-out
;; runs for too, in a message `fanout-changed', as such a fan-out
;; changes, for the comparison shown there to ask for it anew.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)
(require 'drover-remote)

(declare-function drover-task-write "drover-task" (id properties &optional note marker))
(declare-function drover-task-remote-write "drover-task" (peer access message))
(declare-function drover-task-remote-held-p "drover-task" (message))

(defconst drover-remote-writes-limit 200
  "Writes on the heading of a task kept while no holder takes them, at most.
The oldest go.")

(defconst drover-remote-writes--version 2
  "Version of the format of the file of writes not delivered.
Version 1 kept them by peer, the peer the fan-out ran for.")

(defvar drover-remote-writes--writes 'unread
  "The writes on tasks' headings not delivered yet, or `unread'.
An alist (TASK . WRITES), WRITES oldest first, each a plist of :for,
the peer the fan-out runs for, :props, (NAME . VALUE) each, and :note.")

(defvar drover-remote-writes--sending nil
  "The tasks whose writes are being delivered now.")

(defconst drover-remote-writes-backoff '(5 15 30 60 120 300)
  "Seconds before the writes of a task go again, by attempt, once a request failed.
The last repeats.")

(defvar drover-remote-writes--retries nil
  "The tasks whose writes wait to go again, an alist (TASK TIMER . FAILURES).")

(defun drover-remote-writes-file ()
  "Return the file keeping the writes on tasks' headings not delivered yet."
  (expand-file-name "remote-task-writes.eld" drover-state-directory))

(defun drover-remote-writes--write-p (write)
  "Return non-nil when WRITE is a write on a heading, as the file keeps them."
  (and (plistp write) (stringp (plist-get write :for))
       (proper-list-p (plist-get write :props))
       (seq-every-p (lambda (property) (and (consp property) (stringp (car property))
                                            (or (null (cdr property)) (stringp (cdr property)))))
                    (plist-get write :props))
       (or (null (plist-get write :note)) (stringp (plist-get write :note)))))

(defun drover-remote-writes--by-task (entries)
  "Return ENTRIES, writes as version 1 of their file kept them, by task.
Each entry was (PEER . WRITES), PEER the one the fan-out ran for, each
write naming its :task."
  (let ((tasks nil))
    (pcase-dolist (`(,peer . ,writes) (seq-filter #'consp entries))
      (dolist (write (and (stringp peer) (proper-list-p writes) writes))
        (when-let* (((plistp write))
                    (task (plist-get write :task))
                    ((stringp task)))
          (let ((entry (or (assoc task tasks) (car (push (list task) tasks)))))
            (setcdr entry (append (cdr entry) (list (list :for peer :props (plist-get write :props)
                                                          :note (plist-get write :note)))))))))
    (nreverse tasks)))

(defun drover-remote-writes--read ()
  "Return the writes their file keeps, those of version 1 kept by task."
  (let ((file (drover-remote-writes-file)))
    (condition-case nil
        (drover-read-data file drover-remote-writes--version :writes)
      (error (drover-remote-writes--by-task (drover-read-data file 1 :writes))))))

(defun drover-remote-writes--load ()
  "Return the writes not delivered yet, read from their file the first time."
  (when (eq drover-remote-writes--writes 'unread)
    (setq drover-remote-writes--writes
          (condition-case err
              (seq-filter (lambda (entry)
                            (and (consp entry) (stringp (car entry)) (proper-list-p (cdr entry))
                                 (seq-every-p #'drover-remote-writes--write-p (cdr entry))))
                          (drover-remote-writes--read))
            (error (drover-warn "The writes on tasks' headings were not read: %s" (drover-error-message err))
                   nil))))
  drover-remote-writes--writes)

(defun drover-remote-writes--save ()
  "Write the writes not delivered yet to their file."
  (condition-case err
      (drover-write-data (drover-remote-writes-file) "Writes on tasks' headings not delivered yet"
                         drover-remote-writes--version :writes (drover-remote-writes--load))
    (error (drover-warn "The writes on tasks' headings were not saved: %s" (drover-error-message err)))))

(defun drover-remote-writes--next (task)
  "Return the oldest write of TASK not delivered yet, or nil."
  (cadr (assoc task (drover-remote-writes--load))))

(defun drover-remote-writes--drop (task write)
  "Forget WRITE of TASK, delivered or refused, and save what is left."
  (when-let* ((entry (assoc task (drover-remote-writes--load))))
    (setcdr entry (delq write (cdr entry)))
    (unless (cdr entry)
      (setq drover-remote-writes--writes (delq entry drover-remote-writes--writes))))
  (drover-remote-writes--save))

(defun drover-remote-writes-tell (task for properties note)
  "Have PROPERTIES and NOTE written on the heading of TASK, wherever it is held.
FOR is the peer the fan-out runs for, which asked it.  PROPERTIES,
\(NAME . VALUE) each, VALUE nil removing it, and NOTE, a LOGBOOK note or
nil, as `drover-task-org-write' takes them: where the attempts of a
fan-out this host runs for FOR work.  Kept, saved, until a holder took
it, in order with the other writes of TASK (see
`drover-remote-writes-deliver').  Return non-nil."
  (let* ((writes (drover-remote-writes--load))
         (entry (or (assoc task writes)
                    (let ((entry (list task)))
                      (setq drover-remote-writes--writes (append writes (list entry)))
                      entry)))
         (queue (append (cdr entry) (list (list :for for :props properties :note note)))))
    (when (length> queue drover-remote-writes-limit)
      (drover-warn "No host took %d writes on the heading of task %s: the oldest go" (length queue) task)
      (setq queue (last queue drover-remote-writes-limit)))
    (setcdr entry queue)
    (drover-remote-writes--save)
    (drover-remote-writes-deliver task)
    t))

(defun drover-remote-writes-deliver (&optional task)
  "Deliver the writes on the heading of TASK, or of every task, where it is held.
In order: here when this host holds the heading, else one at a time to
the peer holding it (see `drover-remote-writes--holder'), as requests
`task-write', each dropped once the holder answered, written or
refused.  Without a holder connected they wait for one to connect; a
request failing leaves its write and those after, asked again after
`drover-remote-writes-backoff'."
  (if (null task)
      (dolist (entry (copy-sequence (drover-remote-writes--load)))
        (drover-remote-writes-deliver (car entry)))
    (when-let* ((write (drover-remote-writes--next task))
                ((not (member task drover-remote-writes--sending)))
                ((not (drover-remote-writes--write-here task))))
      (drover-remote-writes--cancel-retry task)
      (push task drover-remote-writes--sending)
      (drover-remote-writes--holder
       task (plist-get write :for)
       (lambda (name unanswered)
         (if name
             (drover-remote-writes--send task name)
           (setq drover-remote-writes--sending (delete task drover-remote-writes--sending))
           ;; A peer that did not answer may hold it: asked again later.
           (when unanswered
             (drover-remote-writes--retry task))))))))

(defun drover-remote-writes--tasks-p ()
  "Return non-nil once drover's tasks are loaded, nil on a host without them."
  (and (locate-library "drover-task") (require 'drover-task)))

(defun drover-remote-writes--write-here (task)
  "Write the writes of TASK on its heading here, when this host holds it.
A write that fails is told, and dropped.  Return non-nil once all are
written; nil, those left kept, when this host holds no heading of TASK."
  (when (drover-remote-writes--tasks-p)
    (let ((held t) write)
      (while (and held (setq write (drover-remote-writes--next task)))
        (setq held (condition-case err
                       (drover-task-write task (plist-get write :props) (plist-get write :note))
                     (error (drover-warn "Task %s: nothing written on its heading: %s"
                                         task (drover-error-message err))
                            'failed)))
        (when held
          (drover-remote-writes--drop task write)))
      held)))

(defun drover-remote-writes--candidates (for)
  "Return the connected peers that may hold a task's heading, as (PEER . ASK).
FOR, the peer the fan-out runs for, first.  ASK is non-nil for a peer
telling the capability \"headings\", asked whether it holds it; nil for
FOR when it is an older drover of a desktop (\"fanout\" without
\"headings\", no viewer), which takes the write as it always did.
Other peers, and those granting this host no access, are left out."
  (let ((peers (seq-filter (lambda (peer) (and (eq (drover-remote--peer-state peer) 'open)
                                               (not (eq (drover-remote--peer-granted peer) 'none))))
                           (drover-remote--peers))))
    (seq-keep (lambda (peer)
                (cond
                 ((drover-remote--capable-p peer "headings") (cons peer t))
                 ((and (equal (drover-remote--peer-name peer) for)
                       (drover-remote--capable-p peer "fanout")
                       (not (drover-remote--viewer-p peer)))
                  (cons peer nil))))
              (append (seq-filter (lambda (peer) (equal (drover-remote--peer-name peer) for)) peers)
                      (seq-remove (lambda (peer) (equal (drover-remote--peer-name peer) for)) peers)))))

(defun drover-remote-writes--holder (task for callback)
  "Find the connected peer holding the heading of TASK, for CALLBACK.
FOR, the peer the fan-out runs for, is asked first (see
`drover-remote-writes--candidates').  CALLBACK gets the name of the
first holding it and nil, or nil and non-nil when a peer that may hold
it did not answer."
  (drover-remote-writes--ask (drover-remote-writes--candidates for) task callback nil))

(defun drover-remote-writes--ask (candidates task callback unanswered)
  "Ask CANDIDATES in turn whether they hold the heading of TASK, for CALLBACK.
UNANSWERED is non-nil once one did not answer.  See
`drover-remote-writes--holder'."
  (pcase-let ((`(,peer . ,ask) (car candidates)))
    (cond
     ((null candidates) (funcall callback nil unanswered))
     ((not ask) (funcall callback (drover-remote--peer-name peer) nil))
     (t (let ((name (drover-remote--peer-name peer)))
          (drover-remote--request
           peer (list :op "heading" :task task)
           (lambda (reply error)
             (if (and (eq (plist-get reply :held) t) (drover-remote--peer name))
                 (funcall callback name nil)
               (drover-remote-writes--ask (cdr candidates) task callback (or unanswered (and error t)))))))))))

(defun drover-remote-writes--send (task name)
  "Send the oldest write of TASK to the peer NAME, which holds its heading.
Then the next: NAME stays the holder until the writes of TASK are all
taken; a request failing has them delivered again later (see
`drover-remote-writes--retry')."
  (let ((peer (drover-remote--peer name))
        (write (drover-remote-writes--next task)))
    (if (not (and peer write (eq (drover-remote--peer-state peer) 'open)))
        (progn (setq drover-remote-writes--sending (delete task drover-remote-writes--sending))
               (when write
                 (drover-remote-writes-deliver task)))
      (drover-remote--request
       peer (list :op "task-write" :task task :for (plist-get write :for)
                  :props (vconcat (mapcar (lambda (property) (vector (car property) (or (cdr property) :false)))
                                          (plist-get write :props)))
                  :note (or (plist-get write :note) :false))
       (lambda (reply _error)
         (when-let* ((peer (drover-remote--peer name))
                     (why (plist-get reply :refused)))
           (drover-remote--event peer 'error "refused a write on the heading of task %s: %s" task
                                 (drover-bound-line (format "%s" why))))
         (if (not reply)
             (progn (setq drover-remote-writes--sending (delete task drover-remote-writes--sending))
                    (drover-remote-writes--retry task))
           (setq drover-remote-writes--retries (assoc-delete-all task drover-remote-writes--retries))
           (drover-remote-writes--drop task write)
           (drover-remote-writes--send task name)))
       (+ (float-time) 60) t))))

(defun drover-remote-writes--cancel-retry (task)
  "Cancel the timer delivering the writes of TASK again.
Its failures are kept, for the next delay."
  (when-let* ((entry (assoc task drover-remote-writes--retries))
              ((timerp (cadr entry))))
    (cancel-timer (cadr entry))
    (setf (cadr entry) nil)))

(defun drover-remote-writes--retry (task)
  "Deliver the writes of TASK again later, the more it failed the later.
After the next delay of `drover-remote-writes-backoff'; a peer
connecting meanwhile has them delivered at once."
  (let* ((entry (or (assoc task drover-remote-writes--retries)
                    (car (push (cons task (cons nil 0)) drover-remote-writes--retries))))
         (failures (cddr entry))
         (delay (nth (min failures (1- (length drover-remote-writes-backoff))) drover-remote-writes-backoff)))
    (drover-remote-writes--cancel-retry task)
    (setcdr (cdr entry) (1+ failures))
    (setf (cadr entry)
          (run-at-time delay nil
                       (lambda ()
                         (drover-with-reporting "remote writes"
                           (when-let* ((entry (assoc task drover-remote-writes--retries)))
                             (setf (cadr entry) nil))
                           (drover-remote-writes-deliver task)))))))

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

;;;; Writing for peers

(defun drover-remote-writes-on-write (name access message reply)
  "Write on its heading what the peer NAME, of ACCESS, tells of its attempts.
MESSAGE tells them; through REPLY: (:ok t) once written, (:refused WHY)
when it may not."
  (if (not (drover-remote-writes--tasks-p))
      (funcall reply (list :refused "this host has no tasks"))
    (let ((why (drover-task-remote-write name access message)))
      (funcall reply (if why (list :refused why) (list :ok t))))))

(defun drover-remote-writes-on-heading (message reply)
  "Tell through REPLY whether it holds the heading of the task MESSAGE names.
\(:held t) or (:held :false), as `drover-task-org-marker' finds
headings: nothing is searched."
  (funcall reply (list :held (if (and (drover-remote-writes--tasks-p) (drover-task-remote-held-p message))
                                 t
                               :false))))

(provide 'drover-remote-writes)
;;; drover-remote-writes.el ends here
