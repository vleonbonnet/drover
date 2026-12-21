;;; drover-subagent-notice.el --- Tell a parent of its subagent's question  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: tools, llm, convenience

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

;; `drover-subagent-notice-mode' tells the parent of an OpenCode subagent
;; when the subagent asks a question.  The question stays yours to answer
;; in drover.  The parent gets a notice (see `drover-notice') saying it
;; may answer the question if its own task settles the answer.  A notice
;; starts no turn, so an idle parent reads it at its next prompt.  Once
;; the question has waited `drover-subagent-notice-wake-delay' seconds
;; unanswered, an idle parent is woken by a prompt, which starts a turn.
;; Each question wakes its parent once.  Permission requests are yours.
;;
;; The questions told are kept in `subagent-questions.eld' of
;; `drover-state-directory', so that a restart tells nothing again.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)

(defcustom drover-subagent-notice-wake-delay 300
  "Seconds a subagent's question waits before it wakes an idle parent.
The question must still wait, unanswered, and the parent stay idle, for
all that time.  Nil never wakes a parent: it is then only told."
  :type '(choice (const :tag "Never" nil) number)
  :group 'drover)

(defconst drover-subagent-notice--version 1
  "Version of the format of the file of the questions told.")

(defconst drover-subagent-notice--limit 500
  "How many questions the file keeps, the newest.")

(defvar drover-subagent-notice--told nil
  "The questions told, newest first, as (KEY SIGNATURE WOKEN) lists.
KEY is the subagent's key, SIGNATURE what tells its question apart, and
WOKEN non-nil once its parent was woken for it.")

(defvar drover-subagent-notice--read nil
  "Non-nil once `drover-subagent-notice--told' holds the questions of the file.")

(defvar drover-subagent-notice--timers nil
  "The timers waking parents, as an alist (KEY . TIMER).")

(defun drover-subagent-notice-file ()
  "Return the file keeping the questions told."
  (expand-file-name "subagent-questions.eld" drover-state-directory))

(defun drover-subagent-notice--load ()
  "Read the questions told from their file, once.
A file that does not read is warned of, and written anew by the next
question told."
  (unless drover-subagent-notice--read
    (setq drover-subagent-notice--read t)
    (condition-case err
        (setq drover-subagent-notice--told
              (drover-read-data (drover-subagent-notice-file)
                                drover-subagent-notice--version :questions))
      (error
       (drover-warn "The questions told of subagents do not read, and are written anew: %s"
                    (drover-error-message err))))))

(defun drover-subagent-notice--save ()
  "Write the questions told to their file."
  (condition-case err
      (drover-write-data (drover-subagent-notice-file)
                         "Questions of subagents told to their parents"
                         drover-subagent-notice--version :questions
                         drover-subagent-notice--told)
    (error (drover-warn "The questions told of subagents were not saved: %s"
                        (drover-error-message err)))))

(defun drover-subagent-notice--subagent-p (record)
  "Return non-nil when RECORD is an OpenCode subagent of this host."
  (and (eq (drover-session-backend record) 'opencode)
       (drover-session-parent record)
       (drover-own-session-p record)
       t))

(defun drover-subagent-notice--question (record)
  "Return the oldest question RECORD waits on, a request plist, or nil.
A permission is no question: it is left to the user."
  (and (drover-subagent-notice--subagent-p record)
       (seq-find (lambda (request) (eq (plist-get request :kind) 'question))
                 (drover-session-requests record))))

(defun drover-subagent-notice--summary (question)
  "Return the summary of the QUESTION, bounded: the title its form shows."
  (drover-bound-line (or (plist-get question :summary) "") 160))

(defun drover-subagent-notice--signature (question)
  "Return what tells the QUESTION apart from the others of its subagent.
Its identifier when the backend tells one: several questions of a
subagent may share a summary."
  (or (plist-get question :id) (drover-subagent-notice--summary question)))

(defun drover-subagent-notice--parent (record)
  "Return the record of the parent of the subagent RECORD, or nil when not listed."
  (when-let* ((parent (drover-index-session
                       (cons (drover-session-backend record) (drover-session-parent record))))
              ((drover-own-session-p parent)))
    parent))

(defun drover-subagent-notice--label (session)
  "Return the key of SESSION as drover's tools name it, BACKEND/ID."
  (format "%s/%s" (drover-session-backend session) (drover-session-id session)))

(defun drover-subagent-notice--title (session)
  "Return the title of SESSION, bounded, for a notice."
  (drover-bound-line (format "%s" (drover-session-display-title session)) 60))

(defun drover-subagent-notice--ask (subagent question)
  "Return the notice telling the parent of SUBAGENT what its QUESTION asks."
  (format (concat "The subagent \"%s\" (%s) waits on a question titled \"%s\". "
                  "Read it with the drover-session tool, then answer it with "
                  "drover-session-answer only if your task settles the answer. "
                  "Otherwise do not ask the user in chat: the user answers it in drover.")
          (drover-subagent-notice--title subagent)
          (drover-subagent-notice--label subagent)
          (drover-subagent-notice--summary question)))

(defun drover-subagent-notice--wake-text (subagent)
  "Return the prompt waking the parent of SUBAGENT, whose question waits."
  (format (concat "The subagent \"%s\" (%s) has waited %d minutes for an answer to its question. "
                  "Answer it with drover-session-answer only if your task settles the answer. "
                  "Otherwise do not ask the user in chat: the user answers it in drover.")
          (drover-subagent-notice--title subagent)
          (drover-subagent-notice--label subagent)
          (max 1 (round (/ drover-subagent-notice-wake-delay 60.0)))))

(defun drover-subagent-notice-prompt-p (text)
  "Return non-nil when TEXT is the prompt waking the parent of a subagent.
See `drover-subagent-notice--wake-text'.  It tells the parent how to
work, not what its work is (see `drover-summary-tool-prompts')."
  (and (stringp text)
       (string-match-p "\\`The subagent \"[^\n]*\" ([^\n]*) has waited [0-9]+ minutes for an answer to its question\\. "
                       text)))

(defun drover-subagent-notice--remember (key signature)
  "Record that the question SIGNATURE of the subagent KEY was told, not woken for."
  (setq drover-subagent-notice--told
        (seq-take (cons (list key signature nil)
                        (seq-remove (lambda (entry) (equal (car entry) key))
                                    drover-subagent-notice--told))
                  drover-subagent-notice--limit))
  (drover-subagent-notice--save))

(defun drover-subagent-notice--forget (key)
  "Forget the question told of the subagent KEY, which waits no more."
  (drover-subagent-notice--cancel key)
  (setq drover-subagent-notice--told (assoc-delete-all key drover-subagent-notice--told))
  (drover-subagent-notice--save))

(defun drover-subagent-notice--cancel (key)
  "Cancel the wake of the parent of the subagent KEY, if one is due."
  (when-let* ((entry (assoc key drover-subagent-notice--timers)))
    (cancel-timer (cdr entry))
    (setq drover-subagent-notice--timers (assoc-delete-all key drover-subagent-notice--timers))))

(defun drover-subagent-notice--watch (key record told)
  "Arm the wake of the parent of the subagent KEY, or cancel it, as TOLD stands.
RECORD is the subagent's.  The wake is armed while the parent is idle
and the question is not yet woken for."
  (let ((parent (drover-subagent-notice--parent record)))
    (if (and parent drover-subagent-notice-wake-delay (not (nth 2 told))
             (not (drover-session-turn-active-p parent)))
        (unless (assoc key drover-subagent-notice--timers)
          (push (cons key (run-at-time drover-subagent-notice-wake-delay nil
                                       #'drover-subagent-notice--wake key (cadr told)))
                drover-subagent-notice--timers))
      (drover-subagent-notice--cancel key))))

(defun drover-subagent-notice--consider (key)
  "Bring what is told of the subagent KEY up to date with its record."
  (let* ((record (drover-index-session key))
         (question (and record (drover-subagent-notice--question record)))
         (signature (and question (drover-subagent-notice--signature question)))
         (told (assoc key drover-subagent-notice--told)))
    (cond
     ((null record))
     ((null question)
      (when told (drover-subagent-notice--forget key)))
     ((and told (equal (cadr told) signature))
      (drover-subagent-notice--watch key record told))
     (t
      (when-let* ((parent (drover-subagent-notice--parent record)))
        (drover-subagent-notice--cancel key)
        (drover-notice parent (drover-subagent-notice--ask record question))
        (drover-subagent-notice--remember key signature)
        (drover-subagent-notice--watch key record (assoc key drover-subagent-notice--told)))))))

(defun drover-subagent-notice--follow (keys)
  "Bring what is told of the subagents KEYS up to date, t for all sessions."
  (drover-subagent-notice--load)
  (let ((keys (if (eq keys t)
                  (mapcar #'drover-session-key (drover-index-sessions))
                keys)))
    (dolist (key (delete-dups (append keys (mapcar #'car drover-subagent-notice--told))))
      (drover-subagent-notice--consider key))))

(defun drover-subagent-notice--wake (key signature)
  "Wake the parent of the subagent KEY, if its question SIGNATURE still waits.
The parent must be idle.  Its backend submits the prompt, which starts
its turn and carries the notice pending for it; the question wakes its
parent once, however many times the timer runs."
  (drover-with-reporting "subagent question"
    (setq drover-subagent-notice--timers (assoc-delete-all key drover-subagent-notice--timers))
    (let* ((record (drover-index-session key))
           (question (and record (drover-subagent-notice--question record)))
           (told (assoc key drover-subagent-notice--told))
           (parent (and question (drover-subagent-notice--parent record)))
           (submit (and parent (drover-backend-property parent :submit))))
      (when (and told (equal (cadr told) signature) (not (nth 2 told))
                 (equal (drover-subagent-notice--signature question) signature)
                 (functionp submit)
                 (not (drover-session-turn-active-p parent)))
        (setf (nth 2 told) t)
        (drover-subagent-notice--save)
        (funcall submit parent (drover-subagent-notice--wake-text record)
                 #'ignore
                 (lambda (message &optional _not-sent)
                   (setf (nth 2 told) nil)
                   (drover-subagent-notice--save)
                   (drover-warn "%s was not woken for its subagent's question: %s"
                                (drover-subagent-notice--title parent) message)))))))

(defun drover-subagent-notice--changed ()
  "Follow the changes of sessions, as `drover-changed-sessions' tells them."
  (drover-with-reporting "subagent questions"
    (drover-subagent-notice--follow drover-changed-sessions)))

;;;###autoload
(define-minor-mode drover-subagent-notice-mode
  "Tell the parent of an OpenCode subagent when the subagent asks a question.
The parent gets a notice to answer the question if its own task settles
the answer.  An idle parent is woken by a prompt once the question has
waited `drover-subagent-notice-wake-delay' seconds, once per question.
Turning the mode off cancels the wakes due."
  :global t
  :group 'drover
  (remove-hook 'drover-changed-hook #'drover-subagent-notice--changed)
  ;; On already, as after drover's files load anew, the wakes due stay.
  (unless drover-subagent-notice-mode
    (mapc (lambda (entry) (cancel-timer (cdr entry))) drover-subagent-notice--timers)
    (setq drover-subagent-notice--timers nil))
  (when drover-subagent-notice-mode
    (add-hook 'drover-changed-hook #'drover-subagent-notice--changed)
    (drover-start)
    (drover-subagent-notice--follow t)))

;; Package reloaders read it: turned on while on, as after drover's
;; files load anew, the mode follows anew, its wakes due kept.
(put 'drover-subagent-notice-mode 'restart-on-reload t)

(defun drover-subagent-notice-unload-function ()
  "Disable `drover-subagent-notice-mode' before unloading."
  (drover-subagent-notice-mode -1)
  nil)

;; Reloaded with the mode on, follow anew: what was told stays.
(when (bound-and-true-p drover-subagent-notice-mode)
  (drover-with-reporting "subagent questions"
    (drover-subagent-notice-mode 1)))

(provide 'drover-subagent-notice)
;;; drover-subagent-notice.el ends here
