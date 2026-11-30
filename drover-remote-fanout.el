;;; drover-remote-fanout.el --- Fan-outs of tasks that work on other hosts  -*- lexical-binding: t; -*-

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

;; A task working on another host fans out there (see `drover-fanout'):
;; that host, the owner, makes the attempts' worktrees and runs their
;; sessions, and the task's heading stays wherever it is held, on this
;; host, the viewer, or another, which the owner writes on through the
;; host holding it (see `drover-remote-writes').
;;
;; The viewer compares the attempts in a comparison of its own
;; (`drover-remote-attempts-mode'), drawn as the owner draws its own and
;; sends it (request `fanout', act `state'), with the same keys: open or
;; review an attempt's session, which is the owner's, run checks, show
;; how two attempts differ, have the owner's cheap model summarize
;; them, keep one and add more, each a request `fanout' the owner
;; performs (see `drover-fanout-remote-act').

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)
(require 'drover-remote)

(require 'diff-mode)
(require 'magit-section)
(require 'drover-fanout)

(declare-function drover-review "drover-review" (session &optional scope))

;;;; Asking the owner

(defun drover-remote-fanout--peer (host)
  "Return the peer HOST, connected and fanning out tasks, or signal why not."
  (let ((peer (or (drover-remote--peer host) (user-error "%s is not a peer" host))))
    (cond
     ((not (eq (drover-remote--peer-state peer) 'open))
      (user-error "%s is not connected" (drover-remote--label peer)))
     ((not (drover-remote--capable-p peer "fanout"))
      (user-error "%s runs an older drover, which fans out no task: update it there"
                  (drover-remote--label peer))))
    peer))

(defun drover-remote-fanout--ask (host task act more callback &optional seconds)
  "Ask HOST to ACT on its fan-out of TASK, with MORE, a plist, for CALLBACK.
CALLBACK gets (REPLY ERROR) once, within SECONDS, 60 by default."
  (drover-remote--request (drover-remote-fanout--peer host)
                          (append (list :op "fanout" :task task :act act) more)
                          callback (+ (float-time) (or seconds 60)) t))

(defun drover-remote-fanout--wait (host task act &optional more seconds)
  "Ask HOST to ACT on its fan-out of TASK, with MORE, and return its reply.
Waited for in the command, SECONDS at most, 30 by default; a refusal or
a failure signals a `user-error'."
  (pcase-let ((`(,reply ,error)
               (drover-remote--wait (drover-remote-fanout--peer host)
                                    (append (list :op "fanout" :task task :act act) more)
                                    (or seconds 30))))
    (when error
      (user-error "%s: %s" (drover-host-label host) error))
    reply))

;;;; The comparison, the viewer's

(defvar-local drover-remote-fanout--host nil
  "The host whose fan-out the comparison shows.")

(defvar-local drover-remote-fanout--state nil
  "What the host told last of the fan-out the comparison shows, decoded.")

(defun drover-remote-fanout--lines (value)
  "Return VALUE, lines with faces a peer sent, sanitized, as one text."
  (mapconcat (lambda (line) (concat (or (drover-remote--faced-value line) "") "\n"))
             (and (vectorp value) (seq-take value 400))
             ""))

(defun drover-remote-fanout--decode (reply)
  "Return REPLY, the state of a fan-out a peer told, checked and bounded."
  (list :title (or (drover-remote--line (plist-get reply :title) 300) "task")
        :mode (drover-remote--line (plist-get reply :mode) 20)
        :header (drover-remote-fanout--lines (plist-get reply :header))
        :first (drover-remote--count (plist-get reply :first))
        :high (drover-remote--count (plist-get reply :high))
        :directory (drover-remote--line (plist-get reply :directory) 1024)
        :attempts
        (seq-keep (lambda (attempt)
                    (when-let* (((consp attempt))
                                (number (drover-remote--count (plist-get attempt :n))))
                      (list :n number
                            :label (or (drover-remote--line (plist-get attempt :label) 300) "")
                            :worktree (eq (plist-get attempt :worktree) t)
                            :key (drover-remote--key (plist-get attempt :key))
                            :text (drover-remote-fanout--lines (plist-get attempt :lines)))))
                  (let ((attempts (plist-get reply :attempts)))
                    (and (vectorp attempts) (seq-take attempts 20))))))

(defun drover-remote-fanout--buffer (host task &optional title)
  "Return the comparison of HOST's fan-out of TASK, made, of TITLE, if missing."
  (or (seq-find (lambda (buffer)
                  (and (eq (buffer-local-value 'major-mode buffer) 'drover-remote-attempts-mode)
                       (equal (buffer-local-value 'drover-attempts--task buffer) task)
                       (equal (buffer-local-value 'drover-remote-fanout--host buffer) host)))
                (buffer-list))
      (when title
        (with-current-buffer (generate-new-buffer (format "*drover attempts: %s on %s*"
                                                          (drover-bound-line title 50) (drover-host-label host)))
          (drover-remote-attempts-mode)
          (setq drover-attempts--task task
                drover-remote-fanout--host host)
          (current-buffer)))))

;;;###autoload
(defun drover-remote-fanout-compare (host task title)
  "Show the attempts HOST runs for TASK, of TITLE, compared, as HOST draws them.
In a comparison whose keys act on them there (see
`drover-remote-attempts-mode')."
  (require 'drover-fanout)
  (drover-remote-fanout--peer host)
  (let ((buffer (drover-remote-fanout--buffer host task title)))
    (with-current-buffer buffer
      (drover-remote-fanout-refresh))
    (pop-to-buffer buffer)
    buffer))

(defun drover-remote-fanout-refresh (&rest _)
  "Ask the host of the comparison for its fan-out anew, and draw it once told."
  (interactive)
  (let ((buffer (current-buffer))
        (host drover-remote-fanout--host))
    (when (string-empty-p (buffer-string))
      (let ((inhibit-read-only t))
        (insert (drover-face (format "Asking %s…\n" (drover-host-label host)) 'drover-dim))))
    (drover-remote-fanout--ask
     host drover-attempts--task "state" nil
     (lambda (reply error)
       (drover-with-reporting "remote fan-out"
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (if error
                 (let ((inhibit-read-only t))
                   (erase-buffer)
                   (insert (drover-face (format "%s: %s\n" (drover-host-label host) error) 'error)))
               (setq drover-remote-fanout--state (drover-remote-fanout--decode reply))
               (drover-remote-fanout--draw))))))
     120)))

(defun drover-remote-fanout--draw ()
  "Draw the comparison anew from what its host told, point kept on its attempt."
  (let ((inhibit-read-only t)
        (number (drover-attempts--number-at-point))
        (state drover-remote-fanout--state))
    (erase-buffer)
    (setq magit-root-section nil)
    (magit-insert-section (drover-attempts)
      (insert (plist-get state :header))
      (dolist (attempt (plist-get state :attempts))
        (let ((lines (split-string (string-trim-right (plist-get attempt :text) "\n") "\n")))
          (magit-insert-section (drover-attempts-attempt-section (plist-get attempt :n))
            (magit-insert-heading (car lines))
            (dolist (line (cdr lines))
              (insert line "\n"))
            (insert "\n")))))
    (goto-char (point-min))
    (when number
      (while (and (not (eql (drover-attempts--number-at-point) number))
                  (zerop (forward-line 1))))
      (unless (eql (drover-attempts--number-at-point) number)
        (goto-char (point-min))))
    (set-buffer-modified-p nil)))

(defconst drover-remote-fanout-refresh-delay 1.0
  "Seconds a comparison waits, told its fan-out changed, before asking for it.")

(defvar-local drover-remote-fanout--refresh-timer nil
  "The timer asking for the fan-out the comparison shows anew, or nil.")

(defun drover-remote-fanout--views (host &optional task)
  "Return the live comparisons of HOST's fan-outs, of TASK if given."
  (seq-filter (lambda (buffer)
                (and (eq (buffer-local-value 'major-mode buffer) 'drover-remote-attempts-mode)
                     (equal (buffer-local-value 'drover-remote-fanout--host buffer) host)
                     (or (null task) (equal (buffer-local-value 'drover-attempts--task buffer) task))))
              (buffer-list)))

(defun drover-remote-fanout--refresh-later (buffer)
  "Have the comparison BUFFER ask for its fan-out anew, once changes settle.
After `drover-remote-fanout-refresh-delay' seconds, one asking for
changes told meanwhile."
  (with-current-buffer buffer
    (unless (timerp drover-remote-fanout--refresh-timer)
      (setq drover-remote-fanout--refresh-timer
            (run-at-time drover-remote-fanout-refresh-delay nil
                         (lambda ()
                           (drover-with-reporting "remote fan-out"
                             (when (buffer-live-p buffer)
                               (with-current-buffer buffer
                                 (setq drover-remote-fanout--refresh-timer nil)
                                 (drover-remote-fanout-refresh))))))))))

(defun drover-remote-fanout-changed (host task)
  "Ask anew, soon, for the fan-out HOST runs of TASK, where comparisons show it.
As HOST told it changed, in a message `fanout-changed'."
  (when (stringp task)
    (mapc #'drover-remote-fanout--refresh-later (drover-remote-fanout--views host task))))

(defun drover-remote-fanout--state-changed (peer state)
  "Ask anew for the fan-outs of PEER the comparisons show, once its STATE is open.
What changed while it was away was not told.  For
`drover-remote-state-functions'."
  (when (eq state 'open)
    (mapc #'drover-remote-fanout--refresh-later (drover-remote-fanout--views (drover-remote--peer-name peer)))))

(add-hook 'drover-remote-state-functions #'drover-remote-fanout--state-changed)

(defun drover-remote-fanout-unload-function ()
  "Stop following peers, before drover-remote-fanout is unloaded."
  (remove-hook 'drover-remote-state-functions #'drover-remote-fanout--state-changed)
  nil)

(defun drover-remote-fanout--attempt-at-point ()
  "Return the attempt at point, as its host told it, or signal."
  (let ((number (or (drover-attempts--number-at-point) (user-error "No attempt at point"))))
    (or (seq-find (lambda (attempt) (eql (plist-get attempt :n) number))
                  (plist-get drover-remote-fanout--state :attempts))
        (user-error "No attempt %d" number))))

(defun drover-remote-fanout--session-at-point ()
  "Return the session of the attempt at point, a session of the host, or nil.
The value of `drover-session-at-point-function' in its comparisons."
  (when-let* ((number (drover-attempts--number-at-point))
              (attempt (seq-find (lambda (attempt) (eql (plist-get attempt :n) number))
                                 (plist-get drover-remote-fanout--state :attempts)))
              (key (plist-get attempt :key)))
    (drover-index-session (cons (intern (concat "remote:" drover-remote-fanout--host)) key))))

(defun drover-remote-fanout--session ()
  "Return the session of the attempt at point, or signal."
  (or (drover-remote-fanout--session-at-point)
      (user-error "Attempt %d has no session listed here" (plist-get (drover-remote-fanout--attempt-at-point) :n))))

(defun drover-remote-fanout-open ()
  "Open the session of the attempt at point, which runs on the comparison's host."
  (interactive)
  (drover-open (drover-remote-fanout--session)))

(defun drover-remote-fanout-review ()
  "Review what the attempt at point changed in its worktree, through its host."
  (interactive)
  (require 'drover-review)
  (drover-review (drover-remote-fanout--session) 'tree))

(defun drover-remote-fanout-check (&optional all)
  "Have the comparison's host run the checks in the attempt at point's worktree.
With ALL, in every attempt's."
  (interactive "P")
  (let ((attempt (drover-remote-fanout--attempt-at-point)))
    (drover-remote-fanout--wait drover-remote-fanout--host drover-attempts--task "check"
                                (list :n (plist-get attempt :n) :all (if all t :false)))
    (drover-message "%s runs the checks" (drover-host-label drover-remote-fanout--host))
    (drover-remote-fanout--refresh-soon)))

(defun drover-remote-fanout--refresh-soon ()
  "Ask the host of the current comparison for its fan-out again in a moment."
  (drover-remote-fanout--refresh-later (current-buffer)))

(defun drover-remote-fanout-keep ()
  "Have the comparison's host keep the attempt at point: the others go.
As `drover-fanout-keep' does there; uncommitted changes there are told
and lost only once you agree."
  (interactive)
  (let* ((attempt (drover-remote-fanout--attempt-at-point))
         (host drover-remote-fanout--host)
         (label (drover-host-label host))
         (number (plist-get attempt :n)))
    (unless (y-or-n-p (format "Keep attempt %d (%s) on %s, the others going: snapshots kept, worktrees removed? "
                              number (plist-get attempt :label) label))
      (user-error "Fan-out left as it is"))
    (let ((reply (drover-remote-fanout--wait host drover-attempts--task "keep" (list :n number :discard :false))))
      (when-let* ((dirty (drover-remote--line (plist-get reply :dirty))))
        (unless (yes-or-no-p (format "On %s, %s.  They go to snapshots, then the worktrees go: go on? " label dirty))
          (user-error "Fan-out left as it is"))
        (drover-remote-fanout--wait host drover-attempts--task "keep" (list :n number :discard t))))
    (drover-message "%s keeps attempt %d" label number)
    (drover-remote-fanout--refresh-soon)))

;;;###autoload
(defun drover-remote-fanout-add (host task title)
  "Have more attempts join the fan-out HOST runs for TASK, of TITLE, chosen here.
Of what HOST offers, as many as the fan-out takes."
  (require 'drover-fanout)
  (let* ((state (drover-remote-fanout--decode (drover-remote-fanout--wait host task "state" nil 120)))
         (mode (if (equal (plist-get state :mode) "ladder") 'ladder 'parallel))
         (first (or (plist-get state :first) (user-error "Fan-out of %s takes no more attempts" title)))
         (high (or (plist-get state :high) 0))
         (_ (when (< high 1) (user-error "Fan-out of %s takes no more attempts" title)))
         (choices (drover-fanout--read-choices mode (plist-get state :directory) (drover-fanout-last-choices mode)
                                               1 high first nil
                                               (format "The attempts run on %s." (drover-host-label host))
                                               host)))
    (drover-fanout--remember-choices mode choices)
    (drover-remote-fanout--wait host task "add" (list :choices (vconcat (mapcar #'drover-fanout--wire-choice choices))))
    (drover-message "%s starts %d more attempt%s of %s" (drover-host-label host) (length choices)
                    (if (cdr choices) "s" "") title)
    (when-let* ((buffer (drover-remote-fanout--buffer host task)))
      (with-current-buffer buffer
        (drover-remote-fanout--refresh-soon)))))

(defun drover-remote-fanout-add-here ()
  "Have more attempts join the fan-out the comparison shows."
  (interactive)
  (drover-remote-fanout-add drover-remote-fanout--host drover-attempts--task
                            (plist-get drover-remote-fanout--state :title)))

(defun drover-remote-fanout-diff ()
  "Show how another attempt's worktree differs from the attempt at point's, there."
  (interactive)
  (let* ((attempt (drover-remote-fanout--attempt-at-point))
         (others (seq-filter (lambda (other) (and (not (eq other attempt)) (plist-get other :worktree)))
                             (plist-get drover-remote-fanout--state :attempts)))
         (choices (mapcar (lambda (other) (cons (format "#%d %s" (plist-get other :n) (plist-get other :label)) other))
                          others))
         (_ (unless choices (user-error "No other attempt has a worktree")))
         (other (alist-get (completing-read (format "Compare #%d with: " (plist-get attempt :n))
                                            (mapcar #'car choices) nil t nil nil (caar choices))
                           choices nil nil #'equal))
         (title (plist-get drover-remote-fanout--state :title))
         (host drover-remote-fanout--host))
    (message "Comparing #%d with #%d on %s…" (plist-get attempt :n) (plist-get other :n) (drover-host-label host))
    (drover-remote-fanout--ask
     host drover-attempts--task "diff" (list :n (plist-get attempt :n) :m (plist-get other :n))
     (lambda (reply error)
       (drover-with-reporting "remote fan-out"
         (if error
             (drover-warn "No difference shown: %s" error)
           (let ((buffer (get-buffer-create (format "*drover attempts diff: %s #%d→#%d on %s*"
                                                    (drover-bound-line title 40) (plist-get attempt :n)
                                                    (plist-get other :n) (drover-host-label host)))))
             (with-current-buffer buffer
               (let ((inhibit-read-only t)
                     (text (let ((text (plist-get reply :text)))
                             (if (stringp text) (drover-bound-text text 100000 (* 4 1024 1024)) ""))))
                 (erase-buffer)
                 (insert (format "# What attempt #%d (%s) has that #%d (%s) has not, and the reverse: + is #%d's.\n"
                                 (plist-get other :n) (plist-get other :label)
                                 (plist-get attempt :n) (plist-get attempt :label) (plist-get other :n))
                         (if (eq (plist-get reply :truncated) t) "# The diff is cut: it is longer than drover reads.\n" "")
                         (if (string-empty-p text) "# No difference.\n" "")
                         "\n" text)
                 (setq default-directory (expand-file-name "~/"))
                 (diff-mode)
                 (setq buffer-read-only t)
                 (goto-char (point-min))))
             (display-buffer buffer '(nil (inhibit-same-window . t)))))))
     120)))

(defun drover-remote-fanout-summarize ()
  "Have the comparison's host's cheap model summarize how the attempts differ."
  (interactive)
  (let ((title (plist-get drover-remote-fanout--state :title))
        (host drover-remote-fanout--host)
        (labels (plist-get drover-remote-fanout--state :attempts)))
    (message "Asking the cheap model of %s how the attempts of %s differ…" (drover-host-label host) title)
    (drover-remote-fanout--ask
     host drover-attempts--task "summarize" nil
     (lambda (reply error)
       (drover-with-reporting "remote fan-out"
         (if error
             (drover-warn "No summary of the attempts: %s" error)
           (let ((buffer (get-buffer-create (format "*drover attempts summary: %s on %s*"
                                                    (drover-bound-line title 50) (drover-host-label host)))))
             (with-current-buffer buffer
               (let ((inhibit-read-only t))
                 (erase-buffer)
                 (insert (propertize (format "Advisory, by %s, which knew the attempts by letters alone:\n"
                                             (or (drover-remote--line (plist-get reply :name)) "the cheap model"))
                                     'face 'drover-dim)
                         (or (drover-remote--text (plist-get reply :text)) "")
                         "\n\n" (propertize "Which is which:\n" 'face 'bold)
                         (mapconcat (lambda (letter)
                                      (let ((number (and (vectorp letter) (length= letter 2)
                                                         (drover-remote--count (aref letter 1)))))
                                        (format "%s is #%s %s" (or (drover-remote--line (aref letter 0) 4) "?")
                                                (or number "?")
                                                (or (plist-get (seq-find (lambda (attempt) (eql (plist-get attempt :n) number))
                                                                         labels)
                                                               :label)
                                                    ""))))
                                    (let ((letters (plist-get reply :letters)))
                                      (and (vectorp letters) (seq-take letters 4)))
                                    "\n")
                         "\n")
                 (special-mode)
                 (goto-char (point-min))))
             (display-buffer buffer '(nil (inhibit-same-window . t)))))))
     180)))

(defvar-keymap drover-remote-attempts-mode-map
  :doc "Keys of a comparison of the attempts another host runs."
  "<remap> <drover-attempts-open>" #'drover-remote-fanout-open
  "<remap> <drover-attempts-review>" #'drover-remote-fanout-review
  "<remap> <drover-attempts-diff>" #'drover-remote-fanout-diff
  "<remap> <drover-attempts-check>" #'drover-remote-fanout-check
  "<remap> <drover-attempts-summarize>" #'drover-remote-fanout-summarize
  "<remap> <drover-attempts-keep>" #'drover-remote-fanout-keep
  "<remap> <drover-attempts-add>" #'drover-remote-fanout-add-here)

(define-derived-mode drover-remote-attempts-mode drover-attempts-mode "Drover attempts"
  "Compare the attempts another host runs for a task of this one, and keep one.
As `drover-attempts-mode', drawn as that host draws them, each key acting
there: \\[drover-attempts-open] opens an attempt's session, \\[drover-attempts-review] reviews its worktree,
\\[drover-attempts-diff] shows how another differs, \\[drover-attempts-check] runs the checks,
\\[drover-attempts-summarize] has its cheap model summarize them, \\[drover-attempts-keep] keeps one,
\\[drover-attempts-add] adds attempts, \\[revert-buffer] asks anew.

\\{drover-remote-attempts-mode-map}"
  :group 'drover
  (setq-local revert-buffer-function #'drover-remote-fanout-refresh)
  (setq-local drover-session-at-point-function #'drover-remote-fanout--session-at-point))

(provide 'drover-remote-fanout)
;;; drover-remote-fanout.el ends here
