;;; drover-attention-test.el --- Tests of the attention commands and mode  -*- lexical-binding: t; -*-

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

;;; Code:

(require 'drover-test-helpers)
(require 'drover-attention)
(require 'drover-keys)
(require 'drover-prompt)

(defmacro drover-attention-test-with (sessions &rest body)
  "Run BODY with the fake backend serving SESSIONS and the mode's state isolated.
The count's entry of the global status is removed before and after."
  (declare (indent 1) (debug t))
  `(drover-test-with-backend ,sessions
                             (let ((global-mode-string nil)
                                   ;; Readable glyphs, whatever the defaults.
                                   (opencode-session-status-icons '((waiting . "⚑") (failed . "✗") (done . "✓")
                                                           (retrying . "↻") (working . "◐") (idle . "·")))
                                   (drover-attention-mode nil)
                                   (drover-attention--sessions nil)
                                   (drover-attention--layout nil)
                                   (drover-attention--filter nil)
                                   (drover-attention--queue nil)
                                   (drover-attention--position 0)
                                   (drover-attention--depth 0)
                                   (post-command-hook nil)
                                   (drover-attention-statuses '(waiting failed done))
                                   (drover-attention-echo t)
                                   (last-command nil))
                               (global-status-remove 'drover)
                               (unwind-protect
                                   (progn ,@body)
                                 (when drover-attention-mode
                                   (drover-attention-mode -1))
                                 (global-status-remove 'drover)))))

(defmacro drover-attention-test-messages (&rest body)
  "Run BODY and return the messages it showed, oldest first."
  (declare (indent 0) (debug t))
  `(let ((messages nil))
     (cl-letf (((symbol-function 'message)
                (lambda (format &rest arguments)
                  (when format
                    (push (apply #'format-message format arguments) messages)))))
       ,@body)
     (nreverse messages)))

(defun drover-attention-test-opened ()
  "Return the identifiers of the sessions opened, in order."
  (mapcar #'cadr (seq-filter (lambda (call) (eq (car call) :open))
                             (reverse drover-test-calls))))

(defun drover-attention-test-titled (id title &rest properties)
  "Return a fake session ID titled TITLE, with PROPERTIES."
  (apply #'drover-session-create :backend 'fake :id id :title title properties))

(defun drover-attention-test-press ()
  "Press `drover-next' again, where the previous press left the user."
  (drover-next))

(defun drover-attention-test-other-command ()
  "Run what the command loop runs after a command other than `drover-next'."
  (let ((this-command 'forward-char)
        (last-command-event ?f))
    (run-hooks 'post-command-hook)))

(defun drover-attention-test-count ()
  "Return the count as the global status shows it, (COUNT STATE), or nil when hidden."
  (when-let* ((entry (global-status-entry 'drover)))
    (list (plist-get entry :value) (plist-get entry :state))))

(defun drover-attention-test-help ()
  "Return the tooltip of the count, as hovering it shows it."
  (let ((help (plist-get (global-status-entry 'drover) :help)))
    (if (functionp help) (funcall help) help)))

(defun drover-attention-test-face-at (string text)
  "Return the face in STRING at the first occurrence of TEXT."
  (get-text-property (string-search text string) 'face string))

;;;; The count

(ert-deftest drover-attention-test-count-of-sessions-needing-you ()
  "One count of every session needing the user, in the state of the most urgent.
Its tooltip is made when shown, rather than at every change."
  (drover-attention-test-with (list (drover-test-session "w1" :status 'waiting :since 1.0)
                                    (drover-test-session "d1" :status 'done :since 2.0)
                                    (drover-test-session "w2" :status 'waiting :since 3.0)
                                    (drover-test-session "r" :status 'working)
                                    (drover-test-session "i" :status 'idle))
    (drover-attention-mode 1)
    (should (equal (drover-attention-test-count) '(3 waiting)))
    (should (equal (plist-get (global-status-entry 'drover) :icon) drover-attention-glyph))
    (should (eq (plist-get (global-status-entry 'drover) :help) #'drover-attention--help-echo))))

(ert-deftest drover-attention-test-count-takes-most-urgent-state ()
  "The count takes the state of the most urgent status among those it counts."
  (drover-attention-test-with (list (drover-test-session "d" :status 'done)
                                    (drover-test-session "f" :status 'failed))
    (drover-attention-mode 1)
    (should (equal (drover-attention-test-count) '(2 alert)))
    (setq drover-test-sessions (list (drover-test-session "d" :status 'done)))
    (drover-backend-changed 'fake)
    (drover-changed-now)
    (should (equal (drover-attention-test-count) '(1 waiting)))))

(ert-deftest drover-attention-test-states ()
  "A session waiting on a request or ended unseen waits on you; one failed is an alert.
Statuses counted only once added to `drover-attention-statuses': a turn
under way is busy, an idle session quiet."
  (pcase-dolist (`(,status . ,state) '((waiting . waiting) (done . waiting) (failed . alert)
                                      (working . busy) (retrying . busy) (idle . quiet)))
    (should (eq (drover-attention--state status) state))))

(ert-deftest drover-attention-test-count-follows-status-order ()
  "The most urgent status is the first of `drover-status-order'."
  (drover-attention-test-with (list (drover-test-session "d" :status 'done)
                                    (drover-test-session "f" :status 'failed))
    (drover-attention-mode 1)
    (should (equal (drover-attention-test-count) '(2 alert)))
    (let ((drover-status-order '(done failed waiting retrying working idle)))
      (drover-attention--update)
      (should (equal (drover-attention-test-count) '(2 waiting))))))

(ert-deftest drover-attention-test-count-honours-statuses ()
  (drover-attention-test-with (list (drover-test-session "d" :status 'done)
                                    (drover-test-session "w" :status 'waiting))
    (let ((drover-attention-statuses '(waiting)))
      (drover-attention-mode 1)
      (should (equal (drover-attention-test-count) '(1 waiting))))))

(ert-deftest drover-attention-test-count-leaves-out-finished ()
  "A session whose brief says its work is finished leaves the count.
One ended without a brief counts, as does one whose brief names what is
left to the user, or one that waits or failed, whatever its brief."
  (drover-attention-test-with (list (drover-test-session "finished" :status 'done :brief "Done: pushed, tests pass")
                                    (drover-test-session "asks" :status 'done :brief "Asks to approve the push")
                                    (drover-test-session "untold" :status 'done)
                                    (drover-test-session "waits" :status 'waiting :brief "Done: merged"))
    (drover-attention-mode 1)
    (should (equal (drover-attention-test-count) '(3 waiting)))
    (should-not (string-search "finished" (drover-attention-test-help)))
    ;; Its brief comes after its turn ended, and it leaves then.
    (setf (drover-session-brief (seq-find (lambda (session) (equal (drover-session-id session) "untold"))
                                          drover-test-sessions))
          "Done: indexes rebuilt")
    (drover-backend-changed 'fake "untold")
    (drover-changed-now)
    (should (equal (drover-attention-test-count) '(2 waiting)))))

(ert-deftest drover-attention-test-finished-stays-listed-and-told ()
  "A finished session stays among the sessions, its status and round kept.
A user who chose to be told of it is told of its end."
  (drover-attention-test-with (list (drover-test-session "finished" :status 'done :brief "Done: pushed"))
    (let ((session (car (drover-surfaced-sessions))))
      (should (eq (drover-session-status session) 'done))
      (should (drover-session-finished-p session))
      (should (drover-index-needing (drover-session-key session)))
      (should (equal (mapcar #'drover-session-id (drover-attention--round-sessions)) '("finished"))))))

(ert-deftest drover-attention-test-count-hidden-when-none ()
  "With no session needing the user, the count hides."
  (drover-attention-test-with (list (drover-test-session "r" :status 'working)
                                    (drover-test-session "i" :status 'idle))
    (drover-attention-mode 1)
    (should-not (drover-attention-test-count))))

(ert-deftest drover-attention-test-redraws-mode-lines-on-change-only ()
  "Mode lines are drawn again when the count or its state changes, and only then.
Sessions change many times a second while they work, mostly leaving the
count as it was; forcing every mode line costs tens of milliseconds.
The global status draws them, so it is on here."
  (drover-attention-test-with (list (drover-test-session "w" :status 'waiting :since 1.0)
                                    (drover-test-session "r" :status 'working :updated 1.0))
    (let ((format (default-value 'mode-line-format))
          (misc-info (default-value 'mode-line-misc-info)))
      (unwind-protect
          (progn
            (global-status-mode 1)
            (drover-attention-mode 1)
            (let ((forced nil))
              (cl-letf (((symbol-function 'force-mode-line-update)
                         (lambda (&optional all) (push all forced))))
                (cl-flet ((change (id function)
                            (setq forced nil)
                            (funcall function (seq-find (lambda (session) (equal (drover-session-id session) id))
                                                        drover-test-sessions))
                            (drover-backend-changed 'fake id)
                            (drover-changed-now)))
                  ;; A working session's step: the count stays, nothing is forced.
                  (change "r" (lambda (session) (setf (drover-session-updated session) 2.0)))
                  (should-not forced)
                  ;; The session waiting longer: the same count, in the same state.
                  (change "w" (lambda (session) (setf (drover-session-since session) 0.5)))
                  (should-not forced)
                  ;; Its turn ending unseen: one more, every mode line drawn again.
                  (change "r" (lambda (session) (setf (drover-session-status session) 'done)))
                  (should (equal forced '(t)))
                  (should (equal (drover-attention-test-count) '(2 waiting)))
                  ;; Another status, the count the same, but in another state.
                  (change "w" (lambda (session) (setf (drover-session-status session) 'failed)))
                  (should (equal forced '(t)))
                  (should (equal (drover-attention-test-count) '(2 alert)))
                  ;; Nothing needing the user any more: the count goes.
                  (setq drover-test-sessions nil)
                  (setq forced nil)
                  (drover-backend-changed 'fake)
                  (drover-changed-now)
                  (should (equal forced '(t)))
                  (should-not (drover-attention-test-count))
                  ;; And nothing again: nothing to draw.
                  (setq forced nil)
                  (drover-backend-changed 'fake)
                  (drover-changed-now)
                  (should-not forced)))))
        (global-status-mode -1)
        (set-default 'mode-line-format format)
        (set-default 'mode-line-misc-info misc-info)))))

(ert-deftest drover-attention-test-count-follows-subagent-mode ()
  "The count is that of what lists show, and of every subagent waiting for the user.
Those in a tree the filter keeps, whatever the subagent mode."
  (drover-attention-test-with (list (drover-test-session "root" :status 'working)
                                    (drover-test-session "ended" :parent "root" :status 'done)
                                    (drover-test-session "broke" :parent "root" :status 'failed)
                                    (drover-test-session "asking" :parent "root" :status 'waiting)
                                    (drover-test-session "alone" :status 'done))
    (drover-attention-mode 1)
    ;; Active subagents: those whose turn ended hide, so do not count.
    (should (equal (drover-attention-test-count) '(2 waiting)))
    ;; All: those whose turn ended show, and need nothing of the user.
    (drover-set-show-subagents 'all)
    (should (equal (drover-attention-test-count) '(2 waiting)))
    ;; None: the subagent waiting for the user still counts.
    (drover-set-show-subagents 'none)
    (should (equal (drover-attention-test-count) '(2 waiting)))
    (let ((help (drover-attention-test-help)))
      (should (string-match-p "Session asking" help))
      (should-not (string-match-p "Session ended\\|Session broke" help)))
    ;; The filter narrows the count as it narrows lists.
    (drover-set-filter :project "elsewhere")
    (should-not (drover-attention-test-count))
    (drover-set-filter :project nil)
    (should (equal (drover-attention-test-count) '(2 waiting)))))

(ert-deftest drover-attention-test-orphans-follow-subagent-mode ()
  "A subagent whose parent is not listed counts as any subagent does.
So it does as the count is made anew, and as it follows a change."
  (drover-attention-test-with (list (drover-test-session "alone" :status 'done)
                                    (drover-test-session "ended" :parent "archived" :status 'done))
    (drover-attention-mode 1)
    (should (equal (drover-attention-test-count) '(1 waiting)))
    (setq drover-test-sessions (list (drover-test-session "alone" :status 'done)
                                     (drover-test-session "ended" :parent "archived" :status 'failed)))
    (drover-backend-changed 'fake "ended")
    (drover-changed-now)
    (should (equal (drover-attention-test-count) '(1 waiting)))
    ;; Shown, a subagent whose turn ended needs nothing still.
    (drover-set-show-subagents 'all)
    (should (equal (drover-attention-test-count) '(1 waiting)))))

(ert-deftest drover-attention-test-help-echo-lists-sessions ()
  "The tooltip lists the sessions in the order `drover-next' visits them."
  (let ((now (float-time)))
    (drover-attention-test-with (list (drover-test-session "w" :status 'waiting :since 1.0
                                                           :project "drover" :branch "main"
                                                           :requests '((:kind permission :summary "bash: make")))
                                      (drover-test-session "d" :status 'done :since 2.0)
                                      (drover-test-session "e" :status 'done :since 3.0
                                                           :cache-expires (+ now 250) :cache-ttl 300)
                                      (drover-test-session "i" :status 'idle))
      (drover-attention-mode 1)
      (let ((help (drover-attention-test-help)))
        (should (equal (substring-no-properties help)
                       (concat "Sessions that need you, in the order of `drover-next':\n"
                               "  ✓ Session e  cache 4m\n"
                               "  ⚑ Session w  drover:main  permit: bash: make\n"
                               "  ✓ Session d\n"
                               "\n"
                               "mouse-1: visit open buffers first, then closed sessions\n"
                               "  Each tier: live caches, then list order\n"
                               "mouse-3: choose a session")))
        (should (eq (drover-attention-test-face-at help "cache 4m") 'drover-dim))))))

(ert-deftest drover-attention-test-help-echo-bounded ()
  "The tooltip names `drover-attention--help-sessions' sessions, and how many more."
  (drover-attention-test-with (mapcar (lambda (index)
                                        (drover-test-session (format "d%02d" index) :status 'done
                                                             :since (float index)))
                                      (number-sequence 1 25))
    (drover-attention-mode 1)
    (let ((help (drover-attention-test-help)))
      (should (string-match-p "Session d20\n  … and 5 more\n" help))
      (should-not (string-match-p "Session d21" help)))))

(ert-deftest drover-attention-test-entry-clicks ()
  "mouse-1 on the count runs `drover-next', mouse-3 chooses a session."
  (drover-attention-test-with nil
    (let ((define (symbol-function 'global-status-define))
          (defined nil))
      (cl-letf (((symbol-function 'global-status-define)
                 (lambda (&rest arguments) (push arguments defined) (apply define arguments))))
        (drover-attention-mode 1))
      (should (equal (car defined) `(drover :icon ,drover-attention-glyph :order 60
                                            :mouse-1 drover-next :mouse-3 drover-select))))))

(ert-deftest drover-attention-test-default-glyph ()
  "The default icon is the robot emoji, which the global status draws in colour."
  (let ((glyph (eval (car (get 'drover-attention-glyph 'standard-value)) t)))
    (should (equal glyph "\U0001F916"))
    (unwind-protect
        (should (global-status-define 'drover-attention-test-glyph :icon glyph))
      (global-status-remove 'drover-attention-test-glyph))
    (should-not (rassoc glyph (eval (car (get 'opencode-subagent-icons 'standard-value)) t)))))

(ert-deftest drover-attention-test-glyph-set-shows-at-once ()
  "Setting the icon while the mode is on shows it; one the global status refuses changes nothing."
  (drover-attention-test-with (list (drover-test-session "w" :status 'waiting))
    (drover-attention-mode 1)
    (let ((glyph drover-attention-glyph)
          (set (get 'drover-attention-glyph 'custom-set)))
      (unwind-protect
          (progn
            (funcall set 'drover-attention-glyph "\U0001F6F8")
            (should (equal drover-attention-glyph "\U0001F6F8"))
            (should (equal (plist-get (global-status-entry 'drover) :icon) "\U0001F6F8"))
            ;; A symbol drawn as a text glyph: refused, the icon as it was.
            (should-error (funcall set 'drover-attention-glyph "☺"))
            (should (equal drover-attention-glyph "\U0001F6F8"))
            (should (equal (plist-get (global-status-entry 'drover) :icon) "\U0001F6F8")))
        (set-default 'drover-attention-glyph glyph)))))

(ert-deftest drover-attention-test-updates-on-change ()
  (drover-attention-test-with (list (drover-test-session "w" :status 'waiting))
    (drover-attention-mode 1)
    (should (equal (drover-attention-test-count) '(1 waiting)))
    (setq drover-test-sessions (list (drover-test-session "w" :status 'waiting)
                                     (drover-test-session "f" :status 'failed)))
    ;; Nothing changes until backends report it.
    (should (equal (drover-attention-test-count) '(1 waiting)))
    (drover-backend-changed 'fake "f")
    (drover-changed-now)
    ;; Waiting ranks before failed in `drover-status-order'.
    (should (equal (drover-attention-test-count) '(2 waiting)))
    (setq drover-test-sessions (list (drover-test-session "w" :status 'idle)))
    (drover-backend-changed 'fake "w")
    (drover-backend-changed 'fake "f")
    (drover-changed-now)
    (should-not (drover-attention-test-count))))

(ert-deftest drover-attention-test-leaves-global-mode-string ()
  "The count goes to the global status: `global-mode-string' stays as it was."
  (drover-attention-test-with (list (drover-test-session "w" :status 'waiting))
    (dolist (value '(nil "[clock]" ("" display-time-string)))
      (setq global-mode-string (copy-tree value))
      (drover-attention-mode 1)
      (should (equal (drover-attention-test-count) '(1 waiting)))
      (should (equal global-mode-string value))
      (drover-attention-mode -1)
      (should (equal global-mode-string value)))))

(ert-deftest drover-attention-test-reload-over-mode-string-count ()
  "Reloaded over a drover that showed the count in `global-mode-string', it moves it.
The older count leaves `global-mode-string', which the global status
hides, its font hooks go, and the count shows as an entry."
  (drover-attention-test-with (list (drover-test-session "w" :status 'waiting))
    (drover-attention-mode 1)
    (global-status-remove 'drover)
    (setq global-mode-string (list "" 'drover-attention-mode-line))
    (let ((after-setting-font-hook nil)
          (enable-theme-functions nil))
      (unwind-protect
          (progn
            (defalias 'drover-attention--fonts-changed #'ignore)
            (add-hook 'after-setting-font-hook #'drover-attention--fonts-changed)
            (add-hook 'enable-theme-functions #'drover-attention--fonts-changed)
            (load "drover-attention" nil t)
            (should (equal global-mode-string '("")))
            (should-not after-setting-font-hook)
            (should-not enable-theme-functions)
            (should (equal (drover-attention-test-count) '(1 waiting))))
        (fmakunbound 'drover-attention--fonts-changed)))))

;;;; Enabling and disabling

(ert-deftest drover-attention-test-mode-hooks ()
  (drover-attention-test-with nil
    (drover-attention-mode 1)
    (should (memq #'drover-attention--changed drover-changed-hook))
    (drover-attention-mode 1)
    (drover-attention-mode -1)
    (should-not (memq #'drover-attention--changed drover-changed-hook))))

(ert-deftest drover-attention-test-disable-clears-state ()
  (drover-attention-test-with (list (drover-test-session "w" :status 'waiting))
    (drover-attention-mode 1)
    (drover-next)
    (should (drover-attention-test-count))
    (should drover-attention--queue)
    (should (memq #'drover-attention--after-command post-command-hook))
    (drover-attention-mode -1)
    ;; The entry is gone, not hidden: nothing can show it.
    (should-not (global-status-entry 'drover))
    (should-error (global-status-set 'drover 1 'quiet))
    (should-not drover-attention--queue)
    (should-not (memq #'drover-attention--after-command post-command-hook))
    ;; Changes no longer touch the global status.
    (drover-backend-changed 'fake)
    (drover-changed-now)
    (should-not (global-status-entry 'drover))))

(ert-deftest drover-attention-test-enable-starts-backends ()
  (drover-attention-test-with nil
    (drover-attention-mode 1)
    (should (equal drover-test-calls '((:start nil))))))

(ert-deftest drover-attention-test-starts-later-backends ()
  (drover-attention-test-with nil
    (drover-attention-mode 1)
    (let ((started nil))
      (drover-register-backend 'late :label "Late" :sessions #'ignore
                               :start (lambda () (setq started t)))
      (drover-changed-now)
      (should started))))

(ert-deftest drover-attention-test-unload-function-disables ()
  (drover-attention-test-with nil
    (drover-attention-mode 1)
    (should-not (drover-attention-unload-function))
    (should-not drover-attention-mode)
    (should-not (global-status-entry 'drover))))

;;;; Visiting the next session

(defun drover-attention-test-sessions ()
  "Return sessions in a known round: w, f, d1, d2, which need the user, then i.
i is idle; r, working, is never visited."
  (list (drover-test-session "i" :status 'idle :updated 100.0)
        (drover-test-session "d2" :status 'done :since 40.0)
        (drover-test-session "w" :status 'waiting :since 50.0)
        (drover-test-session "r" :status 'working :since 10.0)
        (drover-test-session "d1" :status 'done :since 30.0)
        (drover-test-session "f" :status 'failed :since 60.0)))

(ert-deftest drover-attention-test-next-most-urgent ()
  (drover-attention-test-with (drover-attention-test-sessions)
    (drover-next)
    (should (equal drover-test-calls '((:open "w" nil))))))

(ert-deftest drover-attention-test-next-visits-what-it-counts ()
  "The sessions visited are those counted: hidden subagents are not, but asking ones."
  (drover-attention-test-with (list (drover-test-session "root" :status 'working)
                                    (drover-test-session "ended" :parent "root" :status 'done :since 1.0)
                                    (drover-test-session "asking" :parent "root" :status 'waiting :since 2.0)
                                    (drover-test-session "alone" :status 'done :since 3.0))
    (let ((drover-show-subagents 'none))
      (drover-next)
      (drover-attention-test-press)
      (drover-attention-test-press))
    ;; The subagent through its parent, which answers it.
    (should (equal (drover-attention-test-opened) '("root" "alone" "root")))))

(ert-deftest drover-attention-test-next-cycles-and-wraps ()
  "Each press visits the next of the queue, the first again after the last."
  (drover-attention-test-with (drover-attention-test-sessions)
    (should (equal (drover-attention-test-messages
                     (drover-next)
                     (dotimes (_ 6)
                       (drover-attention-test-press)))
                   '("1/5" "2/5" "3/5" "4/5" "5/5" "1/5" "2/5")))
    (should (equal (drover-attention-test-opened) '("w" "f" "d1" "d2" "i" "w" "f")))))

(ert-deftest drover-attention-test-next-keeps-first-order ()
  "Sessions changing during a round leave its queue as it was, after the last too."
  (drover-attention-test-with (drover-attention-test-sessions)
    (drover-next)
    ;; Visiting reads the session, and another one now waits longest.
    (setq drover-test-sessions
          (list (drover-test-session "w" :status 'idle)
                (drover-test-session "d2" :status 'waiting :since 1.0)
                (drover-test-session "d1" :status 'done :since 30.0)
                (drover-test-session "f" :status 'failed :since 60.0)))
    (drover-backend-changed 'fake)
    (drover-changed-now)
    (dotimes (_ 4)
      (drover-attention-test-press))
    ;; w no longer needs the user, but is still the round's first; i,
    ;; gone, is passed over.
    (should (equal (drover-attention-test-opened) '("w" "f" "d1" "d2" "w")))
    (should (equal drover-attention--queue
                   '((fake . "w") (fake . "f") (fake . "d1") (fake . "d2") (fake . "i"))))))

(ert-deftest drover-attention-test-next-newcomers-wait ()
  "Sessions coming to need the user during a round wait for the next one."
  (drover-attention-test-with (drover-attention-test-sessions)
    (should (equal (drover-attention-test-messages (drover-next)) '("1/5")))
    (setq drover-test-sessions
          (append drover-test-sessions
                  (list (drover-test-session "m" :status 'done :since 5.0)
                        (drover-test-session "n" :status 'waiting :since 70.0))))
    (drover-backend-changed 'fake)
    (drover-changed-now)
    (should (equal (drover-attention-test-messages
                     (dotimes (_ 5)
                       (drover-attention-test-press)))
                   '("2/5" "3/5" "4/5" "5/5" "1/5")))
    (should (equal (drover-attention-test-opened) '("w" "f" "d1" "d2" "i" "w")))
    ;; Another command ends the round: the next press lines them up anew.
    (drover-attention-test-other-command)
    (should (equal (drover-attention-test-messages (drover-attention-test-press)) '("1/7")))
    (should (equal (car (last (drover-attention-test-opened))) "w"))
    (drover-attention-test-press)
    (should (equal (car (last (drover-attention-test-opened))) "n"))))

(ert-deftest drover-attention-test-next-skips-gone-sessions ()
  "A session of the queue gone is passed over silently, the place told counting it."
  (drover-attention-test-with (drover-attention-test-sessions)
    (drover-next)
    (drover-test-serve (seq-remove (lambda (session)
                                     (equal (drover-session-id session) "f"))
                                   drover-test-sessions))
    (should (equal (drover-attention-test-messages (drover-attention-test-press)) '("3/5")))
    (should (equal (drover-attention-test-opened) '("w" "d1")))
    ;; And as the round comes round again.
    (dotimes (_ 3)
      (drover-attention-test-press))
    (should (equal (drover-attention-test-opened) '("w" "d1" "d2" "i" "w")))))

(ert-deftest drover-attention-test-next-opens-fresh-records ()
  (drover-attention-test-with (drover-attention-test-sessions)
    (drover-next)
    (let ((opened nil))
      (drover-test-serve (list (drover-test-session "w" :status 'waiting)
                               (drover-attention-test-titled "f" "Renamed" :status 'idle)))
      (cl-letf (((symbol-function 'drover-open) (lambda (session &rest _) (setq opened session))))
        (drover-attention-test-press))
      (should (equal (drover-session-title opened) "Renamed")))))

(ert-deftest drover-attention-test-next-restarts-after-other-command ()
  "Another command between presses ends the round; the next press begins anew."
  (drover-attention-test-with (drover-attention-test-sessions)
    (drover-next)
    (drover-attention-test-press)
    (should (memq #'drover-attention--after-command post-command-hook))
    (drover-test-serve
     (list (drover-test-session "d1" :status 'done :since 30.0)
           (drover-test-session "f" :status 'failed :since 60.0)))
    (drover-attention-test-other-command)
    (should-not drover-attention--queue)
    ;; No round, nothing runs after commands.
    (should-not (memq #'drover-attention--after-command post-command-hook))
    (drover-next)
    (should (equal (drover-attention-test-opened) '("w" "f" "f")))
    (should (equal drover-attention--queue '((fake . "f") (fake . "d1"))))))

(ert-deftest drover-attention-test-next-round-gone ()
  "Every session of the round gone, the next press lines sessions up anew."
  (drover-attention-test-with (list (drover-test-session "a" :status 'waiting))
    (drover-next)
    (drover-test-serve (list (drover-test-session "b" :status 'done)))
    (should (equal (drover-attention-test-messages (drover-attention-test-press)) '("1/1")))
    (should (equal (drover-attention-test-opened) '("a" "b")))
    (should (equal drover-attention--queue '((fake . "b"))))))

(ert-deftest drover-attention-test-next-single-session-wraps ()
  (drover-attention-test-with (list (drover-test-session "a" :status 'waiting))
    (drover-next)
    (drover-attention-test-press)
    (should (equal (drover-attention-test-opened) '("a" "a")))))

(ert-deftest drover-attention-test-next-nothing-to-do ()
  "With every session in the middle of a turn, nothing is visited, and the echo says so.
Not even a session whose cache lives, nor an idle subagent."
  (drover-attention-test-with (list (drover-test-session "r" :status 'working
                                                         :cache-expires (+ (float-time) 60) :cache-ttl 300)
                                    (drover-test-session "t" :status 'retrying)
                                    (drover-test-session "s" :parent "r" :status 'idle))
    (let* ((drover-show-subagents 'all)
           (messages (drover-attention-test-messages (drover-next))))
      (should (equal messages '("No session to visit")))
      (should-not drover-test-calls)
      (should-not drover-attention--queue)
      (should-not (memq #'drover-attention--after-command post-command-hook))
      (should (equal (drover-attention-test-messages (drover-attention-test-press))
                     '("No session to visit")))
      (should-not drover-test-calls))))

(ert-deftest drover-attention-test-next-goes-on-to-idle ()
  "Once no session needs the user, a press visits the idle ones, as lists draw them."
  (drover-attention-test-with (list (drover-test-session "r" :status 'working)
                                    (drover-test-session "i1" :status 'idle :updated 10.0)
                                    (drover-test-session "i2" :status 'idle :updated 20.0))
    (let ((drover-group-by nil)
          (drover-sort-by 'updated)
          (drover-sort-descending t))
      (should (equal (drover-attention-test-messages
                       (drover-next)
                       (drover-attention-test-press)
                       (drover-attention-test-press))
                     '("1/2" "2/2" "1/2")))
      (should (equal (drover-attention-test-opened) '("i2" "i1" "i2"))))))

(ert-deftest drover-attention-test-next-attention-list-order ()
  "Sessions needing the user rank no higher than idle ones: lists' order decides.
Sorted by last activity, an idle session active since comes before
sessions done or waiting; grouped by status, these come first, as
lists draw them."
  (drover-attention-test-with (list (drover-test-session "d" :status 'done :since 30.0 :updated 30.0)
                                    (drover-test-session "i" :status 'idle :updated 90.0)
                                    (drover-test-session "w" :status 'waiting :since 50.0 :updated 50.0)
                                    (drover-test-session "o" :status 'idle :updated 10.0))
    (pcase-dolist (`(,grouping ,sort ,descending ,expected)
                   '((nil updated t ("i" "w" "d" "o"))
                     (status urgency nil ("w" "d" "i" "o"))))
      (let ((drover-group-by grouping)
            (drover-sort-by sort)
            (drover-sort-descending descending))
        (should (equal (list grouping (drover-attention-test-ids
                                       (drover-visit-order (drover-attention--round-sessions))))
                       (list grouping expected)))))))

(ert-deftest drover-attention-test-next-echoes-position ()
  (drover-attention-test-with (list (drover-test-session "w" :status 'waiting :since 1.0
                                                         :requests '((:kind question :summary "Which?")))
                                    (drover-test-session "d" :status 'done :since 2.0))
    (should (equal (drover-attention-test-messages
                     (drover-next)
                     (drover-attention-test-press))
                   '("1/2" "2/2")))
    (let ((drover-attention-echo nil))
      (should-not (drover-attention-test-messages (drover-attention-test-press))))))

(ert-deftest drover-attention-test-next-uses-selected-window ()
  (drover-attention-test-with (list (drover-test-session "w" :status 'waiting))
    (drover-next)
    (should (equal drover-test-calls '((:open "w" nil))))))

(ert-deftest drover-attention-test-chains ()
  "What goes on with a round: the command, the menu, Transient, and no intent."
  (dolist (command '(drover-next drover-dispatch transient-quit-one transient-undefined transient-noop))
    (should (drover-attention--chains-p command ?j)))
  ;; A mouse button pressed, whose release runs the click's command.
  (should (drover-attention--chains-p 'mouse-drag-mode-line '(down-mouse-1 nil)))
  (should (drover-attention--chains-p 'mouse-drag-region '(down-mouse-1 nil)))
  (dolist (event '((mouse-movement nil) (switch-frame nil) (select-window nil) (focus-in nil)))
    (should (drover-attention--chains-p 'whatever event)))
  ;; Anything else, a click included.
  (dolist (command '(forward-char self-insert-command undo drover-list drover-select transient-mark-mode))
    (should-not (drover-attention--chains-p command ?x)))
  (should-not (drover-attention--chains-p 'mouse-set-point '(mouse-1 nil)))
  ;; No command, as the command loop runs the hook as it starts.
  (should (drover-attention--chains-p nil nil)))

;;;; Visiting through keys

(defvar drover-attention-test-shown nil
  "Sessions of the backend `shown', whose :open shows each in a buffer.")

(defun drover-attention-test-shown-buffer (id)
  "Return the buffer the backend `shown' shows session ID in."
  (get-buffer-create (format "*drover-attention-test %s*" id)))

(defun drover-attention-test-shown-session (id &rest properties)
  "Return a session ID of the backend `shown', ended unseen, with PROPERTIES."
  (apply #'drover-session-create :backend 'shown :id id :title (concat "Session " id)
         (append properties '(:status done))))

(defun drover-attention-test-show (session &rest _)
  "Show SESSION in its buffer in the selected window, as a backend's :open.
The buffer tells SESSION as its session at point, as a session's buffer
does; nothing marks it seen, as for a session of another host."
  (let ((id (drover-session-id session)))
    (push (list :open id nil) drover-test-calls)
    (with-current-buffer (drover-attention-test-shown-buffer id)
      (setq-local drover-session-at-point-function
                  (lambda () (seq-find (lambda (session) (equal (drover-session-id session) id))
                                       drover-attention-test-shown))))
    (set-window-buffer (selected-window) (drover-attention-test-shown-buffer id))))

(defun drover-attention-test-spec-id (spec)
  "Return the identifier of SPEC, an identifier or (ID . PROPERTIES)."
  (if (consp spec) (car spec) spec))

(defmacro drover-attention-test-with-keys (ids &rest body)
  "Run BODY with sessions IDS of the backend `shown', which needs you each.
Each of IDS is an identifier, or (ID . PROPERTIES) for a session of
other properties than having ended unseen.  <f19> opens
`drover-dispatch', where j runs `drover-next', as Caps Lock does; <f18>
runs `drover-next' itself, and <f17> another command."
  (declare (indent 1) (debug t))
  `(drover-attention-test-with nil
     (let ((drover-attention-test-shown
            (seq-map-indexed (lambda (spec index)
                               (apply #'drover-attention-test-shown-session
                                      (drover-attention-test-spec-id spec)
                                      (append (and (consp spec) (cdr spec))
                                              (list :since (float (1+ index))))))
                             ,ids))
           (map (make-sparse-keymap))
           (window-buffer (window-buffer (selected-window))))
       (drover-test-register-simple 'shown (lambda () drover-attention-test-shown)
                                    :open #'drover-attention-test-show
                                    :buffer (lambda (session)
                                              (get-buffer (format "*drover-attention-test %s*"
                                                                  (drover-session-id session)))))
       (drover-backend-changed 'shown)
       (drover-changed-now)
       (keymap-set map "<f19>" #'drover-dispatch)
       (keymap-set map "<f18>" #'drover-next)
       (keymap-set map "<f17>" #'end-of-buffer)
       (unwind-protect
           (let ((overriding-local-map map))
             ,@body)
         (set-window-buffer (selected-window) window-buffer)
         (dolist (spec ,ids)
           (kill-buffer (drover-attention-test-shown-buffer (drover-attention-test-spec-id spec))))))))

(defun drover-attention-test-keys (keys)
  "Type KEYS, as `kbd' reads them, through the command loop."
  (execute-kbd-macro (kbd keys)))

(defun drover-attention-test-reshow (sessions)
  "Have the backend `shown' serve SESSIONS from now on."
  (setq drover-attention-test-shown sessions)
  (drover-backend-changed 'shown)
  (drover-changed-now))

(ert-deftest drover-attention-test-keys-through-menu ()
  "Through the menu, each press visits the next session, though none is marked seen."
  (drover-attention-test-with-keys '("a" "b" "c")
    (should (equal (remove "" (drover-attention-test-messages
                                (dotimes (_ 3)
                                  (drover-attention-test-keys "<f19> j"))))
                   '("1/3" "2/3" "3/3")))
    (should (equal (drover-attention-test-opened) '("a" "b" "c")))
    (should (eq (window-buffer (selected-window)) (drover-attention-test-shown-buffer "c")))
    ;; After the last, the first again.
    (drover-attention-test-keys "<f19> j")
    (drover-attention-test-keys "<f19> j")
    (should (equal (drover-attention-test-opened) '("a" "b" "c" "a" "b")))))

(ert-deftest drover-attention-test-keys-direct-binding ()
  (drover-attention-test-with-keys '("a" "b" "c")
    (drover-attention-test-keys "<f18> <f18> <f18> <f18>")
    (should (equal (drover-attention-test-opened) '("a" "b" "c" "a")))))

(ert-deftest drover-attention-test-keys-menu-and-binding-mixed ()
  "The menu and a key of its own go on with the same round, in either order."
  (drover-attention-test-with-keys '("a" "b" "c")
    (drover-attention-test-keys "<f19> j <f18> <f19> j")
    (should (equal (drover-attention-test-opened) '("a" "b" "c"))))
  (drover-attention-test-with-keys '("a" "b" "c")
    (drover-attention-test-keys "<f18> <f19> j <f18>")
    (should (equal (drover-attention-test-opened) '("a" "b" "c")))))

(ert-deftest drover-attention-test-keys-other-command-ends-round ()
  "Any other command between presses ends the round, from the menu or a key."
  (dolist (keys '("<f19> j" "<f18>"))
    (drover-attention-test-with-keys '("a" "b" "c")
      (drover-attention-test-keys (concat keys " " keys))
      (should (equal (drover-attention-test-opened) '("a" "b")))
      (drover-attention-test-keys "<f17>")
      (should-not drover-attention--queue)
      (should-not (memq #'drover-attention--after-command post-command-hook))
      (should (equal (remove "" (drover-attention-test-messages (drover-attention-test-keys keys)))
                     '("1/3")))
      (should (equal (list keys (drover-attention-test-opened)) (list keys '("a" "b" "a")))))))

(ert-deftest drover-attention-test-keys-menu-machinery-chains ()
  "The menu opened and closed, or refusing a key, leaves the round going."
  (drover-attention-test-with-keys '("a" "b" "c")
    ;; Opened and closed without pressing j.
    (drover-attention-test-keys "<f19> j <f19> C-g <f19> j")
    (should (equal (drover-attention-test-opened) '("a" "b")))
    ;; A key the menu does not bind, which it refuses, staying open.
    (drover-attention-test-keys "<f19> <f16> j")
    (should (equal (drover-attention-test-opened) '("a" "b" "c")))))

(defun drover-attention-test-extended-command ()
  "Run a command as M-x does: read its name in a recursive edit, then run it.
In batch, a minibuffer reads standard input; a recursive edit runs the
commands typed in it as a minibuffer does, one level deeper."
  (interactive)
  (let ((buffer (get-buffer-create " *drover-attention-test command name*")))
    (with-current-buffer buffer
      (erase-buffer))
    (save-window-excursion
      (set-window-buffer (selected-window) buffer)
      (with-current-buffer buffer
        (recursive-edit)))
    (let ((suggest-key-bindings nil)
          (extended-command-suggest-shorter nil))
      (execute-extended-command nil (with-current-buffer buffer (string-trim (buffer-string)))))))

(ert-deftest drover-attention-test-keys-extended-command ()
  "M-x drover-next goes on with the round; M-x of another command ends it.
The commands typing the name are M-x's, judged as it ends."
  (drover-attention-test-with-keys '("a" "b" "c")
    (keymap-set map "<f15>" #'drover-attention-test-extended-command)
    (drover-attention-test-keys "<f18> <f15> d r o v e r - n e x t C-M-c")
    (should (equal (drover-attention-test-opened) '("a" "b")))
    (should drover-attention--queue)
    (drover-attention-test-keys "<f15> e n d - o f - b u f f e r C-M-c")
    (should-not drover-attention--queue)
    (drover-attention-test-keys "<f18>")
    (should (equal (drover-attention-test-opened) '("a" "b" "a")))))

(ert-deftest drover-attention-test-keys-mouse-click ()
  "A click runs a command on its release: the press does not end the round."
  (drover-attention-test-with-keys '("a" "b" "c")
    (keymap-set map "<down-mouse-1>" #'end-of-buffer)
    (keymap-set map "<mouse-1>" #'drover-next)
    (keymap-set map "<down-mouse-3>" #'end-of-buffer)
    (keymap-set map "<mouse-3>" #'end-of-buffer)
    (cl-flet ((click (button)
                (let ((position (posn-at-point (point-min))))
                  (execute-kbd-macro (vector (list (intern (format "down-mouse-%d" button)) position)
                                             (list (intern (format "mouse-%d" button)) position))))))
      (click 1)
      (click 1)
      (should (equal (drover-attention-test-opened) '("a" "b")))
      ;; Another click's release is another command.
      (click 3)
      (click 1)
      (should (equal (drover-attention-test-opened) '("a" "b" "a"))))))

(ert-deftest drover-attention-test-keys-first-press-on-shown ()
  "A round begins with its second session when the first shows already."
  (dolist (keys '("<f19> j" "<f18>"))
    (drover-attention-test-with-keys '("a" "b" "c")
      (set-window-buffer (selected-window) (drover-attention-test-shown-buffer "a"))
      ;; The menu clears the echo area as it opens and closes.
      (should (equal (list keys (remove "" (drover-attention-test-messages (drover-attention-test-keys keys))))
                     (list keys '("2/3"))))
      (should (equal (drover-attention-test-opened) '("b")))
      (drover-attention-test-keys (concat keys " " keys))
      (should (equal (list keys (drover-attention-test-opened)) (list keys '("b" "c" "a"))))))
  ;; Alone, it is visited again.
  (drover-attention-test-with-keys '("a")
    (drover-attention-test-keys "<f19> j <f19> j")
    (should (equal (drover-attention-test-opened) '("a" "a")))))

(ert-deftest drover-attention-test-keys-first-press-on-shown-waiting ()
  "The first session shown is passed even when it waits for you."
  (drover-attention-test-with-keys '(("a" :status waiting
                                      :requests ((:kind permission :summary "Edit emacs.org")))
                                     "b")
    (set-window-buffer (selected-window) (drover-attention-test-shown-buffer "a"))
    (drover-attention-test-keys "<f18> <f18>")
    (should (equal (drover-attention-test-opened) '("b" "a")))))

(ert-deftest drover-attention-test-keys-first-press-on-shown-elsewhere ()
  "The first session shows only in the window sessions show in, as its own buffer."
  ;; Shown in another window: not where the round shows sessions.
  (drover-attention-test-with-keys '("a" "b")
    (let ((other (split-window (selected-window))))
      (unwind-protect
          (progn
            (set-window-buffer other (drover-attention-test-shown-buffer "a"))
            (drover-attention-test-keys "<f18>")
            (should (equal (drover-attention-test-opened) '("a"))))
        (delete-window other))))
  ;; A list's row of it is no view of it.
  (drover-attention-test-with-keys '("a" "b")
    (let ((list (get-buffer-create " *drover-attention-test list*")))
      (unwind-protect
          (progn
            (with-current-buffer list
              (setq-local drover-view-p t)
              (setq-local drover-session-at-point-function (lambda () (drover-find 'shown "a"))))
            (set-window-buffer (selected-window) list)
            (drover-attention-test-keys "<f18>")
            (should (equal (drover-attention-test-opened) '("a"))))
        (kill-buffer list))))
  ;; A buffer telling it as its own, as the view of a session of another host.
  (drover-attention-test-with-keys '("a" "b")
    (let ((view (get-buffer-create " *drover-attention-test view*")))
      (unwind-protect
          (progn
            (with-current-buffer view
              (setq-local drover-session-at-point-function (lambda () (drover-find 'shown "a"))))
            (set-window-buffer (selected-window) view)
            (drover-attention-test-keys "<f18>")
            (should (equal (drover-attention-test-opened) '("b"))))
        (kill-buffer view)))))


(ert-deftest drover-attention-test-keys-skips-gone ()
  (drover-attention-test-with-keys '("a" "b" "c")
    (drover-attention-test-keys "<f19> j")
    (drover-attention-test-reshow (seq-remove (lambda (session) (equal (drover-session-id session) "b"))
                                              drover-attention-test-shown))
    (drover-attention-test-keys "<f19> j")
    (should (equal (drover-attention-test-opened) '("a" "c")))))

(ert-deftest drover-attention-test-keys-events-leave-queue ()
  "Sessions changing during a round, coming or ceasing to need you, leave its queue."
  (let ((now (float-time)))
    (dolist (keys '("<f19> j" "<f18>"))
      (drover-attention-test-with-keys '(("a" :status waiting) "b" "c")
        (drover-attention-test-keys keys)
        ;; d comes to need you with a cache about to expire, a stops,
        ;; c's cache is renewed: none of it reorders the round.
        (drover-attention-test-reshow
         (list (drover-attention-test-shown-session "a" :status 'idle :since 1.0)
               (drover-attention-test-shown-session "b" :since 2.0)
               (drover-attention-test-shown-session "c" :since 3.0 :cache-expires (+ now 600)
                                                    :cache-ttl 3600)
               (drover-attention-test-shown-session "d" :since 9.0 :cache-expires (+ now 60)
                                                    :cache-ttl 300)))
        (should (equal (remove "" (drover-attention-test-messages
                                    (drover-attention-test-keys (string-join (make-list 3 keys) " "))))
                       '("2/3" "3/3" "1/3")))
        (should (equal (list keys (drover-attention-test-opened)) (list keys '("a" "b" "c" "a"))))
        ;; The next round puts d, still closed, after the open buffers.
        (drover-attention-test-keys (concat "<f17> " (string-join (make-list 4 keys) " ")))
        (should (equal (list keys (drover-attention-test-opened))
                       (list keys '("a" "b" "c" "a" "c" "b" "a" "d"))))
        (kill-buffer (drover-attention-test-shown-buffer "d"))))))

(ert-deftest drover-attention-test-keys-session-shown-late ()
  "A session its backend shows later is passed by the next press; showing ends nothing."
  (drover-attention-test-with-keys '("a" "b" "c")
    (let ((home (window-buffer (selected-window))))
      (cl-letf (((symbol-function 'drover-attention-test-show)
                 (lambda (session &rest _)
                   (push (list :open (drover-session-id session) nil) drover-test-calls))))
        (drover-attention-test-keys "<f19> j <f19> j")
        (should (equal (drover-attention-test-opened) '("a" "b")))
        (should (eq (window-buffer (selected-window)) home))
        ;; Its buffer shows once fetched, no command running: the round goes on.
        (set-window-buffer (selected-window) (drover-attention-test-shown-buffer "b"))
        (drover-attention-test-keys "<f18>")
        (should (equal (drover-attention-test-opened) '("a" "b" "c")))))))

(ert-deftest drover-attention-test-keys-open-fails ()
  "A session its backend fails to open is told on one line; the next press goes on."
  (drover-attention-test-with-keys '("a" "b")
    (cl-letf (((symbol-function 'drover-attention-test-show)
               (lambda (session &rest _)
                 (push (list :open (drover-session-id session) nil) drover-test-calls)
                 (error "Cannot open\n%s" (make-string 500000 ?x)))))
      (let ((messages (remove "" (drover-attention-test-messages
                                   (drover-attention-test-keys "<f19> j")
                                   (drover-attention-test-keys "<f18>")))))
        (should (= (length messages) 2))
        (should (string-prefix-p "1/2 Session a did not open: Cannot open" (car messages)))
        (should (string-prefix-p "2/2 Session b did not open: Cannot open" (cadr messages)))
        (should (seq-every-p (lambda (message)
                               (and (not (string-search "\n" message)) (< (length message) 400)))
                             messages))))
    (should (equal (drover-attention-test-opened) '("a" "b")))))

(ert-deftest drover-attention-test-keys-one-press-one-visit ()
  "One press visits one session and tells one place, from the menu or a key."
  (dolist (keys '("<f19> j" "<f18>"))
    (drover-attention-test-with-keys '("a" "b" "c")
      (should (equal (list keys (remove "" (drover-attention-test-messages (drover-attention-test-keys keys))))
                     (list keys '("1/3"))))
      (should (equal (drover-attention-test-opened) '("a")))
      (should (equal (list keys (remove "" (drover-attention-test-messages (drover-attention-test-keys keys))))
                     (list keys '("2/3"))))
      (should (equal (drover-attention-test-opened) '("a" "b"))))))

(ert-deftest drover-attention-test-keys-main-window ()
  "From a list beside the window where sessions show, sessions show there."
  (drover-attention-test-with-keys '("a" "b" "c")
    (let* ((main (selected-window))
           (side (split-window main))
           (list (get-buffer-create " *drover-attention-test list*")))
      (unwind-protect
          (progn
            (with-current-buffer list
              (setq-local drover-view-p t)
              (setq-local drover-main-window-function (lambda () main)))
            (set-window-buffer side list)
            (drover-attention-test-keys "<f19> j")
            (select-window side)
            (drover-attention-test-keys "<f19> j")
            (should (equal (drover-attention-test-opened) '("a" "b")))
            (should (eq (window-buffer main) (drover-attention-test-shown-buffer "b"))))
        (delete-window side)
        (kill-buffer list)))))

(defmacro drover-attention-test-with-prompt (&rest body)
  "Run BODY with `prompt' bound to a buffer of drover's prompt."
  (declare (indent 0) (debug t))
  `(let ((prompt (get-buffer-create "*drover-attention-test prompt*")))
     (unwind-protect
         (progn
           (with-current-buffer prompt
             (drover-prompt-mode 1))
           ,@body)
       (kill-buffer prompt))))

(defmacro drover-attention-test-with-side (buffer &rest body)
  "Run BODY with `side' bound to a side window showing BUFFER, deleted after."
  (declare (indent 1) (debug t))
  `(let ((side (display-buffer-in-side-window ,buffer '((side . bottom)))))
     (unwind-protect
         (progn ,@body)
       (when (window-live-p side)
         (delete-window side)))))

(ert-deftest drover-attention-test-keys-prompt-side-window ()
  "From the prompt's side window, sessions show in the window the user came from."
  (drover-attention-test-with-keys '("a" "b" "c")
    (drover-attention-test-with-prompt
      (let ((main (selected-window)))
        (drover-attention-test-keys "<f19> j")
        (drover-attention-test-with-side prompt
          (select-window side)
          (drover-attention-test-keys "<f19> j")
          (should (equal (drover-attention-test-opened) '("a" "b")))
          (should (eq (window-buffer main) (drover-attention-test-shown-buffer "b")))
          (should (eq (window-buffer side) prompt))
          ;; Through a key of its own alike.
          (select-window side)
          (drover-attention-test-keys "<f18>")
          (should (equal (drover-attention-test-opened) '("a" "b" "c")))
          (should (eq (window-buffer main) (drover-attention-test-shown-buffer "c"))))))))

(ert-deftest drover-attention-test-keys-first-press-on-shown-from-prompt ()
  "From the prompt's side window, the first session shown where sessions show is passed."
  (drover-attention-test-with-keys '("a" "b" "c")
    (drover-attention-test-with-prompt
      (let ((main (selected-window)))
        (set-window-buffer main (drover-attention-test-shown-buffer "a"))
        (drover-attention-test-with-side prompt
          (select-window side)
          (drover-attention-test-keys "<f18>")
          (should (equal (drover-attention-test-opened) '("b")))
          (should (eq (window-buffer main) (drover-attention-test-shown-buffer "b"))))))))

(ert-deftest drover-attention-test-keys-subagent-through-root ()
  "A subagent waiting is visited through the top of its tree, by its cache, once."
  (let* ((now (float-time))
         (sessions `(("s" :cache-expires ,(+ now 1200) :cache-ttl 3600)
                     ("r" :status working :cache-expires ,(+ now 600) :cache-ttl 3600)
                     ("k" :parent "r" :status waiting
                      :requests ((:kind permission :summary "Edit emacs.org")))
                     ("j" :parent "r" :status waiting)
                     "u")))
    (drover-attention-test-with-keys sessions
      (should (equal (drover-attention-test-ids (drover-attention-order (drover-attention-sessions) now))
                     '("k" "j" "s" "u")))
      (should (equal (remove "" (drover-attention-test-messages (drover-attention-test-keys "<f19> j")))
                     '("1/3")))
      (should (eq (window-buffer (selected-window)) (drover-attention-test-shown-buffer "r")))
      (drover-attention-test-keys "<f19> j <f18>")
      (should (equal (drover-attention-test-opened) '("r" "s" "u")))
      (should (equal drover-attention--queue '((shown . "r") (shown . "s") (shown . "u"))))
      ;; A new round begins on it again, shown.
      (drover-attention-test-keys "<f17> <f18>")
      (should (equal (drover-attention-test-opened) '("r" "s" "u" "r"))))))

;;;; The order of visits

(defun drover-attention-test-ids (sessions)
  "Return the identifiers of SESSIONS."
  (mapcar #'drover-session-id sessions))

(defun drover-attention-test-cached (now)
  "Return sessions, some with a prompt cache live at NOW.
Of those needing the user, c2 and c1 come first, then the others as
lists draw them; a round begins with i, idle, whose cache expires
first."
  (list (drover-test-session "d1" :status 'done :since 30.0)
        (drover-test-session "c1" :status 'done :since 40.0
                             :cache-expires (+ now 600) :cache-ttl 3600)
        (drover-test-session "w" :status 'waiting :since 50.0)
        (drover-test-session "x" :status 'done :since 20.0
                             :cache-expires (- now 10) :cache-ttl 300)
        (drover-test-session "c2" :status 'failed :since 60.0
                             :cache-expires (+ now 120) :cache-ttl 300)
        (drover-test-session "root" :status 'working :since 5.0)
        ;; A subagent's cache is its parent's to reuse, never its own.
        (drover-test-session "k" :parent "root" :status 'waiting :since 55.0
                             :cache-expires (+ now 60) :cache-ttl 300)
        (drover-test-session "i" :status 'idle :cache-expires (+ now 30) :cache-ttl 300)))

(ert-deftest drover-attention-test-next-caches-first ()
  "Live caches first, the soonest to expire first, then the others as lists draw them.
An expired cache counts as none, and so does a subagent's.  A cache
comes first whether its session needs the user or is idle; one of a
session working does not count, the session being left out."
  (let ((now (float-time)))
    (drover-attention-test-with (drover-attention-test-cached now)
      (should (equal (drover-attention-test-ids (drover-attention-order (drover-attention-sessions) now))
                     '("c2" "c1" "w" "k" "x" "d1")))
      (drover-next)
      (dotimes (_ 7)
        (drover-attention-test-press))
      (should (equal (drover-attention-test-opened) '("i" "c2" "c1" "w" "root" "x" "d1" "i"))))))

(ert-deftest drover-attention-test-next-tiers ()
  "Open buffers come first, each tier using cache, then list order.
An expired cache counts as none.  Working sessions are left out.
Buffer changes affect the next round, not the queue already started."
  (let ((now (float-time))
        (sessions nil)
        (buffers nil)
        (expected nil))
    (unwind-protect
        (progn
          (dolist (tier '("open" "closed"))
            (pcase-dolist (`(,name ,status ,updated ,remaining)
                           '(("idle1" idle 90 nil) ("expired" idle 80 -10)
                             ("idle2" idle 70 nil) ("cached-done" done 60 200)
                             ("cached-idle" idle 50 100) ("done" done 30 nil)
                             ("waiting" waiting 20 nil) ("tied-done" done 10 100)
                             ("busy" working 100 50)))
              (let ((id (concat tier "-" name)))
                (push (drover-test-session id :status status :updated (float updated)
                                           :cache-expires (and remaining (+ now remaining))
                                           :cache-ttl 300)
                      sessions)
                (when (equal tier "open")
                  (push (cons id (generate-new-buffer (concat " *" id "*"))) buffers))))
            (setq expected
                  (append expected
                          (mapcar (lambda (name) (concat tier "-" name))
                                  '("cached-idle" "tied-done" "cached-done" "idle1" "expired"
                                    "idle2" "done" "waiting")))))
          (drover-attention-test-with sessions
            (let ((drover-group-by nil)
                  (drover-sort-by 'updated)
                  (drover-sort-descending t)
                  (open buffers))
              (apply #'drover-register-backend
                     'fake
                     :buffer (lambda (session) (alist-get (drover-session-id session) open nil nil #'equal))
                     (alist-get 'fake drover--backends))
              (should (equal (drover-attention-test-ids
                              (drover-visit-order (drover-attention--round-sessions) now))
                             expected))
              (should (equal (drover-attention-test-ids
                              (drover-attention-order (drover-attention-sessions) now))
                             '("open-tied-done" "open-cached-done" "open-done" "open-waiting"
                               "closed-tied-done" "closed-cached-done" "closed-done" "closed-waiting")))
              (drover-next)
              (setq open (list (cons "closed-idle1" (cdar buffers))))
              (dotimes (_ (length expected))
                (drover-attention-test-press))
              (should (equal (drover-attention-test-opened) (append expected (list (car expected)))))
              (drover-attention-test-other-command)
              (drover-next)
              (should (equal (car drover-attention--queue) '(fake . "closed-idle1")))
              (should (equal (car (last (drover-attention-test-opened))) "closed-idle1")))))
      (mapc (lambda (entry) (kill-buffer (cdr entry))) buffers))))

(ert-deftest drover-attention-test-order-subagent-by-root-buffer ()
  "A waiting subagent ranks by its root's buffer, never its own.
The root is visited once even when two subagents wait."
  (let ((now (float-time))
        (buffer (generate-new-buffer " *root-buffer-test*")))
    (unwind-protect
        (pcase-dolist (`(,open ,remaining ,expected)
                       '((("root") nil ("root" "other"))
                         (("root" "other") 100 ("root" "other"))
                         (("other") 100 ("other" "root"))))
          (drover-attention-test-with
              (list (drover-test-session "root" :status 'working
                                         :cache-expires (and remaining (+ now remaining)) :cache-ttl 300)
                    (drover-test-session "asking" :parent "root" :status 'waiting)
                    (drover-test-session "asking-too" :parent "root" :status 'waiting)
                    (drover-test-session "other" :status 'done
                                         :cache-expires (+ now 200) :cache-ttl 300))
            (apply #'drover-register-backend
                   'fake
                   :buffer (lambda (session)
                             (and (or (drover-session-parent session)
                                      (member (drover-session-id session) open))
                                  buffer))
                   (alist-get 'fake drover--backends))
            (should (equal (drover-attention-test-ids
                            (drover-attention--targets
                             (drover-attention-order (drover-attention-sessions) now)))
                           expected))
            (drover-next)
            (drover-attention-test-press)
            (should (equal (drover-attention-test-opened) expected))))
      (kill-buffer buffer))))

(ert-deftest drover-attention-test-next-tree-once ()
  "An idle session whose subagent waits for the user comes once, in its place in the list."
  (drover-attention-test-with (list (drover-test-session "other" :status 'idle :updated 90.0)
                                    (drover-test-session "root" :status 'idle :updated 10.0)
                                    (drover-test-session "asking" :parent "root" :status 'waiting
                                                         :since 5.0))
    (let ((drover-group-by nil)
          (drover-sort-by 'updated)
          (drover-sort-descending t))
      (should (equal (drover-attention-test-messages
                       (drover-next)
                       (drover-attention-test-press))
                     '("1/2" "2/2")))
      (should (equal (drover-attention-test-opened) '("other" "root"))))))

(ert-deftest drover-attention-test-order-subagent-by-root-cache ()
  "A subagent waiting ranks by the cache of the top of its tree, which answering it resumes.
The tree is visited once, through its top, where the subagent is answered."
  (let ((now (float-time)))
    (pcase-dolist (`(,root-expires ,expected)
                   `((,(+ now 2000) ("agent" "spp" "u")) (,(+ now 3500) ("spp" "agent" "u"))
                     (nil ("spp" "agent" "u"))))
      (drover-attention-test-with
          (list (drover-test-session "spp" :status 'done :since 10.0
                                     :cache-expires (+ now 3000) :cache-ttl 3600)
                (drover-test-session "u" :status 'done :since 5.0)
                (drover-test-session "drover" :status 'working :since 1.0
                                     :cache-expires root-expires :cache-ttl 3600)
                (drover-test-session "agent" :parent "drover" :status 'waiting :since 2.0
                                     :requests '((:kind permission :summary "Edit emacs.org"))))
        (should (equal (drover-attention-test-ids (drover-attention-order (drover-attention-sessions) now))
                       expected))
        (should (equal (drover-attention-cache (drover-test-session "agent" :parent "drover"
                                                                    :status 'waiting)
                                               now)
                       root-expires))
        (should (equal (drover-attention-test-messages
                         (dotimes (_ 3)
                           (drover-attention-test-press)))
                       '("1/3" "2/3" "3/3")))
        (should (equal (drover-attention-test-opened)
                       (mapcar (lambda (id) (if (equal id "agent") "drover" id)) expected)))))))

(ert-deftest drover-attention-test-order-caches-alike ()
  "Caches expiring at the same time come in the order lists draw them."
  (let ((now (float-time)))
    (drover-attention-test-with (list (drover-test-session "a" :status 'done :since 30.0
                                                           :cache-expires (+ now 60) :cache-ttl 300)
                                      (drover-test-session "b" :status 'waiting :since 40.0
                                                           :cache-expires (+ now 60) :cache-ttl 300))
      (should (equal (drover-attention-test-ids (drover-attention-order (drover-attention-sessions) now))
                     '("b" "a"))))))

(ert-deftest drover-attention-test-order-follows-view-settings ()
  "The sessions without a live cache come as `drover-view-groups' draws them."
  (let ((now (float-time)))
    (drover-attention-test-with
        (list (drover-attention-test-titled "w" "Bravo" :status 'waiting :since 50.0 :updated 50.0
                                            :project "beta" :created 3.0)
              (drover-attention-test-titled "f" "Alpha" :status 'failed :since 60.0 :updated 60.0
                                            :project "alpha" :created 1.0)
              (drover-attention-test-titled "d" "Charlie" :status 'done :since 30.0 :updated 30.0
                                            :project "beta" :created 2.0)
              (drover-attention-test-titled "e" "Delta" :status 'done :since 70.0 :updated 70.0
                                            :project "alpha" :created 4.0
                                            :cache-expires (+ now 600) :cache-ttl 3600)
              (drover-attention-test-titled "i" "Echo" :status 'idle :updated 80.0))
      (pcase-dolist (`(,grouping ,sort ,descending ,expected)
                     '((status urgency nil ("e" "w" "f" "d"))
                       (nil updated t ("e" "f" "w" "d"))
                       (nil updated nil ("e" "d" "w" "f"))
                       (nil title nil ("e" "f" "w" "d"))
                       (project created nil ("e" "d" "w" "f"))
                       (project title t ("e" "d" "w" "f"))))
        (let ((drover-group-by grouping)
              (drover-sort-by sort)
              (drover-sort-descending descending))
          (let ((order (drover-attention-test-ids (drover-attention-order (drover-attention-sessions) now)))
                (drawn (drover-attention-test-ids
                        (drover-tree-sessions (apply #'append (mapcar #'cdr (drover-view-groups nil now)))))))
            (should (equal (list grouping sort descending order)
                           (list grouping sort descending expected)))
            (should (equal (cdr order) (seq-filter (lambda (id) (member id (cdr order))) drawn)))))))))

(ert-deftest drover-attention-test-order-hidden-subagent ()
  "A subagent waiting that lists hide comes where they would draw it."
  (drover-attention-test-with (list (drover-test-session "root" :status 'working :updated 90.0)
                                    (drover-test-session "asking" :parent "root" :status 'waiting
                                                         :since 2.0 :updated 2.0)
                                    (drover-test-session "alone" :status 'done :since 3.0 :updated 50.0)
                                    (drover-test-session "older" :status 'done :since 1.0 :updated 10.0))
    (let ((drover-show-subagents 'none)
          (drover-group-by nil)
          (drover-sort-by 'updated)
          (drover-sort-descending t))
      ;; Under its parent, the latest active.
      (should (equal (drover-attention-test-ids (drover-attention-order (drover-attention-sessions)))
                     '("asking" "alone" "older")))
      (let ((drover-sort-descending nil))
        (should (equal (drover-attention-test-ids (drover-attention-order (drover-attention-sessions)))
                       '("older" "alone" "asking")))))))

(ert-deftest drover-attention-test-order-hidden-orphan-filtered ()
  "A subagent waiting atop a tree of its own comes where lists would draw it.
Its parent not listed, lists hide it in `none', under a filter as
without one, which shows no such subagent: its place among the trees
is the same either way."
  (drover-attention-test-with (list (drover-test-session "root" :status 'working :updated 90.0)
                                    (drover-test-session "asking" :parent "gone" :status 'waiting
                                                         :since 2.0 :updated 70.0)
                                    (drover-test-session "alone" :status 'done :since 3.0 :updated 50.0)
                                    (drover-test-session "older" :status 'done :since 1.0 :updated 10.0))
    (let ((drover-group-by nil)
          (drover-sort-by 'updated))
      (dolist (descending '(t nil))
        (let* ((drover-sort-descending descending)
               ;; Where lists draw it, every subagent shown.
               (drawn (let ((drover-show-subagents 'all))
                        (seq-filter (lambda (id) (member id '("asking" "alone" "older")))
                                    (drover-attention-test-ids (drover-tree-sessions
                                                      (apply #'append (mapcar #'cdr (drover-view-groups))))))))
               (drover-show-subagents 'none))
          (should (= (length drawn) 3))
          (should-not (drover-view-trees (list (drover-find 'fake "asking"))))
          (should (equal (drover-attention-test-ids (drover-attention-order (drover-attention-sessions)))
                         drawn))
          (let ((drover-filter '(:host (:exclude "elsewhere"))))
            (should-not (drover-view-trees (list (drover-find 'fake "asking"))))
            (should (equal (drover-attention-test-ids (drover-attention-order (drover-attention-sessions)))
                           drawn))))))))

(ert-deftest drover-attention-test-order-filtered-last ()
  "The filter leaves the sessions it hides out; unfiltered, they come last.
Unfiltered as `drover-select' offers them: after those lists draw."
  (drover-attention-test-with (list (drover-test-session "a" :status 'done :since 1.0 :project "p")
                                    (drover-test-session "b" :status 'waiting :since 2.0 :project "q")
                                    (drover-test-session "c" :status 'failed :since 3.0 :project "p"))
    (should (equal (drover-attention-test-ids (drover-attention-order (drover-attention-sessions)))
                   '("b" "c" "a")))
    (let ((drover-filter '(:project "p")))
      (should (equal (drover-attention-test-ids (drover-attention-order (drover-attention-sessions)))
                     '("c" "a")))
      (should (equal (drover-attention-test-ids
                      (drover-attention-order (seq-filter #'drover-session-attention-p
                                                          (drover-surfaced-sessions nil t))))
                     '("c" "a" "b"))))))

;;;; The filter

(defun drover-attention-test-counted ()
  "Return the identifiers of the sessions the count holds, sorted."
  (sort (mapcar #'drover-session-id (hash-table-values drover-attention--sessions)) #'string<))

(defun drover-attention-test-fresh ()
  "Return the identifiers of the sessions needing the user, found anew, sorted."
  (sort (mapcar #'drover-session-id (drover-attention-sessions)) #'string<))

(ert-deftest drover-attention-test-count-follows-filter-in-place ()
  "Under a filter, the count follows a change through its tree, finding none anew.
A match keeps the top of its tree, and a subagent waiting in a tree
kept counts, whether it matches or not."
  (drover-attention-test-with
      (list (drover-attention-test-titled "root" "Fix login" :status 'done :since 1.0)
            (drover-attention-test-titled "explore" "auth explorer" :parent "root" :status 'idle)
            (drover-attention-test-titled "other" "Other work" :status 'failed :since 2.0)
            (drover-attention-test-titled "lone" "auth alone" :status 'done :since 3.0))
    (drover-attention-mode 1)
    (drover-set-filter :search "auth")
    (should (equal (drover-attention-test-counted) '("lone" "root")))
    (let ((recounts 0)
          (recount (symbol-function 'drover-attention--recount))
          (root (drover-attention-test-titled "root" "Fix login" :status 'done :since 1.0))
          (other (drover-attention-test-titled "other" "Other work" :status 'failed :since 2.0))
          (lone (drover-attention-test-titled "lone" "auth alone" :status 'done :since 3.0))
          (asking (drover-attention-test-titled "asking" "Which file?" :parent "late"
                                                :status 'waiting :since 4.0))
          (late (drover-attention-test-titled "late" "auth late" :status 'idle)))
      (cl-letf (((symbol-function 'drover-attention--recount)
                 (lambda () (cl-incf recounts) (funcall recount))))
        (cl-flet ((explore (title parent)
                    (drover-attention-test-titled "explore" title :parent parent :status 'idle))
                  (change (id sessions expected)
                    (setq drover-test-sessions sessions)
                    (drover-backend-changed 'fake id)
                    (drover-changed-now)
                    (should (equal (list id (drover-attention-test-counted)) (list id expected)))
                    (should (equal (list id (drover-attention-test-fresh)) (list id expected)))))
          ;; The match renamed away: its tree goes; and back.
          (change "explore" (list root (explore "plain explorer" "root") other lone) '("lone"))
          (change "explore" (list root (explore "auth explorer" "root") other lone) '("lone" "root"))
          ;; The match gone.
          (change "explore" (list root other lone) '("lone"))
          ;; Back, then under another parent: the tree it left goes.
          (change "explore" (list root (explore "auth explorer" "root") other lone) '("lone" "root"))
          (change "explore" (list root (explore "auth explorer" "other") other lone) '("lone" "other"))
          ;; A subagent waiting, matching nothing, alone, then under its
          ;; parent coming, matching, then alone again.
          (change "asking" (list root (explore "auth explorer" "other") other lone asking)
                  '("lone" "other"))
          (change "late" (list root (explore "auth explorer" "other") other lone asking late)
                  '("asking" "lone" "other"))
          (change "late" (list root (explore "auth explorer" "other") other lone asking)
                  '("lone" "other"))))
      (should (= recounts 0)))))

(defun drover-attention-test-random-forest (count)
  "Return COUNT random sessions, in trees of random shapes.
Most are subagents of a session before them, some alone, their parent
gone; of every status, of two projects or none, some titled to match a
search, some of a host not connected."
  (let ((sessions nil)
        (ids nil))
    (dotimes (index count)
      (let* ((id (format "f%03d" index))
             (stale (zerop (random 12))))
        (push (drover-attention-test-titled
               id (concat (seq-random-elt '("auth " "plain ")) id)
               :parent (cond ((and ids (< (random 10) 6)) (seq-random-elt ids))
                             ((zerop (random 12)) "gone"))
               :status (seq-random-elt '(waiting failed done retrying working idle))
               :project (seq-random-elt '("alpha" "beta" nil))
               :host (and stale "peer")
               :stale (and stale 10.0))
              sessions)
        (push id ids)))
    (nreverse sessions)))

(ert-deftest drover-attention-test-tree-surfaced-as-trees-say ()
  "Walking the index finds in a tree what `drover-surfaced-sessions' finds in its sessions.
Over random trees, under every subagent mode and filters of projects,
a search, statuses and hosts, and of several of them."
  (random "drover attention tree surfaced")
  (drover-attention-test-with (drover-attention-test-random-forest 160)
    (let ((roots (delete-dups (mapcar (lambda (session) (drover-index-root (drover-session-key session)))
                                      (drover-sessions)))))
      (cl-flet ((ids (keys) (sort (mapcar #'cdr keys) #'string<)))
        (should (> (length roots) 20))
        (should (< (length roots) 100))
        (dolist (mode '(all active none))
          (dolist (filter '((:project "alpha") (:project (:exclude "beta")) (:search "auth")
                            (:statuses (:include waiting working)) (:statuses (:exclude idle done))
                            (:host (:exclude "peer")) (:search "auth" :statuses (:include done failed))))
            (let ((drover-show-subagents mode)
                  (drover-filter filter))
              (dolist (root roots)
                (should (equal (list mode filter root
                                     (ids (hash-table-keys (drover-attention--tree-surfaced root))))
                               (list mode filter root
                                     (ids (mapcar #'drover-session-key
                                                  (drover-surfaced-sessions
                                                   (drover-index-tree-sessions root)))))))))))))))

(ert-deftest drover-attention-test-count-follows-filter-however-set ()
  "A filter set otherwise than by `drover-set-filter' is followed all the same.
As when drover is loaded anew over a count made under other rules: the
tooltip, made when shown, counts anew, and so does the next change."
  (drover-attention-test-with (list (drover-test-session "a" :status 'waiting :project "p")
                                    (drover-test-session "b" :status 'waiting :project "q"))
    (drover-attention-mode 1)
    (should (equal (drover-attention-test-count) '(2 waiting)))
    (setq drover-filter '(:project "p"))
    (let ((help (drover-attention-test-help)))
      (should (string-match-p "Session a" help))
      (should-not (string-match-p "Session b" help)))
    (drover-backend-changed 'fake "a")
    (drover-changed-now)
    (should (equal (drover-attention-test-count) '(1 waiting)))
    (setq drover-filter nil)
    (drover-backend-changed 'fake "a")
    (drover-changed-now)
    (should (equal (drover-attention-test-count) '(2 waiting)))))

(ert-deftest drover-attention-test-help-names-filter ()
  "The tooltip names the filter while one is set, the sessions it lists following it."
  (drover-attention-test-with (list (drover-test-session "a" :status 'waiting :project "p")
                                    (drover-test-session "b" :status 'done :project "q"))
    (drover-attention-mode 1)
    (should-not (string-match-p "Filter" (drover-attention-test-help)))
    (drover-set-filter :project "p")
    (let ((help (drover-attention-test-help)))
      (should (string-match-p "Session a" help))
      (should-not (string-match-p "Session b" help))
      (should (string-match-p "\n\nFilter: project p\n\nmouse-1" help)))
    (drover-set-filter :project nil)
    (should-not (string-match-p "Filter" (drover-attention-test-help)))))

(ert-deftest drover-attention-test-next-skips-filtered ()
  "`drover-next' leaves out the sessions the filter hides, their cache expiring first or not."
  (let ((now (float-time)))
    (drover-attention-test-with (list (drover-test-session "there" :status 'done :since 1.0 :project "q"
                                                           :cache-expires (+ now 60) :cache-ttl 300)
                                      (drover-test-session "here" :status 'done :since 2.0 :project "p"
                                                           :cache-expires (+ now 240) :cache-ttl 300)
                                      (drover-test-session "idle" :status 'idle :project "q"))
      (should (equal (drover-attention-test-ids (drover-visit-order (drover-attention--round-sessions) now))
                     '("there" "here" "idle")))
      (drover-set-filter :project "p")
      (should (equal (drover-attention-test-messages
                       (drover-next)
                       (drover-attention-test-press))
                     '("1/1" "1/1")))
      (should (equal (drover-attention-test-opened) '("here" "here"))))))

(ert-deftest drover-attention-test-next-filter-hides-all ()
  "With every session to visit hidden by the filter, the echo area says how many."
  (drover-attention-test-with (list (drover-test-session "a" :status 'done :project "q")
                                    (drover-test-session "b" :status 'idle :project "q")
                                    (drover-test-session "c" :status 'working :project "p"))
    (drover-set-filter :project "p")
    (should (equal (drover-attention-test-messages (drover-next))
                   '("No session to visit; the filter hides 2")))
    (drover-set-filter :project "nowhere")
    (should (equal (drover-attention-test-messages (drover-next))
                   '("No session to visit; the filter hides 2")))
    (drover-set-filter :project nil)
    (setq drover-test-sessions (list (drover-test-session "c" :status 'working :project "p")))
    (drover-backend-changed 'fake)
    (drover-changed-now)
    (drover-set-filter :project "p")
    (should (equal (drover-attention-test-messages (drover-next)) '("No session to visit")))
    (should-not (drover-attention-test-opened))))

(ert-deftest drover-attention-test-next-subagent-the-filter-cuts ()
  "A subagent waiting that the filter leaves out of a tree it keeps is visited through its top.
In the place lists draw that top, its tree ranking without the subagent."
  (drover-attention-test-with (list (drover-test-session "root" :status 'working :project "p" :updated 90.0)
                                    (drover-test-session "asking" :parent "root" :status 'waiting :project "q"
                                                         :since 2.0 :updated 2.0)
                                    (drover-test-session "ended" :status 'done :project "p"
                                                         :since 3.0 :updated 50.0)
                                    (drover-test-session "quiet" :status 'idle :project "p" :updated 10.0)
                                    (drover-test-session "away" :status 'waiting :project "q" :since 1.0))
    (drover-set-filter :project "p")
    (let ((drover-group-by nil))
      ;; By last activity: the top first, for its subagent, then the
      ;; idle session before the one done earlier.
      (let ((drover-sort-by 'updated)
            (drover-sort-descending t))
        (drover-next)
        (drover-attention-test-press)
        (drover-attention-test-press))
      (drover-attention-test-other-command)
      ;; By urgency: the top, working, after the session done, as lists
      ;; draw it, not first as it would rank with the subagent shown.
      (drover-next)
      (drover-attention-test-press)
      (drover-attention-test-press))
    (should (equal (drover-attention-test-opened) '("root" "quiet" "ended" "ended" "root" "quiet")))))

(ert-deftest drover-attention-test-select-ignores-filter ()
  "`drover-select' offers the sessions the filter hides, after those it keeps."
  (drover-attention-test-with (list (drover-test-session "b" :status 'waiting :project "q")
                                    (drover-test-session "a" :status 'done :project "p"))
    (drover-set-filter :project "p")
    (drover-attention-test-select "Session b"
      (drover-select)
      (should (equal (all-completions "" drover-attention-test-table) '("Session a" "Session b"))))
    (should (equal drover-test-calls '((:open "b" nil))))))

(ert-deftest drover-attention-test-next-keeps-order-as-caches-change ()
  "Caches expiring or renewed during a round leave its order as it was."
  (let ((now (float-time)))
    (drover-attention-test-with (list (drover-test-session "u" :status 'done :since 1.0)
                                      (drover-test-session "c" :status 'done :since 2.0
                                                           :cache-expires (+ now 300) :cache-ttl 300))
      (drover-next)
      (setq drover-test-sessions
            (list (drover-test-session "u" :status 'done :since 1.0
                                       :cache-expires (+ now 100) :cache-ttl 300)
                  (drover-test-session "c" :status 'idle :since 2.0
                                       :cache-expires (- now 1) :cache-ttl 300)))
      (drover-backend-changed 'fake)
      (drover-changed-now)
      (drover-attention-test-press)
      (should (equal (drover-attention-test-opened) '("c" "u")))
      ;; A new round takes the order as it stands.
      (drover-attention-test-other-command)
      (drover-next)
      (should (equal (car (last (drover-attention-test-opened))) "u")))))

(ert-deftest drover-attention-test-order-remote-and-stale ()
  "Sessions of a host not connected are not visited, whatever their cache."
  (let ((now (float-time)))
    (drover-attention-test-with (list (drover-test-session "s" :status 'done :since 1.0 :host "core"
                                                           :stale 10.0
                                                           :cache-expires (+ now 60) :cache-ttl 300)
                                      (drover-test-session "l" :status 'done :since 2.0))
      (should (equal (drover-attention-test-ids (drover-attention-order (drover-attention-sessions) now))
                     '("l"))))))

;;;; Choosing a session

(defvar drover-attention-test-prompt nil
  "The prompt `completing-read' last received.")

(defvar drover-attention-test-table nil
  "The completion table `completing-read' last received.")

(defmacro drover-attention-test-select (answer &rest body)
  "Run BODY answering ANSWER to `completing-read'.
`drover-attention-test-prompt' and `drover-attention-test-table' hold
what it received."
  (declare (indent 1) (debug t))
  `(let ((drover-attention-test-prompt nil)
         (drover-attention-test-table nil))
     (cl-letf (((symbol-function 'completing-read)
                (lambda (prompt collection &optional _predicate require-match &rest _)
                  (should (eq require-match t))
                  (setq drover-attention-test-prompt prompt
                        drover-attention-test-table collection)
                  ,answer)))
       ,@body)))

(defun drover-attention-test-metadata (property)
  "Return PROPERTY of the metadata of `drover-attention-test-table'."
  (completion-metadata-get (completion-metadata "" drover-attention-test-table nil) property))

(ert-deftest drover-attention-test-select-order-and-metadata ()
  (drover-attention-test-with (drover-attention-test-sessions)
    (drover-attention-test-select "Session d1"
      (drover-select)
      (should (equal drover-attention-test-prompt "Session: "))
      (should (equal (all-completions "" drover-attention-test-table)
                     '("Session w" "Session f" "Session d1" "Session d2" "Session r" "Session i")))
      (should (eq (drover-attention-test-metadata 'category) 'drover-session))
      (should (eq (drover-attention-test-metadata 'display-sort-function) #'identity))
      (should (eq (drover-attention-test-metadata 'cycle-sort-function) #'identity))
      (should (equal (all-completions "Session d" drover-attention-test-table)
                     '("Session d1" "Session d2"))))
    (should (equal drover-test-calls '((:open "d1" nil))))))

(ert-deftest drover-attention-test-select-follows-next ()
  "Sessions needing the user come in the order `drover-next' visits them, then the others."
  (let ((now (float-time)))
    (drover-attention-test-with (drover-attention-test-cached now)
      (drover-attention-test-select "Session w"
        (drover-select)
        (should (equal (all-completions "" drover-attention-test-table)
                       '("Session c2" "Session c1" "Session w" "Session k" "Session x" "Session d1"
                         "Session root" "Session i")))))))

(ert-deftest drover-attention-test-select-groups ()
  (drover-attention-test-with (drover-attention-test-sessions)
    (drover-attention-test-select "Session w"
      (drover-select)
      (let ((group (drover-attention-test-metadata 'group-function)))
        (should (equal (mapcar (lambda (name) (funcall group name nil))
                               (all-completions "" drover-attention-test-table))
                       '("Needs you" "Failed" "Done" "Done" "Working" "Idle")))
        (should (equal (funcall group "Session d1" t) "Session d1"))))))

(ert-deftest drover-attention-test-select-annotations ()
  (let ((now (float-time)))
    (drover-attention-test-with
        (list (drover-test-session "w" :status 'waiting :since (- now 300)
                                   :project "drover" :branch "main"
                                   :requests '((:kind permission :summary "bash: make test")))
              (drover-attention-test-titled "long-title" "A longer title" :status 'idle :updated (- now 7200))
              (drover-test-session "f" :status 'failed :since (- now 30) :branch "dev" :detail "Boom"))
      (drover-attention-test-select "Session w"
        (drover-select)
        (let* ((annotate (drover-attention-test-metadata 'annotation-function))
               (waiting (funcall annotate "Session w"))
               (idle (funcall annotate "A longer title"))
               (failed (funcall annotate "Session f")))
          (should (string-match-p "⚑ drover:main  *5m  permit: bash: make test\\'"
                                  (substring-no-properties waiting)))
          (should (string-match-p "· +2h\\'" (substring-no-properties idle)))
          (should (string-match-p "✗ dev +3[0-9]s  Boom\\'" (substring-no-properties failed)))
          (should (eq (drover-attention-test-face-at waiting "⚑") 'opencode-session-status-waiting))
          (should (eq (drover-attention-test-face-at waiting "drover:main") 'drover-dim))
          (should (eq (drover-attention-test-face-at waiting "5m") 'drover-dim))
          (should (eq (drover-attention-test-face-at waiting "permit") 'completions-annotations))
          ;; Columns line up whatever the candidate's width.
          (should (= (+ (string-width "Session w") (string-search "⚑" waiting))
                     (+ (string-width "A longer title") (string-search "·" idle))))
          (should (= (progn (string-match "5m" waiting) (match-end 0))
                     (progn (string-match "3[0-9]s" failed) (match-end 0))))
          (should-not (funcall annotate "Unknown")))))))

(ert-deftest drover-attention-test-select-unique-names ()
  (drover-attention-test-with (list (drover-attention-test-titled "a" "Same" :status 'waiting :since 1.0)
                                    (drover-attention-test-titled "b" "Same" :status 'waiting :since 2.0)
                                    (drover-attention-test-titled "c" "Same (a)" :status 'waiting :since 3.0)
                                    (drover-attention-test-titled "d" "Other" :status 'waiting :since 4.0))
    (drover-attention-test-select "Same (b)"
      (drover-select)
      (should (equal (all-completions "" drover-attention-test-table)
                     '("Same (a)" "Same (b)" "Same (a) <2>" "Other"))))
    (should (equal drover-test-calls '((:open "b" nil))))))

(ert-deftest drover-attention-test-select-untitled ()
  (drover-attention-test-with (list (drover-attention-test-titled "ses_1" nil))
    (drover-attention-test-select "ses_1"
      (drover-select)
      (should (equal (all-completions "" drover-attention-test-table) '("ses_1"))))
    (should (equal drover-test-calls '((:open "ses_1" nil))))))

(ert-deftest drover-attention-test-select-other-window ()
  "With a prefix argument, the session opens in another window than the selected one."
  (drover-attention-test-with (list (drover-test-session "a"))
    (save-window-excursion
      (delete-other-windows)
      (let ((origin (selected-window)))
        (drover-attention-test-select "Session a"
          (let ((current-prefix-arg '(4)))
            (call-interactively #'drover-select)))
        (should (equal drover-test-calls '((:open "a" nil))))
        (should-not (eq (selected-window) origin))
        (should (window-live-p origin))))))

(ert-deftest drover-attention-test-select-visible-sessions ()
  (drover-attention-test-with (list (drover-test-session "root")
                                    (drover-test-session "child" :parent "root")
                                    (drover-test-session "asking" :parent "root" :status 'waiting))
    (drover-attention-test-select "Session root"
      (drover-select)
      (should (equal (all-completions "" drover-attention-test-table)
                     '("Session asking" "Session root"))))))

(ert-deftest drover-attention-test-select-follows-subagent-mode ()
  "Subagents are offered as lists show them, but those waiting for you always."
  (drover-attention-test-with (list (drover-test-session "root")
                                    (drover-test-session "child" :parent "root")
                                    (drover-test-session "working" :parent "root" :status 'working)
                                    (drover-test-session "asking" :parent "root" :status 'waiting))
    (let ((drover-show-subagents 'none))
      (drover-attention-test-select "Session asking"
        (drover-select)
        (should (equal (all-completions "" drover-attention-test-table)
                       '("Session asking" "Session root")))))
    (should (equal drover-test-calls '((:open "asking" nil))))
    (let ((drover-show-subagents 'all))
      (drover-attention-test-select "Session root"
        (drover-select)
        (should (equal (all-completions "" drover-attention-test-table)
                       '("Session asking" "Session working" "Session root" "Session child")))))))

(ert-deftest drover-attention-test-select-nothing ()
  (drover-attention-test-with nil
    (drover-attention-test-select (error "Should not prompt")
      (should-error (drover-select) :type 'user-error))))

(ert-deftest drover-attention-test-select-unknown-answer ()
  (drover-attention-test-with (list (drover-test-session "a"))
    (drover-attention-test-select ""
      (should-error (drover-select) :type 'user-error))
    (should-not drover-test-calls)))

;;;; Catching up

(defmacro drover-attention-test-answering (answer &rest body)
  "Run BODY answering ANSWER to every `y-or-n-p', whose prompts it returns."
  (declare (indent 1) (debug t))
  `(let ((prompts nil))
     (cl-letf (((symbol-function 'y-or-n-p) (lambda (prompt) (push prompt prompts) ,answer)))
       ,@body)
     (nreverse prompts)))

(defun drover-attention-test-marked ()
  "Return the identifiers of the sessions marked seen, in order."
  (mapcar #'cadr (seq-filter (lambda (call) (eq (car call) :mark-seen)) (reverse drover-test-calls))))

(ert-deftest drover-attention-test-mark-all-seen ()
  (drover-attention-test-with (list (drover-test-session "done" :status 'done :since 10.0)
                                    (drover-test-session "failed" :status 'failed :since 20.0)
                                    (drover-test-session "waiting" :status 'waiting :since 5.0)
                                    (drover-test-session "working" :status 'working)
                                    (drover-test-session "idle"))
    (let (messages)
      (should (equal (drover-attention-test-answering t
                       (setq messages (drover-attention-test-messages (drover-mark-all-seen))))
                     '("Mark 2 sessions seen? ")))
      (should (equal (sort (drover-attention-test-marked) #'string<) '("done" "failed")))
      (should (equal messages '("Marked 2 sessions seen"))))))

(ert-deftest drover-attention-test-mark-all-seen-declined ()
  (drover-attention-test-with (list (drover-test-session "done" :status 'done))
    (drover-attention-test-answering nil (drover-mark-all-seen))
    (should-not (drover-attention-test-marked))))

(ert-deftest drover-attention-test-mark-all-seen-older-than ()
  (drover-attention-test-with (list (drover-test-session "old" :status 'done :since (- (float-time) (* 5 3600)))
                                    (drover-test-session "new" :status 'done :since (- (float-time) 60))
                                    (drover-test-session "unknown" :status 'done))
    (should (equal (drover-attention-test-answering t (drover-mark-all-seen 2))
                   '("Mark 1 session seen (ended 2 hours ago or more)? ")))
    (should (equal (drover-attention-test-marked) '("old")))))

(ert-deftest drover-attention-test-mark-all-seen-nothing ()
  (drover-attention-test-with (list (drover-test-session "working" :status 'working))
    (should (equal (drover-attention-test-messages
                     (should-not (drover-attention-test-answering t (drover-mark-all-seen))))
                   '("No session to mark seen")))))

(ert-deftest drover-attention-test-mark-all-seen-needs-support ()
  (drover-attention-test-with (list (drover-test-session "done" :status 'done))
    (drover-register-backend 'bare :label "Bare"
                             :sessions (lambda () (list (drover-session-create :backend 'bare :id "b"
                                                                               :status 'done))))
    (should (equal (drover-attention-test-answering t (drover-mark-all-seen))
                   '("Mark 1 session seen? ")))
    (should (equal (drover-attention-test-marked) '("done")))))

(provide 'drover-attention-test)
;;; drover-attention-test.el ends here
