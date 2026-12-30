;;; drover-keys-test.el --- Tests of the commands, keys and menus  -*- lexical-binding: t; -*-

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

;; Menus are inspected rather than shown: `drover-keys-test-menu' sets
;; up the suffix objects of a transient prefix as showing it would, in
;; the current buffer, and reports their keys and whether they are
;; inapt.  It leaves out the commands other packages add, such as
;; opencode.el's, which `drover-opencode' adds when the tests load it.

;;; Code:

(require 'drover-test-helpers)
(require 'drover-keys)

(defmacro drover-keys-test-with (sessions &rest body)
  "Run BODY with the fake backend serving SESSIONS and the keys' state isolated."
  (declare (indent 1) (debug t))
  `(drover-test-with-backend ,sessions
     ;; `dlet': the list, which declares it, may not be loaded.
     (dlet ((drover-list-hidden-fields nil))
       (let (;; Readable glyphs, whatever the defaults.
             (opencode-session-status-icons '((waiting . "⚑") (failed . "✗") (done . "✓")
                                     (retrying . "↻") (working . "◐") (idle . "·")))
             (drover-default-prompt-buffer-function nil)
             ;; No prompt to send but those a test prepares.
             (drover-prepared-prompt-function nil)
             (drover-keys-test-actions nil))
         ,@body))))

(defvar drover-keys-test-actions nil
  "Prompt actions performed, newest first, as (ACTION BUFFER).")

(defun drover-keys-test-action (action)
  "Return a command recording that it performed ACTION."
  (lambda ()
    (interactive)
    (push (list action (current-buffer)) drover-keys-test-actions)))

(defmacro drover-keys-test-in (kind id &rest body)
  "Run BODY in a buffer of KIND whose session at point is the fake session ID.
KIND is `view', one of drover's views; `list', a list drover does not
draw; or `prompt', a buffer with every prompt action.  ID may be nil."
  (declare (indent 2) (debug t))
  `(with-temp-buffer
     (setq-local drover-session-at-point-function (lambda () (and ,id (drover-find 'fake ,id))))
     (pcase ,kind
       ('view (setq-local drover-view-p t))
       ('list (drover-session-keys-mode))
       ('prompt (dolist (action '(send schedule clear attach slash mention revert revert-cancel copy-block
                                       agent model provider effort directory compact fork last-answer open-link))
                  (drover-prompt-define action (drover-keys-test-action action)))))
     ,@body))

(defun drover-keys-test--own-p (suffix)
  "Return non-nil when SUFFIX runs one of drover's commands."
  (string-prefix-p "drover-" (symbol-name (oref suffix command))))

(defun drover-keys-test-menu (prefix &optional all)
  "Return the groups of transient PREFIX as set up in the current buffer.
Each group is (TITLE . COLUMNS), each column a list of (KEY . INAPT)
for its suffixes, in order.  Only groups with a title are returned, and
only drover's commands unless ALL is non-nil; groups without any of
drover's commands are left out.  An untitled group of titled columns,
as the menus' flow of columns, stands for its columns, and an untitled
column of it continues the group before it."
  (let* ((transient--prefix (transient--init-prefix
                             prefix (and (eq prefix 'drover-dispatch) (list :scope (drover--context)))))
         (title-of (lambda (group)
                     (let ((description (and (slot-boundp group 'description) (oref group description))))
                       (if (functionp description) (funcall description) description))))
         (groups-p (lambda (group)
                     (seq-every-p (lambda (child) (cl-typep child 'transient-group)) (oref group suffixes))))
         (layout (mapcan (lambda (group)
                           (if (and (cl-typep group 'transient-group)
                                    (not (stringp (funcall title-of group)))
                                    (funcall groups-p group))
                               (copy-sequence (oref group suffixes))
                             (list group)))
                         (transient--init-suffixes prefix)))
         (result nil)
         (last nil))
    (cl-labels ((entries (group)
                  (mapcan (lambda (suffix)
                            (and (or all (drover-keys-test--own-p suffix))
                                 ;; Those an :if leaves out are neither shown nor bound.
                                 (not (oref suffix inactive))
                                 (list (cons (key-description (kbd (oref suffix key))) (oref suffix inapt)))))
                          (oref group suffixes))))
      (dolist (group layout)
        (when (cl-typep group 'transient-group)
          (let ((title (funcall title-of group)))
            (cond ((stringp title)
                   (setq last
                         (and (seq-some #'drover-keys-test--own-p (transient--flatten-suffixes (list group)))
                              (cons title (if (funcall groups-p group)
                                              (mapcar #'entries (oref group suffixes))
                                            (list (entries group))))))
                   (when last
                     (push last result)))
                  ((and last (cl-typep (oref group parent) 'drover--menu-flow))
                   (setcdr last (append (cdr last) (list (entries group)))))))))
      (nreverse result))))

(defun drover-keys-test-keys (prefix &optional all)
  "Return the keys of the groups of PREFIX here, as (TITLE KEY...).
Only drover's commands count, unless ALL is non-nil."
  (mapcar (lambda (group) (cons (car group) (mapcar #'car (apply #'append (cdr group)))))
          (drover-keys-test-menu prefix all)))

(defun drover-keys-test-apt (prefix)
  "Return the keys of drover's commands in PREFIX that apply here, in order."
  (mapcan (lambda (group)
            (mapcan (lambda (column) (mapcar #'car (seq-remove #'cdr column)))
                    (cdr group)))
          (drover-keys-test-menu prefix)))

(defun drover-keys-test-suffixes (prefix)
  "Return the suffix objects of PREFIX set up here, and the prefix object.
The value is (PREFIX-OBJECT . SUFFIXES)."
  (let* ((object (transient--init-prefix
                  prefix (and (eq prefix 'drover-dispatch) (list :scope (drover--context)))))
         (transient--prefix object))
    (cons object (transient--flatten-suffixes (transient--init-suffixes prefix)))))

;;;; The session map

(ert-deftest drover-keys-test-session-map ()
  (let ((bindings nil))
    (map-keymap (lambda (event command) (push (cons (key-description (vector event)) command) bindings))
                drover-session-map)
    (should (equal (sort bindings (lambda (a b) (string< (car a) (car b))))
                   (sort (copy-sequence
                          '(("o" . drover-open-other-window) ("A" . drover-respond) ("D" . drover-dismiss)
                            ("<tab>" . drover-build-and-go) ("h" . drover-handoff) ("*" . drover-items)
                            ("E" . drover-edit-pending-prompt) ("G" . drover-goal) ("K" . drover-interrupt) ("s" . drover-mark-seen)
                            ("w" . drover-toggle-auto-bury) ("!" . drover-toggle-notify)
                            ("J" . drover-toggle-background-work) ("M" . drover-toggle-stall-watch)
                            ("u" . drover-open-parent) ("c" . drover-open-subagent)
                            ("r" . drover-rename) ("x" . drover-delete) ("z" . drover-archive-toggle)
                            ("Z" . drover-wrap-up) ("g" . drover-refresh) ("+" . drover-new-session) ("v" . drover-peek)
                            ("R" . drover-review) ("V" . drover-view) ("t" . drover-items-work-through)))
                         (lambda (a b) (string< (car a) (car b))))))
    (dolist (binding bindings)
      (should (commandp (cdr binding))))))

(ert-deftest drover-keys-test-session-keys-mode ()
  (with-temp-buffer
    (should-not (eq (key-binding (kbd "r")) #'drover-rename))
    (drover-session-keys-mode)
    (should (eq (key-binding (kbd "r")) #'drover-rename))
    (should (eq (key-binding (kbd "V")) #'drover-view))
    (should (eq (key-binding (kbd "K")) #'drover-interrupt))
    (drover-session-keys-mode -1)
    (should-not (eq (key-binding (kbd "r")) #'drover-rename))))

(ert-deftest drover-keys-test-build-tab-is-not-control-i ()
  "The physical Tab builds in both lists; C-i keeps their folding behavior."
  (require 'drover-list)
  (drover-keys-test-with nil
    (dolist (mode '(drover-list-mode drover-list-sidebar-mode))
      (with-temp-buffer
        (funcall mode)
        (should (eq (key-binding (kbd "<tab>")) #'drover-build-and-go))
        (should (eq (key-binding (kbd "TAB")) (key-binding (kbd "C-i"))))
        (should (eq (key-binding (kbd "C-i"))
                    (if (eq mode 'drover-list-sidebar-mode) #'ignore #'magit-section-toggle)))))))

(ert-deftest drover-keys-test-build-and-go-availability ()
  "Build applies where the engine names a build agent its backend switches to."
  (drover-test-with-engines
    (drover-test-register-engine 'opencode :build-agent "build")
    (drover-test-register-engine 'claude-code :build-agent (lambda () "build"))
    (drover-test-register-engine 'codex)
    (drover-test-register-engine 'gemini-cli :build-agent (lambda () nil))
    (drover-keys-test-with (list (drover-test-session "s" :engine 'opencode :agent "plan")
                                 (drover-test-session "claude" :engine 'claude-code :agent "plan")
                                 (drover-test-session "codex" :engine 'codex)
                                 (drover-test-session "gemini" :engine 'gemini-cli)
                                 (drover-test-session "none")
                                 (drover-test-session "fixed" :engine 'opencode))
      (setq drover-test-settable '(("fixed" :model)))
      (dolist (id '("s" "claude"))
        (drover-keys-test-in 'view id
          (should (member "<tab>" (drover-keys-test-apt 'drover-dispatch)))))
      (dolist (id '("codex" "gemini" "none" "fixed" nil))
        (drover-keys-test-in 'view id
          (should-not (member "<tab>" (drover-keys-test-apt 'drover-dispatch)))
          (should-error (call-interactively #'drover-build-and-go) :type 'user-error)))
      (should-not drover-test-calls))))

(ert-deftest drover-keys-test-build-and-go-engine-agent ()
  "Build switches to the agent the session's engine names, then sends Go ahead."
  (drover-test-with-engines
    (drover-test-register-engine 'claude-code :build-agent (lambda () "build"))
    (drover-keys-test-with (list (drover-test-session "claude" :engine 'claude-code :agent "plan"))
      (drover-keys-test-in 'view "claude"
        (call-interactively #'drover-build-and-go))
      (should (equal (reverse (seq-filter (lambda (call) (memq (car call) '(:check :apply-options :send)))
                                          drover-test-calls))
                     '((:check "claude" "Go ahead" (:agent "build" :model nil :variant nil))
                       (:apply-options "claude" (:agent "build" :model nil :variant nil))
                       (:send "claude" "Go ahead" fake-token)))))))

;;;; Opening sessions

(ert-deftest drover-keys-test-open ()
  "RET opens in the selected window, o and C-u RET in another window."
  (drover-keys-test-with (list (drover-test-session "s"))
    (save-window-excursion
      (delete-other-windows)
      (let ((origin (selected-window))
            (opened nil))
        (setf (alist-get 'fake drover--backends)
              (append (list :open (lambda (session other-window)
                                    (push (list (drover-session-id session) other-window (selected-window))
                                          opened)))
                      (alist-get 'fake drover--backends)))
        (drover-keys-test-in 'view "s"
          (let ((view (current-buffer)))
            (call-interactively #'drover-open-at-point)
            (should (equal (car opened) (list "s" nil origin)))
            (call-interactively #'drover-open-other-window)
            (let ((other (nth 2 (car opened))))
              (should-not (eq other origin))
              (should-not (nth 1 (car opened)))
              (select-window origin)
              (with-current-buffer view
                (let ((current-prefix-arg '(4)))
                  (call-interactively #'drover-open-at-point)))
              (should (equal (car opened) (list "s" nil other)))
              (should (= (length (window-list nil 'nomini)) 2)))))))))

(ert-deftest drover-keys-test-open-parent ()
  (drover-keys-test-with (list (drover-test-session "root")
                               (drover-test-session "child" :parent "root")
                               (drover-test-session "orphan" :parent "gone"))
    (drover-keys-test-in 'prompt "child"
      (call-interactively #'drover-open-parent)
      (should (equal drover-test-calls '((:open "root" nil)))))
    (drover-keys-test-in 'view "root"
      (should-error (call-interactively #'drover-open-parent) :type 'user-error))
    ;; A parent not listed opens by its identifier.
    (drover-keys-test-in 'view "orphan"
      (call-interactively #'drover-open-parent)
      (should (equal (car drover-test-calls) '(:open "gone" nil))))))

(ert-deftest drover-keys-test-open-subagent ()
  (drover-keys-test-with (list (drover-test-session "root")
                               (drover-test-session "only" :parent "root")
                               (drover-test-session "two")
                               (drover-test-session "idle" :parent "two" :status 'idle)
                               (drover-test-session "asking" :parent "two" :status 'waiting))
    (drover-keys-test-in 'view "root"
      (call-interactively #'drover-open-subagent)
      (should (equal drover-test-calls '((:open "only" nil)))))
    (setq drover-test-calls nil)
    (drover-keys-test-in 'view "two"
      (let ((offered nil))
        (cl-letf (((symbol-function 'drover-read-session)
                   (lambda (prompt sessions)
                     (should (equal prompt "Subagent: "))
                     (setq offered (mapcar #'drover-session-id sessions))
                     (cadr sessions))))
          (call-interactively #'drover-open-subagent))
        ;; Most urgent first.
        (should (equal offered '("asking" "idle")))
        (should (equal drover-test-calls '((:open "idle" nil))))))
    (drover-keys-test-in 'view "only"
      (should-error (call-interactively #'drover-open-subagent) :type 'user-error))))

(ert-deftest drover-keys-test-peek ()
  (drover-keys-test-with (list (drover-test-session "s"))
    (save-window-excursion
      (unwind-protect
          (drover-keys-test-in 'view "s"
            (call-interactively #'drover-peek)
            (should (equal drover-test-calls '((:preview "s"))))
            (with-current-buffer drover-peek-buffer
              (should (string-search "Session s" (buffer-string)))
              (should (string-search "Preview of s" (buffer-string)))))
        (when (get-buffer drover-peek-buffer)
          (kill-buffer drover-peek-buffer))))))

;;;; Lists

(ert-deftest drover-keys-test-toggle-subagents ()
  "`drover-toggle-subagents' cycles every view through all, active and no subagents."
  (drover-keys-test-with nil
    (let ((runs 0)
          (said nil))
      (add-hook 'drover-changed-hook (lambda () (cl-incf runs)))
      (cl-letf (((symbol-function 'current-message) (lambda () said))
                ((symbol-function 'message) (lambda (format &rest arguments)
                                              (setq said (apply #'format-message format arguments)))))
        (drover-keys-test-in 'view nil
          (should (eq drover-show-subagents 'active))
          (call-interactively #'drover-toggle-subagents)
          (should (eq drover-show-subagents 'none))
          (should (equal (current-message) "Hiding subagents"))
          (should (= runs 1))
          (with-temp-buffer
            ;; Every view follows.
            (should (eq drover-show-subagents 'none)))
          (call-interactively #'drover-toggle-subagents)
          (should (eq drover-show-subagents 'all))
          (should (equal (current-message) "Showing every subagent"))
          (call-interactively #'drover-toggle-subagents)
          (should (eq drover-show-subagents 'active))
          (should (equal (current-message) "Showing active subagents"))
          (should-not (local-variable-p 'drover-show-subagents))))
      (drover-keys-test-in 'list nil
        (let ((toggled 0))
          (setq-local drover-toggle-subagents-function (lambda () (interactive) (cl-incf toggled)))
          (call-interactively #'drover-toggle-subagents)
          (should (= toggled 1))
          (should (eq drover-show-subagents 'active))
          (should (= runs 3)))))))

(ert-deftest drover-keys-test-refresh ()
  (drover-keys-test-with (list (drover-test-session "s"))
    (let ((reverted nil)
          (session-buffer (generate-new-buffer " session")))
      (unwind-protect
          (progn
            (setf (alist-get 'fake drover--backends)
                  (append (list :buffer (lambda (_) session-buffer)) (alist-get 'fake drover--backends)))
            (with-current-buffer session-buffer
              (setq-local revert-buffer-function (lambda (&rest _) (push 'session reverted))))
            (drover-keys-test-in 'view "s"
              (setq-local revert-buffer-function (lambda (&rest _) (push 'list reverted)))
              (call-interactively #'drover-refresh))
            (drover-keys-test-in 'prompt "s"
              (setq-local revert-buffer-function (lambda (&rest _) (push 'prompt reverted)))
              (call-interactively #'drover-refresh))
            (with-current-buffer session-buffer
              (setq-local drover-session-at-point-function (lambda () (drover-find 'fake "s")))
              (call-interactively #'drover-refresh))
            ;; A prompt buffer refreshes its session's buffer.
            (should (equal (reverse reverted) '(list session session))))
        (kill-buffer session-buffer)))))

;;;; Burying quiet sessions

(defvar drover-keys-test-said nil
  "The messages shown, newest first.")

(defun drover-keys-test-buffer (id)
  "Return the buffer of the fake session ID, named after it between stars."
  (get-buffer (format "*%s*" id)))

(defmacro drover-keys-test-burying (sessions &rest body)
  "Run BODY with the fake backend serving SESSIONS, each with a buffer.
The buffer of a session is named after its identifier between stars
\(see `drover-keys-test-buffer'), and \"*work*\" and \"*other*\" are
two more buffers.  BODY runs in the one window of the frame, showing
\"*work*\", a frame large enough to split it a few times, its
messages going to `drover-keys-test-said'.  The buffers go afterwards,
and the windows and the size of the frame are restored."
  (declare (indent 1) (debug t))
  (let ((made (make-symbol "made"))
        (size (make-symbol "size")))
    `(drover-keys-test-with ,sessions
       (let ((,made nil)
             (,size (cons (frame-width) (frame-height)))
             (drover-keys-test-said nil)
             (split-height-threshold 0)
             (split-width-threshold nil))
         (unwind-protect
             (save-window-excursion
               (set-frame-size (selected-frame) 100 60)
               (dolist (name (append (mapcar (lambda (session) (format "*%s*" (drover-session-id session)))
                                             drover-test-sessions)
                                     '("*work*" "*other*")))
                 (push (get-buffer-create name) ,made))
               (setf (alist-get 'fake drover--backends)
                     (append (list :buffer (lambda (session) (drover-keys-test-buffer (drover-session-id session))))
                             (alist-get 'fake drover--backends)))
               (delete-other-windows)
               (switch-to-buffer "*work*")
               (cl-letf (((symbol-function 'message)
                          (lambda (format &rest arguments)
                            (push (apply #'format-message format arguments) drover-keys-test-said))))
                 ,@body))
           (set-frame-size (selected-frame) (car ,size) (cdr ,size))
           (dolist (buffer ,made)
             (when (buffer-live-p buffer)
               (kill-buffer buffer))))))))

(ert-deftest drover-keys-test-bury-hidden ()
  "Buffers no window shows go to the end of the buffer list, windows untouched.
Those of the sessions that need you stay where they are."
  (drover-keys-test-burying (list (drover-test-session "idle" :status 'idle)
                                  (drover-test-session "working" :status 'working)
                                  (drover-test-session "retrying" :status 'retrying)
                                  (drover-test-session "waiting" :status 'waiting)
                                  (drover-test-session "failed" :status 'failed)
                                  (drover-test-session "done" :status 'done))
    (let ((attention (mapcar #'drover-keys-test-buffer '("waiting" "failed" "done")))
          (quiet (mapcar #'drover-keys-test-buffer '("idle" "working" "retrying")))
          (window (selected-window)))
      (dolist (buffer attention)
        (bury-buffer buffer))
      (should (equal (drover--quiet-buffers) quiet))
      (call-interactively #'drover-bury-quiet-sessions)
      (should (equal (last (buffer-list) 6) (append attention quiet)))
      (should (equal (window-list nil 'nomini) (list window)))
      (should (eq (window-buffer window) (get-buffer "*work*")))
      (should (equal drover-keys-test-said '("Buried 3 sessions (0 windows restored)"))))))

(ert-deftest drover-keys-test-bury-shown ()
  "A window showing a quiet session goes back to what it showed before.
A window made for it goes, one reused shows its previous buffer, and one
showing a session that needs you stays."
  (drover-keys-test-burying (list (drover-test-session "idle" :status 'idle)
                                  (drover-test-session "working" :status 'working)
                                  (drover-test-session "waiting" :status 'waiting))
    (let* ((selected (selected-window))
           (made (display-buffer (drover-keys-test-buffer "idle") '(display-buffer-pop-up-window)))
           (reused (split-window selected))
           (asking (split-window selected)))
      (should (window-live-p made))
      (set-window-buffer asking (drover-keys-test-buffer "waiting"))
      (with-selected-window reused
        (switch-to-buffer "*other*")
        (display-buffer (drover-keys-test-buffer "working") '(display-buffer-same-window)))
      (should (eq (window-buffer reused) (drover-keys-test-buffer "working")))
      (call-interactively #'drover-bury-quiet-sessions)
      (should-not (window-live-p made))
      (should (eq (window-buffer reused) (get-buffer "*other*")))
      (should (eq (window-buffer asking) (drover-keys-test-buffer "waiting")))
      (should (eq (selected-window) selected))
      (should (eq (window-buffer selected) (get-buffer "*work*")))
      (should (equal drover-keys-test-said '("Buried 2 sessions (2 windows restored)"))))))

(ert-deftest drover-keys-test-bury-selected ()
  "The selected window is quit last, and stays selected.
A window quit while another is selected does not take the selection to
the window selected when it was made, nor does the selected window,
quit once that one is gone.  No window shows a quiet session after: one
that showed another before goes back further."
  (drover-keys-test-burying (list (drover-test-session "idle" :status 'idle)
                                  (drover-test-session "working" :status 'working)
                                  (drover-test-session "retrying" :status 'retrying))
    (let* ((selected (selected-window))
           (other (split-window selected))
           (made nil))
      (with-selected-window other
        (switch-to-buffer "*other*")
        (display-buffer (drover-keys-test-buffer "working") '(display-buffer-same-window))
        (display-buffer (drover-keys-test-buffer "idle") '(display-buffer-same-window))
        (setq made (display-buffer (drover-keys-test-buffer "retrying") '(display-buffer-pop-up-window))))
      (should (eq (nth 2 (window-parameter made 'quit-restore)) other))
      (should (eq (window-buffer other) (drover-keys-test-buffer "idle")))
      ;; Shown in the selected window while the one made was selected.
      (with-selected-window made
        (display-buffer (drover-keys-test-buffer "working")
                        `(display-buffer-in-previous-window (previous-window . ,selected))))
      (should (eq (window-buffer selected) (drover-keys-test-buffer "working")))
      (should (memq made (mapcar (lambda (parameter) (nth 2 (window-parameter selected parameter)))
                                 '(quit-restore quit-restore-prev))))
      (call-interactively #'drover-bury-quiet-sessions)
      (should-not (window-live-p made))
      (should (eq (window-buffer other) (get-buffer "*other*")))
      (should (eq (selected-window) selected))
      (should (eq (window-buffer selected) (get-buffer "*work*")))
      (should (equal drover-keys-test-said '("Buried 3 sessions (3 windows restored)"))))))

(ert-deftest drover-keys-test-bury-spares-lists-and-prompt ()
  "Drover's lists and prompt stay, and a list shows no second time.
A backend telling the prompt shows one of its sessions does not get it
buried."
  (drover-keys-test-burying (list (drover-test-session "idle" :status 'idle)
                                  (drover-test-session "prompted" :status 'idle))
    (let* ((list (selected-window))
           (prompt (split-window list))
           (session (split-window list))
           (list-buffer (get-buffer-create " drover list")))
      (unwind-protect
          (progn
            (with-current-buffer list-buffer
              (setq-local drover-view-p t))
            (with-current-buffer (drover-keys-test-buffer "prompted")
              (setq-local drover-prompt-mode t))
            (set-window-buffer list list-buffer)
            (set-window-buffer prompt (drover-keys-test-buffer "prompted"))
            ;; The session replaced the list there.
            (set-window-buffer session list-buffer)
            (set-window-prev-buffers session nil)
            (with-selected-window session
              (switch-to-buffer (drover-keys-test-buffer "idle")))
            (should (equal (drover--quiet-buffers) (list (drover-keys-test-buffer "idle"))))
            (bury-buffer (drover-keys-test-buffer "prompted"))
            (call-interactively #'drover-bury-quiet-sessions)
            (should (eq (window-buffer list) list-buffer))
            (should (eq (window-buffer prompt) (drover-keys-test-buffer "prompted")))
            (should (window-live-p session))
            (should-not (memq (window-buffer session) (list list-buffer (drover-keys-test-buffer "idle"))))
            (should (equal (last (buffer-list) 2)
                           (list (drover-keys-test-buffer "prompted") (drover-keys-test-buffer "idle"))))
            (should (equal drover-keys-test-said '("Buried 1 session (1 window restored)"))))
        (kill-buffer list-buffer)))))

(ert-deftest drover-keys-test-bury-last-window ()
  "The last window of a frame not made for the session stays, as the last frame.
It shows what it showed before, or another buffer, even dedicated; a
frame made for the session is deleted, but the last one."
  (drover-keys-test-burying (list (drover-test-session "idle" :status 'idle))
    (let ((window (selected-window))
          (idle (drover-keys-test-buffer "idle"))
          (deleted nil))
      ;; Shown in place of another buffer.
      (display-buffer idle '(display-buffer-same-window))
      (should (eq (window-buffer window) idle))
      (call-interactively #'drover-bury-quiet-sessions)
      (should (equal (window-list nil 'nomini) (list window)))
      (should (eq (window-buffer window) (get-buffer "*work*")))
      (cl-flet ((show ()
                  (set-window-dedicated-p window nil)
                  (set-window-buffer window idle)
                  (set-window-prev-buffers window nil)
                  (set-window-next-buffers window nil)))
        ;; Dedicated, without another buffer shown before, even when the
        ;; frame could go.
        (cl-letf (((symbol-function 'frame-deletable-p) (lambda (&optional _) t))
                  ((symbol-function 'delete-frame) (lambda (&optional frame _) (push frame deleted))))
          (show)
          (set-window-parameter window 'quit-restore nil)
          (set-window-dedicated-p window t)
          (call-interactively #'drover-bury-quiet-sessions)
          (should (equal (window-list nil 'nomini) (list window)))
          (should-not (eq (window-buffer window) idle))
          (should-not deleted)
          ;; A frame made for the session goes.
          (show)
          (set-window-parameter window 'quit-restore (list 'frame 'frame window idle))
          (call-interactively #'drover-bury-quiet-sessions)
          (should (equal deleted (list (selected-frame)))))
        ;; Not the last one.
        (show)
        (set-window-parameter window 'quit-restore (list 'frame 'frame window idle))
        (call-interactively #'drover-bury-quiet-sessions)
        (should (equal (window-list nil 'nomini) (list window)))
        (should-not (eq (window-buffer window) idle))))))

(ert-deftest drover-keys-test-bury-quiet-only ()
  "Quiet sessions are buried, of this host and others, and none needing you.
Not a buffer a session needing you shows too, nor one of a
conversation another backend tells needs you.  B applies while a quiet
session has a buffer."
  (drover-keys-test-burying (list (drover-test-session "idle" :status 'idle)
                                  (drover-test-session "remote" :status 'idle :host "core")
                                  (drover-test-session "shared" :status 'idle)
                                  (drover-test-session "asking" :status 'waiting :parent "shared")
                                  (drover-test-session "terminal" :status 'idle :engine 'fake :engine-id "x"))
    (setf (alist-get 'fake drover--backends)
          (append (list :buffer (lambda (session)
                                  (drover-keys-test-buffer (if (equal (drover-session-id session) "asking")
                                                               "shared"
                                                             (drover-session-id session)))))
                  (alist-get 'fake drover--backends)))
    (drover-test-register-simple 'other (list (drover-session-create :backend 'other :id "o" :status 'waiting
                                                                     :engine 'fake :engine-id "x")))
    (should (equal (drover--quiet-buffers) (list (drover-keys-test-buffer "idle") (drover-keys-test-buffer "remote"))))
    (should (drover--quiet-buffers t))
    (with-temp-buffer
      (should (member "B" (drover-keys-test-apt 'drover-dispatch))))
    (call-interactively #'drover-bury-quiet-sessions)
    (should (equal drover-keys-test-said '("Buried 2 sessions (0 windows restored)")))
    ;; Nothing quiet left with a buffer: B does not apply.
    (setq drover-test-sessions (seq-remove (lambda (session) (member (drover-session-id session) '("idle" "remote")))
                                           drover-test-sessions))
    ;; Gone as its backend reports it: the index holds what was reported.
    (drover-backend-changed 'fake "idle")
    (drover-backend-changed 'fake "remote")
    (should-not (drover--quiet-buffers))
    (should-not (drover--quiet-buffers t))
    (with-temp-buffer
      (should-not (member "B" (drover-keys-test-apt 'drover-dispatch))))
    (should-error (call-interactively #'drover-bury-quiet-sessions) :type 'user-error)))

(ert-deftest drover-keys-test-bury-buffers-at-once ()
  "A backend telling the buffers of its sessions at once is asked once, not by session.
As the proxy of another host tells its mirrors and OpenCode buffers;
those of its sessions needing you are spared."
  (drover-keys-test-burying (list (drover-test-session "idle" :status 'idle)
                                  (drover-test-session "mirrored" :status 'idle)
                                  (drover-test-session "asking" :status 'waiting))
    (let ((asked 0))
      (drover-test-register-simple
       'peer (list (drover-session-create :backend 'peer :id "mirrored" :host "core" :status 'idle)
                   (drover-session-create :backend 'peer :id "asking" :host "core" :status 'waiting)
                   (drover-session-create :backend 'peer :id "unshown" :host "core" :status 'idle))
       :remote "core"
       :buffer (lambda (_session) (error "Asked by session"))
       :buffers (lambda ()
                  (cl-incf asked)
                  (list (cons "mirrored" (drover-keys-test-buffer "mirrored"))
                        (cons "asking" (drover-keys-test-buffer "asking")))))
      (setf (alist-get 'fake drover--backends)
            (append (list :buffer (lambda (session)
                                    (and (equal (drover-session-id session) "idle") (drover-keys-test-buffer "idle"))))
                    (alist-get 'fake drover--backends)))
      (should (equal (sort (mapcar #'buffer-name (drover--quiet-buffers)) #'string<) '("*idle*" "*mirrored*")))
      (should (= asked 1)))))

(ert-deftest drover-keys-test-goal-of-other-hosts ()
  "G applies to a session of another host, connected.
That host runs the session's goal, as `drover-goal' asks it."
  (drover-keys-test-with (list (drover-test-session "here")
                               (drover-test-session "there" :host "core"))
    (let ((capable nil)
          (asked nil))
      (cl-letf (((symbol-function 'drover-remote-host-open-p)
                 (lambda (name) (push name asked) capable)))
        (drover-keys-test-in 'view "here"
          (should (member "G" (drover-keys-test-apt 'drover-dispatch))))
        (should-not asked)
        (drover-keys-test-in 'view "there"
          (should-not (member "G" (drover-keys-test-apt 'drover-dispatch))))
        (should (member "core" asked))
        (setq capable t)
        (drover-keys-test-in 'view "there"
          (should (member "G" (drover-keys-test-apt 'drover-dispatch))))))))

(ert-deftest drover-keys-test-has-subagents-from-the-index ()
  "Whether a session has subagents, its own backend's, is read from the index.
The sessions are listed only while older or archived sessions show,
which lists show too."
  (drover-keys-test-with (list (drover-test-session "p")
                               (drover-test-session "c" :parent "p")
                               (drover-test-session "q"))
    (let ((listed 0)
          (known (symbol-function 'drover-known-sessions)))
      (cl-letf (((symbol-function 'drover-known-sessions)
                 (lambda (&rest arguments)
                   (cl-incf listed)
                   (apply known arguments))))
        (should (drover--has-subagents-p (drover-find 'fake "p")))
        (should-not (drover--has-subagents-p (drover-find 'fake "q")))
        (should-not (drover--has-subagents-p (drover-find 'fake "c")))
        (should (zerop listed))
        (let ((drover-show-history t))
          (should-not (drover--has-subagents-p (drover-find 'fake "q")))
          (should (> listed 0)))))))

(ert-deftest drover-keys-test-new-session ()
  (drover-keys-test-with (list (drover-test-session "s" :directory "/work/s/")
                               (drover-test-session "nowhere"))
    (drover-keys-test-in 'view "s"
      (call-interactively #'drover-new-session))
    (drover-keys-test-in 'view "nowhere"
      (let ((default-directory "/work/list/"))
        (call-interactively #'drover-new-session)))
    (drover-keys-test-in 'view nil
      (let ((default-directory "/work/empty/"))
        (call-interactively #'drover-new-session)))
    (should (equal (reverse drover-test-calls)
                   '((:new "/work/s/") (:new "/work/list/") (:new "/work/empty/"))))))

(ert-deftest drover-keys-test-new-session-elsewhere ()
  "A session of another host starts one there like it; a prefix argument chooses the host.
Both through the remote layer, never in this host's directory."
  (drover-keys-test-with (list (drover-test-session "remote" :directory "/on/core/" :host "core"))
    (let ((asked nil))
      (let ((drover-new-session-elsewhere-function nil)
            (current-prefix-arg '(4)))
        (should (string-match-p "drover-remote-mode"
                                (cadr (should-error (call-interactively #'drover-new-session) :type 'user-error)))))
      (let ((drover-new-session-elsewhere-function nil))
        (drover-keys-test-in 'view "remote"
          (should (string-match-p "drover-remote-mode"
                                  (cadr (should-error (call-interactively #'drover-new-session)
                                                      :type 'user-error))))))
      (let ((drover-new-session-elsewhere-function (lambda (session like) (push (list session like) asked))))
        (drover-keys-test-in 'view "remote"
          (let ((current-prefix-arg '(4)))
            (call-interactively #'drover-new-session))
          (let ((default-directory "/work/here/"))
            (call-interactively #'drover-new-session))))
      (should (equal (mapcar (lambda (call) (list (drover-session-id (car call)) (cadr call))) (reverse asked))
                     '(("remote" nil) ("remote" t))))
      (should-not drover-test-calls)
      ;; This host chosen for it: here, never in its host's directory.
      (let ((default-directory "/work/here/"))
        (drover-new-session-here (drover-find 'fake "remote")))
      (should (equal drover-test-calls '((:new "/work/here/")))))))

(ert-deftest drover-keys-test-new-session-backend-choice ()
  (drover-keys-test-with nil
    (drover-register-backend 'other :label "Other" :sessions #'ignore
                             :new (lambda (directory) (push (list :other directory) drover-test-calls)))
    (with-temp-buffer
      (let ((default-directory "/work/"))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt candidates &rest _)
                     (should (equal (sort (mapcar #'car candidates) #'string<) '("Fake" "Other")))
                     "Other")))
          (call-interactively #'drover-new-session))))
    (should (equal drover-test-calls '((:other "/work/"))))
    (drover-unregister-backend 'other)
    (drover-unregister-backend 'fake)
    (with-temp-buffer
      (should-error (call-interactively #'drover-new-session) :type 'user-error))))

;;;; Following the session at point

(ert-deftest drover-keys-test-follow-mode ()
  (drover-keys-test-with (list (drover-test-session "a") (drover-test-session "b"))
    (save-window-excursion
      (delete-other-windows)
      (let ((opened nil))
        (setf (alist-get 'fake drover--backends)
              (append (list :open (lambda (session other-window)
                                    (push (list (drover-session-id session) other-window (selected-window))
                                          opened)))
                      (alist-get 'fake drover--backends)))
        (with-temp-buffer
          (insert "a\nb\n")
          (goto-char (point-min))
          (setq-local drover-view-p t
                      drover-session-at-point-function
                      (lambda () (drover-find 'fake (string (char-after (line-beginning-position))))))
          (switch-to-buffer (current-buffer))
          (let ((list-window (selected-window)))
            (drover-follow-mode)
            ;; Shown at once, in another window, the list staying selected.
            (should (= (length opened) 1))
            (pcase-let ((`(,id ,other-window ,window) (car opened)))
              (should (equal id "a"))
              (should-not other-window)
              (should-not (eq window list-window))
              (should (window-live-p window)))
            (should (eq (selected-window) list-window))
            ;; Moving within the same session shows nothing new.
            (run-hooks 'post-command-hook)
            (should (= (length opened) 1))
            (forward-line 1)
            (run-hooks 'post-command-hook)
            (should (equal (mapcar #'car opened) '("b" "a")))
            ;; The same window serves again.
            (should (eq (nth 2 (car opened)) (nth 2 (cadr opened))))
            (drover-follow-mode -1)
            (forward-line -1)
            (run-hooks 'post-command-hook)
            (should (= (length opened) 2))))))))

(ert-deftest drover-keys-test-follow-window-function ()
  (drover-keys-test-with (list (drover-test-session "a"))
    (save-window-excursion
      (delete-other-windows)
      (let* ((chosen (split-window))
             (opened nil))
        (setf (alist-get 'fake drover--backends)
              (append (list :open (lambda (_session _other-window) (push (selected-window) opened)))
                      (alist-get 'fake drover--backends)))
        (drover-keys-test-in 'view "a"
          (setq-local drover-main-window-function (lambda () chosen))
          (drover-follow-mode)
          (should (equal opened (list chosen)))
          (drover-follow-mode -1))))))

;;;; Prompt commands

(ert-deftest drover-keys-test-prompt-commands ()
  (drover-keys-test-with nil
    (drover-keys-test-in 'prompt nil
      (let ((commands '((drover-prompt-send . send) (drover-prompt-schedule . schedule)
                        (drover-prompt-clear . clear)
                        (drover-prompt-attach . attach) (drover-prompt-slash . slash)
                        (drover-prompt-mention . mention) (drover-prompt-revert . revert)
                        (drover-prompt-revert-cancel . revert-cancel)
                        (drover-prompt-copy-block . copy-block) (drover-prompt-agent . agent)
                        (drover-prompt-model . model) (drover-prompt-provider . provider) (drover-prompt-effort . effort)
                        (drover-prompt-directory . directory)
                        (drover-prompt-last-answer . last-answer)
                        (drover-prompt-open-link . open-link)
                        (drover-compact . compact) (drover-fork . fork))))
        (pcase-dolist (`(,command . ,_) commands)
          (call-interactively command))
        (should (equal (mapcar #'car (reverse drover-keys-test-actions)) (mapcar #'cdr commands)))
        (should (seq-every-p (lambda (entry) (eq (nth 1 entry) (current-buffer)))
                             drover-keys-test-actions))))
    (with-temp-buffer
      (should-error (call-interactively #'drover-prompt-send) :type 'user-error))))

;;;; The dispatch menu

(defconst drover-keys-test-dispatch-layout
  '(("Sessions" ("j" "B" "b" "l" "L" "p" "S" "$"))
    ("Prompt" ("\"" "N" "E" "'" "#"))
    ("Session settings" ("!" "J" "M"))
    ("Task" ("n" "F" "T" "I" "&" "W"))
    ("Prompt runs" ("a" "m" "P" "e" "d"))
    ("Input" ("RET"))
    ("Conversation" ("C" "f" "H" "." "*" "t"))
    ("Session" ("o" "u" "c" "v" "R" "A" "<tab>" "K" "s") ("+" "g" "r" "x" "z" "Z" "D" "G" "h")))
  "The groups of `drover-dispatch' outside lists, and the keys of their columns.
Neither the view settings, which apply while a list is in sight, nor the
prompt keys editing or reading a prompt buffer show there.")

(defconst drover-keys-test-dispatch-view-layout
  '(("View" ("= o" "= r" "= g" "- f"))
    ("Field" ("= u") ("= O") ("= z") ("= p" "- p") ("= s") ("= a" "- a") ("= m" "- m") ("= v" "- v")
     ("= H" "- H") ("- h") ("= d" "- d") ("= f") ("= c"))
    ("Columns" ("- b" "- x" "- +" "- c" "- k") ("- s" "- $" "- g" "- #")))
  "The groups of the view settings, and the keys of their columns or rows.
The Field group is a table, a row a field: its filter, then its column;
the subagents, older and archived sessions shown first, as filters.")

(ert-deftest drover-keys-test-dispatch-layout ()
  "The menu has no Global group: each group is titled after what it does.
The view settings show where a list is in sight, the prompt keys in
prompt buffers."
  (cl-flet ((layout (groups)
              (mapcar (lambda (group) (cons (car group) (mapcar (lambda (column) (mapcar #'car column))
                                                                (cdr group))))
                      groups)))
    (with-temp-buffer
      (let ((groups (drover-keys-test-menu 'drover-dispatch)))
        (should (equal (layout groups) drover-keys-test-dispatch-layout))
        (should-not (assoc "Global" groups))
        ;; One key, one command.
        (let ((keys (mapcan #'cdr (drover-keys-test-keys 'drover-dispatch))))
          (should (equal keys (delete-dups (copy-sequence keys)))))))
    (drover-keys-test-with (list (drover-test-session "s"))
      (drover-keys-test-in 'view "s"
        (let ((groups (layout (drover-keys-test-menu 'drover-dispatch))))
          (should (equal (seq-filter (lambda (group) (assoc (car group) drover-keys-test-dispatch-view-layout))
                                     groups)
                         drover-keys-test-dispatch-view-layout))
          ;; In a list, the Input group holds Send alone.
          (should (equal (assoc "Input" groups) '("Input" ("M-RET"))))
          (should (equal (assoc "Conversation" groups) '("Conversation" ("C" "f" "H" "." "*" "t"))))))
      (drover-keys-test-in 'prompt "s"
        (let ((groups (layout (drover-keys-test-menu 'drover-dispatch))))
          (should (equal (assoc "Input" groups)
                         '("Input" ("RET" "S-<return>" "i" "k") ("/" "@" "y"))))
          (should (equal (assoc "Conversation" groups)
                         '("Conversation" ("U" "Y" "C" "f" "H" "." "*" "t" "O"))))
          (should-not (assoc "Field" groups)))))))

(defun drover-keys-test-layout-suffixes (layout)
  "Return the suffix specifications of LAYOUT, a transient layout.
The groups LAYOUT includes by name are searched too."
  (mapcan (lambda (child)
            (cond ((and child (symbolp child))
                   (drover-keys-test-layout-suffixes (transient--get-layout child)))
                  ((vectorp child) (drover-keys-test-layout-suffixes child))
                  ((consp child) (list child))))
          (aref layout 2)))

(defun drover-keys-test-defined-keys (prefix)
  "Return every entry PREFIX defines, as (KEY COMMAND . PROPERTIES).
Entries an :if may leave out are among them, and those other packages
added."
  (mapcar (lambda (spec)
            (let ((properties (cdr spec)))
              (cl-list* (key-description (kbd (plist-get properties :key)))
                        (plist-get properties :command)
                        properties)))
          (drover-keys-test-layout-suffixes (transient--get-layout prefix))))

(defun drover-keys-test-conflicts (prefix)
  "Return the keys of PREFIX that conflict, with their commands.
Two entries conflict when they share a key, but RET, Send or Open, never
both shown as their predicates are opposite, or when the key of one is
the prefix of the other's, which would hide it."
  (let* ((entries (drover-keys-test-defined-keys prefix))
         (conflicts nil))
    (dolist (key (delete-dups (mapcar #'car entries)))
      (let ((uses (seq-filter (lambda (entry) (equal (car entry) key)) entries)))
        (unless (or (null (cdr uses))
                    (and (equal key "RET")
                         (equal (mapcar #'cadr uses) '(drover-prompt-send drover-open-at-point))
                         (eq (plist-get (cddr (nth 0 uses)) :if-not) 'drover-dispatch-list-return-p)
                         (eq (plist-get (cddr (nth 1 uses)) :if) 'drover-dispatch-list-return-p)))
          (push (cons key (mapcar #'cadr uses)) conflicts))))
    (pcase-dolist (`(,key ,command . ,_) entries)
      (pcase-dolist (`(,other ,other-command . ,_) entries)
        (let ((a (kbd key)) (b (kbd other)))
          (when (and (< (length a) (length b)) (equal a (substring b 0 (length a))))
            (push (list key command other-command) conflicts)))))
    (nreverse conflicts)))

(ert-deftest drover-keys-test-dispatch-keys-unique ()
  "No key of the menu runs two commands, in any group, shown or not."
  (should-not (drover-keys-test-conflicts 'drover-dispatch))
  (should-not (drover-keys-test-conflicts 'drover-view))
  ;; The View menu's keys are the dispatch menu's, for the same commands.
  (let ((entries (drover-keys-test-defined-keys 'drover-dispatch)))
    (pcase-dolist (`(,key ,command . ,_) (drover-keys-test-defined-keys 'drover-view))
      (unless (eq command 'transient-quit-one)
        (should (equal (cadr (assoc key entries)) command)))))
  ;; A duplicate, or a key hiding another, is found.
  (unwind-protect
      (progn
        (transient-append-suffix 'drover-dispatch "p" '("=o" "Duplicate" ignore) t)
        (transient-append-suffix 'drover-dispatch "p" '("=" "Prefix" ignore-error) t)
        (let ((conflicts (drover-keys-test-conflicts 'drover-dispatch)))
          (should (member '("= o" ignore drover-view--sort-by) conflicts))
          (should (member '("=" ignore-error drover-view--sort-by) conflicts))))
    (transient-remove-suffix 'drover-dispatch 'ignore)
    (transient-remove-suffix 'drover-dispatch 'ignore-error)))

(ert-deftest drover-keys-test-prefix-before-the-menu ()
  "A prefix typed before the menu's key is left for the command chosen in it, as one typed in the menu is.
The menu, a transient prefix, took it as its own, and the command
chosen next got none: C-u C-' h handed off as h does.  Left as
`prefix-arg', the command loop gives it to the next command.  (In a
keyboard macro, the command chosen got it already, so the keys do not
show the fault: the menu's state does.)"
  (drover-test-with-backend nil
    (dolist (arg '((4) (16) 3 nil))
      (let ((prefix-arg nil))
        (unwind-protect
            (let ((current-prefix-arg arg))
              (call-interactively #'drover-dispatch)
              (should (eq (oref transient--prefix command) 'drover-dispatch))
              (should (equal prefix-arg arg)))
          (setq prefix-arg nil)
          (transient--emergency-exit))))))

(ert-deftest drover-keys-test-dispatch-commands ()
  "Each key of the menu runs the command of the shared key tables."
  (dolist (entry '(("j" . drover-next) ("B" . drover-bury-quiet-sessions) ("b" . drover-select)
                   ("\"" . drover-prompt-dwim)
                   ("N" . drover-prompt-org-task) ("n" . drover-task-start) ("F" . drover-task-finish)
                   ("T" . drover-task-review-how)
                   ("I" . drover-task-link-session) ("W" . drover-task-sweep) ("&" . drover-fanout) ("G" . drover-goal) ("'" . drover-prompt-toggle) ("l" . drover-list)
                   ("L" . drover-list-side) ("p" . drover-select-project) ("S" . drover-search)
                   ("a" . drover-prompt-agent)
                   ("m" . drover-prompt-model) ("P" . drover-prompt-provider) ("e" . drover-prompt-effort)
                   ("d" . drover-prompt-directory) ("C" . drover-compact) ("f" . drover-fork)
                   ("." . drover-prompt-last-answer) ("O" . drover-prompt-open-link)
                   ("RET" . drover-prompt-send) ("S-<return>" . drover-prompt-schedule)
                   ("k" . drover-prompt-clear)
                   ("i" . drover-prompt-attach) ("/" . drover-prompt-slash)
                   ("@" . drover-prompt-mention) ("U" . drover-prompt-revert)
                   ("Y" . drover-prompt-revert-cancel) ("y" . drover-prompt-copy-block)
                   ("w" . drover-toggle-auto-bury) ("!" . drover-toggle-notify)
                   ("J" . drover-toggle-background-work) ("M" . drover-toggle-stall-watch)))
    (should (eq (plist-get (cdr (transient-get-suffix 'drover-dispatch (car entry))) :command)
                (cdr entry))))
  ;; The view settings, the View menu's.
  (dolist (entry '(("=o" . drover-view--sort-by) ("=r" . drover-view--sort-order)
                   ("=g" . drover-view--group-by) ("=u" . drover-toggle-subagents)
                   ("=O" . drover-view--history) ("=z" . drover-view--archived)
                   ("-f" . drover-view--follow) ("=p" . drover-view--filter-project)
                   ("=s" . drover-view--filter-statuses) ("=a" . drover-view--filter-agent)
                   ("=m" . drover-view--filter-model) ("=v" . drover-view--filter-provider)
                   ("=H" . drover-view--filter-harness) ("-H" . drover-view--column-harness)
                   ("=h" . drover-view--filter-host) ("-h" . drover-view--column-host)
                   ("=d" . drover-view--filter-since) ("-d" . drover-view--column-age)
                   ("=f" . drover-view--filter-search) ("=c" . drover-filter-clear)
                   ("-p" . drover-view--column-location) ("-a" . drover-view--column-agent)
                   ("-m" . drover-view--column-model) ("-v" . drover-view--column-provider)
                   ("-b" . drover-view--column-branch) ("-x" . drover-view--column-context)
                   ("-+" . drover-view--column-changes) ("-c" . drover-view--column-created) ("-k" . drover-view--column-cache)
                   ("-s" . drover-view--column-summary)
                   ("-$" . drover-view--column-cost) ("-g" . drover-view--column-goal) ("-#" . drover-view--column-attempt) ("$" . drover-usage)))
    (should (eq (plist-get (cdr (transient-get-suffix 'drover-dispatch (car entry))) :command)
                (cdr entry))))
  ;; Every session key runs the command `drover-session-map' binds it to,
  ;; but V, the View menu, whose settings the menu shows itself.
  (should-not (ignore-errors (transient-get-suffix 'drover-dispatch "V")))
  (map-keymap (lambda (event command)
                (unless (eq command 'drover-view)
                  (should (eq (plist-get (cdr (transient-get-suffix 'drover-dispatch
                                                                    (key-description (vector event))))
                                         :command)
                              command))))
              drover-session-map))

(ert-deftest drover-keys-test-dispatch-elsewhere ()
  "Outside lists and prompt buffers, only the global commands apply.
With drover's prompt as the default prompt buffer, as by default, the
agent, model, effort and directory of the next prompt are among them."
  (drover-keys-test-with (list (drover-test-session "s"))
    (with-temp-buffer
      ;; The side list of items toggles from anywhere, as the sidebar does.
      (should (equal (drover-keys-test-apt 'drover-dispatch) '("j" "b" "l" "L" "p" "S" "$" "\"" "'" "#" "W" "*")))
      (setq drover-default-prompt-buffer-function
            (eval (car (get 'drover-default-prompt-buffer-function 'standard-value)) t))
      (should (equal (drover-keys-test-apt 'drover-dispatch)
                     '("j" "b" "l" "L" "p" "S" "$" "\"" "'" "#" "W" "a" "m" "P" "e" "d" "*"))))))

(defun drover-keys-test-description (function)
  "Return what description FUNCTION gives in `drover-dispatch' set up here."
  (let ((transient--prefix (transient--init-prefix 'drover-dispatch (list :scope (drover--context)))))
    (substring-no-properties (funcall function))))

(ert-deftest drover-keys-test-dispatch-pending-prompts ()
  "E withdraws a pending prompt of the session at point, their count beside it.
It applies only while the session has some, in lists and in its buffer."
  (drover-keys-test-with (list (drover-test-session "s") (drover-test-session "t"))
    (let ((counts '(("s" . 2) ("t" . 0)))
          (withdrawn nil))
      (setf (alist-get 'fake drover--backends)
            (append (list :pending-prompts (lambda (session)
                                             (alist-get (drover-session-id session) counts nil nil #'equal))
                          :edit-pending (lambda (session) (push (drover-session-id session) withdrawn)))
                    (alist-get 'fake drover--backends)))
      (dolist (kind '(view list prompt))
        (drover-keys-test-in kind "s"
          (should (member "E" (drover-keys-test-apt 'drover-dispatch)))
          (should (equal (drover-keys-test-description #'drover--dispatch-pending-description)
                         "Edit pending 2")))
        (drover-keys-test-in kind "t"
          (should-not (member "E" (drover-keys-test-apt 'drover-dispatch)))
          (should (equal (drover-keys-test-description #'drover--dispatch-pending-description)
                         "Edit pending"))))
      (drover-keys-test-in 'view "s"
        (call-interactively #'drover-edit-pending-prompt)
        (should (equal withdrawn '("s"))))
      (drover-keys-test-in 'view "t"
        (should-error (call-interactively #'drover-edit-pending-prompt) :type 'user-error))
      ;; A backend without it offers nothing.
      (setf (alist-get 'fake drover--backends)
            (cl-loop for (key value) on (alist-get 'fake drover--backends) by #'cddr
                     unless (memq key '(:edit-pending :pending-prompts))
                     append (list key value)))
      (drover-keys-test-in 'view "s"
        (should (zerop (drover-pending-prompts (drover-find 'fake "s"))))
        (should-not (member "E" (drover-keys-test-apt 'drover-dispatch)))))))

(ert-deftest drover-keys-test-dispatch-stop-actions ()
  "X stops the actions on several sessions, shown only while one runs, with its progress."
  (drover-keys-test-with nil
    (let ((drover--bulk-jobs nil))
      (with-temp-buffer
        (should-not (assoc "X" (car (cdr (assoc "Sessions" (drover-keys-test-menu 'drover-dispatch))))))
        (push (drover--bulk-make :verb "Archiving" :total 2202 :settled 340) drover--bulk-jobs)
        (should (assoc "X" (car (cdr (assoc "Sessions" (drover-keys-test-menu 'drover-dispatch))))))
        (should (equal (drover-keys-test-description #'drover--dispatch-stop-description)
                       "Stop actions Archiving 340/2202"))
        (should (equal (drover-actions-progress) "Archiving 340/2202"))
        ;; The echo area names the keys, through the menu.
        (let ((map (make-sparse-keymap))
              (global (current-global-map)))
          (keymap-set map "C-'" #'drover-dispatch)
          (use-global-map map)
          (unwind-protect
              (progn
                (should (equal (drover-dispatch-keys #'drover-stop-actions) "C-' X"))
                (should (equal (drover--stop-actions-keys) "C-' X")))
            (use-global-map global)))
        (should (equal (drover--stop-actions-keys) "M-x drover-stop-actions"))
        (should (eq (plist-get (cdr (transient-get-suffix 'drover-dispatch "X")) :command)
                    'drover-stop-actions))))))

(ert-deftest drover-keys-test-dispatch-key-names ()
  "The echo area and hints name the menu's key as Emacs's help does, or as the user says."
  (let ((map (make-sparse-keymap))
        (global (current-global-map))
        (drover-dispatch-key nil))
    (should-not (drover-dispatch-key-description))
    (should-not (drover-dispatch-keys #'drover-stop-actions))
    ;; A name stands without a key, as the key Emacs knows may be none.
    (let ((drover-dispatch-key "Caps Lock"))
      (should (equal (drover-dispatch-key-description) "Caps Lock")))
    (keymap-set map "C-'" #'drover-dispatch)
    (use-global-map map)
    (unwind-protect
        (progn
          (should (equal (drover-dispatch-key-description) "C-'"))
          ;; In the face of keys in help, as `substitute-command-keys' gives them.
          (should (equal-including-properties (drover-dispatch-key-description t)
                                              (substitute-command-keys "\\[drover-dispatch]")))
          ;; The key Emacs's help names, of several.
          (keymap-set map "<f19>" #'drover-dispatch)
          (should (equal (drover-dispatch-key-description)
                         (substitute-command-keys "\\[drover-dispatch]")))
          (let ((drover-dispatch-key "Caps Lock"))
            (should (equal (drover-dispatch-key-description) "Caps Lock"))
            (should (eq (get-text-property 0 'face (drover-dispatch-key-description t))
                        'help-key-binding))
            (should (equal (drover-dispatch-keys #'drover-stop-actions) "Caps Lock X"))
            (should (equal (drover--stop-actions-keys) "Caps Lock X"))))
      (use-global-map global))))

(ert-deftest drover-keys-test-dispatch-closing-keys ()
  "Each key opening the menu closes it, but the keys of its own entries."
  (let ((map (make-sparse-keymap))
        setups)
    (keymap-set map "C-'" #'drover-dispatch)
    (keymap-set map "<f19>" #'drover-dispatch)
    (keymap-set map "s-'" #'drover-dispatch)
    ;; A key of an entry keeps its command: of a group in a group, of a
    ;; group included by name, of a hidden group, written otherwise.
    (dolist (key '("j" "M-RET" "= m" "q" "2" "<tab>" "C-m"))
      (keymap-set map key #'drover-dispatch))
    (with-temp-buffer
      (use-local-map map)
      (cl-letf (((symbol-function 'transient-setup)
                 (lambda (name &rest arguments) (push (cons name arguments) setups))))
        (call-interactively #'drover-dispatch)))
    (should (equal (car (car setups)) 'drover-dispatch))
    (should (equal (sort (mapcar #'key-description drover--dispatch-close-keys) #'string<)
                   '("<f19>" "C-'" "s-'")))
    (let ((entries (drover--dispatch-close-entries nil)))
      (should (= (length entries) 3))
      (should (equal (sort (mapcar (lambda (entry) (plist-get (cdr entry) :key)) entries) #'string<)
                     '("<f19>" "C-'" "s-'")))
      (dolist (entry entries)
        (should (eq (plist-get (cdr entry) :command) 'transient-quit-one))))
    ;; Opened by none, as with M-x, nothing closes it but the usual keys.
    (with-temp-buffer
      (use-local-map (make-sparse-keymap))
      (let ((global (current-global-map)))
        (use-global-map (make-sparse-keymap))
        (unwind-protect
            (cl-letf (((symbol-function 'transient-setup) #'ignore))
              (call-interactively #'drover-dispatch))
          (use-global-map global))))
    (should-not drover--dispatch-close-keys)
    (should-not (drover--dispatch-close-entries nil))))

(ert-deftest drover-keys-test-menu-keys ()
  "The keys of a menu's entries are those transient finds in it."
  (let ((keys (drover--menu-keys 'drover-dispatch))
        (defined (drover-keys-test-defined-keys 'drover-dispatch)))
    (should (equal (sort (mapcar #'key-description keys) #'string<)
                   (sort (mapcar #'car defined) #'string<)))
    (dolist (entry defined)
      (should (transient-get-suffix 'drover-dispatch (car entry))))
    ;; An included group's, a hidden group's, and none of the opening keys.
    (dolist (key '("= m" "q" "0"))
      (should (member (key-parse key) keys)))
    (should-not (member (key-parse "C-'") keys))))

(ert-deftest drover-keys-test-dispatch-prompt-entries ()
  "The prompt's entries open it from anywhere, but from the prompt itself."
  (should (equal (cdr (assoc "Prompt" (drover-keys-test-keys 'drover-dispatch)))
                 '("\"" "N" "E" "'" "#")))
  ;; Autoloaded: the menu opens without loading the prompt.
  (dolist (command '(drover-prompt-dwim drover-prompt-org-task drover-prompt-toggle))
    (should (commandp command))
    (should (or (featurep 'drover-prompt)
                (equal (cadr (symbol-function command)) "drover-prompt"))))
  (drover-keys-test-with nil
    (with-temp-buffer
      (setq-local drover-prompt-mode t)
      (let ((apt (drover-keys-test-apt 'drover-dispatch)))
        (should-not (member "\"" apt))
        (should (member "'" apt))))))

(ert-deftest drover-keys-test-dispatch-task-prompt ()
  "n starts a task, F finishes it, N writes its prompt, G sets its goal, on the Org task point refers to.
That is the heading point is on or under, an agenda entry, or a link to a
heading in any buffer, but drover's prompt; the Task group names it."
  (require 'org-agenda)
  (cl-flet ((apt-p (key) (member key (drover-keys-test-apt 'drover-dispatch)))
            (title () (car (seq-find (lambda (group) (string-prefix-p "Task" (car group)))
                                     (drover-keys-test-keys 'drover-dispatch)))))
    (drover-keys-test-with nil
      (with-temp-buffer
        (dolist (key '("n" "N" "F" "G"))
          (should-not (apt-p key)))
        (let ((org-mode-hook nil))
          (org-mode))
        (insert "Before\n* TODO Ship it :tag:\nbody\n")
        ;; Above the first heading, no task.
        (goto-char (point-min))
        (dolist (key '("n" "N" "F" "G"))
          (should-not (apt-p key)))
        (should (equal (title) "Task"))
        (goto-char (point-max))
        (dolist (key '("n" "N" "F" "G"))
          (should (apt-p key)))
        (should (equal (title) "Task Ship it"))
        (setq-local drover-prompt-mode t)
        (dolist (key '("n" "N" "F" "G"))
          (should-not (apt-p key)))
        (should (equal (title) "Task"))
        (setq-local drover-prompt-mode nil)
        (let ((heading (copy-marker (save-excursion (goto-char (point-min)) (forward-line 1) (point)))))
          ;; An entry of the agenda.
          (with-temp-buffer
            (org-agenda-mode)
            (let ((inhibit-read-only t))
              (insert "Daily agenda\n" (propertize "  TODO Ship it\n" 'org-hd-marker heading)))
            (goto-char (point-min))
            (should-not (apt-p "N"))
            (forward-line 1)
            (dolist (key '("n" "N" "F" "G"))
              (should (apt-p key)))
            (should (equal (title) "Task Ship it")))))
      ;; A link to a heading, outside Org.
      (with-temp-buffer
        (insert "Next: [[id:T1][Check the roof]]\n")
        (goto-char (point-min))
        (should-not (apt-p "N"))
        (search-forward "Check")
        (dolist (key '("n" "N" "F" "G"))
          (should (apt-p key)))
        (should (equal (title) "Task Check the roof"))))))

(defconst drover-keys-test-view-keys
  '("= o" "= r" "= g" "= u"
    "= p" "- p" "= s" "= a" "- a" "= m" "- m" "= v" "- v" "= H" "- H" "- h" "= d" "- d" "= f" "= c"
    "- b" "- x" "- +" "- c" "- k" "- s" "- $" "- g" "- #")
  "The keys of the view settings that apply in one of drover's views.
Older and archived sessions need a backend keeping them, and follow mode
a list in a window.")

(ert-deftest drover-keys-test-dispatch-in-view ()
  (drover-keys-test-with (list (drover-test-session "s" :status 'working :requests '((:kind question :summary "?"))
                                                    :parent "root")
                               (drover-test-session "root")
                               (drover-test-session "sub" :parent "s"))
    (drover-keys-test-in 'view "s"
      (should (equal (drover-keys-test-apt 'drover-dispatch)
                     (append '("j" "b" "l" "L" "p" "S" "$" "\"" "'" "#" "!" "J" "M" "W" "C" "f" "*"
                               "o" "u" "c" "v" "A" "K" "+" "g" "r" "x" "z" "G")
                             drover-keys-test-view-keys
                             '("C-n" "C-p" "M-n" "M-p" "M-<" "M->" "1" "RET")))))
    ;; Off a session, only what needs none.
    (drover-keys-test-in 'view nil
      (should (equal (drover-keys-test-apt 'drover-dispatch)
                     (append '("j" "b" "l" "L" "p" "S" "$" "\"" "'" "#" "W" "*" "+" "g")
                             drover-keys-test-view-keys
                             '("C-n" "C-p" "M-n" "M-p" "M-<" "M->" "1"))))
      ;; Moving between groups needs groups.
      (setq drover-group-by nil)
      (should-not (member "M-n" (drover-keys-test-apt 'drover-dispatch))))))

(ert-deftest drover-keys-test-dispatch-session-state ()
  "Session commands apply when the session's state allows them."
  (drover-keys-test-with (list (drover-test-session "done" :status 'done)
                               (drover-test-session "idle" :status 'idle))
    (drover-keys-test-in 'view "done"
      (let ((apt (drover-keys-test-apt 'drover-dispatch)))
        (should (member "s" apt))
        (dolist (key '("A" "K" "u" "c"))
          (should-not (member key apt)))))
    (drover-keys-test-in 'view "idle"
      (should-not (member "s" (drover-keys-test-apt 'drover-dispatch))))
    ;; A backend lacking an operation leaves its key inapt.
    (setf (alist-get 'fake drover--backends)
          (append (list :rename nil :delete nil :fork nil :compact nil :preview nil :new nil)
                  (alist-get 'fake drover--backends)))
    (drover-keys-test-in 'view "done"
      (let ((apt (drover-keys-test-apt 'drover-dispatch)))
        (dolist (key '("r" "x" "C" "f" "v" "+"))
          (should-not (member key apt)))
        (should (member "z" apt))))))

(ert-deftest drover-keys-test-dispatch-answer-in-tree ()
  "A applies to a session with a request in its tree, its own or a subagent's at any depth."
  (let ((request '((:kind question :summary "Which color?"))))
    (drover-keys-test-with (list (drover-test-session "root" :status 'working)
                                 (drover-test-session "mid" :parent "root" :status 'working)
                                 (drover-test-session "deep" :parent "mid" :status 'waiting :since 1.0
                                                      :requests request)
                                 (drover-test-session "own" :status 'waiting :since 2.0 :requests request)
                                 (drover-test-session "none" :status 'working)
                                 (drover-test-session "none-kid" :parent "none" :status 'working))
      ;; From a view's row, a list's, and a session's own buffer alike.
      (dolist (kind '(view list nil))
        (drover-keys-test-in kind "root"
          (should (member "A" (drover-keys-test-apt 'drover-dispatch))))
        (drover-keys-test-in kind "deep"
          (should (member "A" (drover-keys-test-apt 'drover-dispatch))))
        (drover-keys-test-in kind "own"
          (should (member "A" (drover-keys-test-apt 'drover-dispatch))))
        (drover-keys-test-in kind "none"
          (should-not (member "A" (drover-keys-test-apt 'drover-dispatch)))))
      ;; A backend that answers nothing leaves it inapt.
      (setf (alist-get 'fake drover--backends)
            (append (list :respond nil) (alist-get 'fake drover--backends)))
      (drover-keys-test-in 'view "root"
        (should-not (member "A" (drover-keys-test-apt 'drover-dispatch)))))))

(ert-deftest drover-keys-test-dispatch-archive ()
  "z archives a session not archived, by its backend or by drover, and restores one archived.
Z wraps up a session not archived whose conversation is known and which
takes prompts."
  (drover-keys-test-with (list (drover-test-session "s"))
    (drover-keys-test-in 'view "s"
      (let ((apt (drover-keys-test-apt 'drover-dispatch)))
        (should (member "z" apt))
        ;; Its conversation is not known, nor does it take prompts.
        (should-not (member "Z" apt))))
    (drover-test-with-state
      (drover-test-register-simple 'shown (list (drover-session-create :backend 'shown :id "t"
                                                                       :engine 'claude-code :engine-id "c")
                                                (drover-session-create :backend 'shown :id "u"))
                                   :submit #'ignore)
      (with-temp-buffer
        (setq-local drover-view-p t)
        (setq-local drover-session-at-point-function (lambda () (drover-find 'shown "t")))
        ;; Its backend has no archive: drover archives it.
        (let ((apt (drover-keys-test-apt 'drover-dispatch)))
          (should (member "z" apt))
          (should (member "Z" apt)))
        (should (equal (drover--dispatch-archive-description) "Archive"))
        (drover-archive-session (drover-find 'shown "t"))
        ;; z restores it; it cannot be wrapped up again.
        (let ((apt (drover-keys-test-apt 'drover-dispatch)))
          (should (member "z" apt))
          (should-not (member "Z" apt)))
        (should (equal (drover--dispatch-archive-description) "Unarchive"))
        ;; Of a conversation not known yet, it cannot.
        (setq-local drover-session-at-point-function (lambda () (drover-find 'shown "u")))
        (let ((apt (drover-keys-test-apt 'drover-dispatch)))
          (should-not (member "z" apt))
          (should-not (member "Z" apt)))))))

(ert-deftest drover-keys-test-dispatch-handoff ()
  "h hands an item off from a session whose backend takes the prompts drover submits."
  (drover-keys-test-with (list (drover-test-session "s"))
    (drover-keys-test-in 'view "s"
      (should-not (member "h" (drover-keys-test-apt 'drover-dispatch))))
    (setf (alist-get 'fake drover--backends)
          (append (list :submit #'ignore) (alist-get 'fake drover--backends)))
    (dolist (kind '(view list prompt))
      (drover-keys-test-in kind "s"
        (should (member "h" (drover-keys-test-apt 'drover-dispatch)))))
    (drover-keys-test-in 'view nil
      (should-not (member "h" (drover-keys-test-apt 'drover-dispatch))))
    ;; On rows selected, it acts on each: their last replies are handed off.
    (drover-keys-test-in 'view nil
      (setq-local drover-selected-sessions-function
                  (lambda () (list (drover-find 'fake "s") (drover-test-session "other"))))
      (should (member "h" (drover-keys-test-apt 'drover-dispatch))))
    ;; It runs where the list is, and takes the region where the user is.
    (let ((suffix (seq-find (lambda (suffix) (eq (oref suffix command) 'drover-handoff))
                            (cdr (drover-keys-test-in 'view "s" (drover-keys-test-suffixes 'drover-dispatch))))))
      (should (equal (oref suffix key) "h"))
      (should (eq (oref suffix advice*) 'drover--dispatch-handoff)))
    (should (commandp 'drover-handoff))))

(ert-deftest drover-keys-test-dispatch-in-foreign-list ()
  "In a list drover does not draw, =u toggles its subagents, if it does.
Drover's view settings apply only while one of drover's views shows."
  (drover-keys-test-with (list (drover-test-session "s"))
    (drover-keys-test-in 'list "s"
      (let ((apt (drover-keys-test-apt 'drover-dispatch)))
        (should (member "v" apt))
        (dolist (key '("= u" "= o" "- l"))
          (should-not (member key apt))))
      (setq-local drover-toggle-subagents-function #'ignore)
      (let ((apt (drover-keys-test-apt 'drover-dispatch)))
        (should (member "= u" apt))
        (should-not (member "= o" apt)))
      ;; Its subagents are its own: drover's mode is not shown as its.
      (should-not (drover-keys-test-highlighted (drover-keys-test-value "=u" 'drover-dispatch))))))

(ert-deftest drover-keys-test-dispatch-in-prompt ()
  (drover-keys-test-with (list (drover-test-session "s" :status 'working))
    (drover-keys-test-in 'prompt "s"
      (should (equal (drover-keys-test-apt 'drover-dispatch)
                     '("j" "b" "l" "L" "p" "S" "$" "\"" "'" "#" "!" "J" "M" "W" "a" "m" "P" "e" "d"
                       "RET" "S-<return>" "i" "k" "/" "@" "y" "U" "Y" "C" "f" "." "*" "O"
                       "o" "K" "+" "g" "r" "x" "z" "G"))))))

(ert-deftest drover-keys-test-dispatch-prompt-from-list ()
  "In a list, the session's settings apply to its buffer, its prompt does not.
Agent, model, effort, directory and the last answer act on the buffer
of the session at point; the prompt keys work on what a prompt buffer
shows, so they apply only there."
  (drover-keys-test-with (list (drover-test-session "s"))
    (let ((session-buffer (generate-new-buffer " session")))
      (unwind-protect
          (progn
            (setf (alist-get 'fake drover--backends)
                  (append (list :buffer (lambda (_) session-buffer)) (alist-get 'fake drover--backends)))
            (with-current-buffer session-buffer
              (drover-prompt-define 'revert (drover-keys-test-action 'revert))
              (drover-prompt-define 'agent (drover-keys-test-action 'agent))
              (drover-prompt-define 'fork (drover-keys-test-action 'fork)))
            (drover-keys-test-in 'view "s"
              (let ((apt (drover-keys-test-apt 'drover-dispatch)))
                (dolist (key '("a" "f"))
                  (should (member key apt)))
                (dolist (key '("k" "U" "Y" "m"))
                  (should-not (member key apt)))
                ;; RET opens the session at point: the list sends nothing.
                (should (equal (mapcar (lambda (suffix) (oref suffix command))
                                       (seq-filter (lambda (suffix) (and (equal (oref suffix key) "RET")
                                                                         (not (oref suffix inactive))))
                                                   (cdr (drover-keys-test-suffixes 'drover-dispatch))))
                               '(drover-open-at-point))))
              (should-error (call-interactively #'drover-prompt-revert) :type 'user-error)
              (should-not drover-keys-test-actions)
              (call-interactively #'drover-prompt-agent)
              (should (equal drover-keys-test-actions (list (list 'agent session-buffer))))
              ;; Forking in a list forks the whole session.
              (call-interactively #'drover-fork)
              (should (equal drover-test-calls '((:fork "s"))))))
        (kill-buffer session-buffer)))))

(ert-deftest drover-keys-test-dispatch-default-prompt-buffer ()
  (drover-keys-test-with nil
    (let ((default (generate-new-buffer " default")))
      (unwind-protect
          (progn
            (with-current-buffer default
              (dolist (action '(agent model effort directory send))
                (drover-prompt-define action (drover-keys-test-action action))))
            (setq drover-default-prompt-buffer-function (lambda () default))
            (with-temp-buffer
              (should (equal (drover-keys-test-apt 'drover-dispatch)
                             '("j" "b" "l" "L" "p" "S" "$" "\"" "'" "#" "W" "a" "m" "P" "e" "d" "*")))
              (call-interactively #'drover-prompt-model)
              (should (equal drover-keys-test-actions (list (list 'model default)))))
            ;; Deciding what applies never calls the function, which may
            ;; create its buffer: opening the menu must not.
            (let ((calls 0))
              (setq drover-default-prompt-buffer-function (lambda () (cl-incf calls) default))
              (with-temp-buffer
                (should (member "a" (drover-keys-test-apt 'drover-dispatch)))
                (should (= calls 0)))))
        (kill-buffer default)))))

(ert-deftest drover-keys-test-menus-keep-other-windows ()
  "Menus open in a window of their own, closed by the key that opens them, and q."
  (let (setups)
    (cl-letf (((symbol-function 'transient-setup)
               (lambda (name &rest arguments) (push (cons name arguments) setups))))
      (with-temp-buffer
        (setq-local drover-view-p t)
        (call-interactively #'drover-dispatch)
        (call-interactively #'drover-view)))
    (should (= (length setups) 2))
    (dolist (setup setups)
      (should (equal (plist-get (nthcdr 3 setup) :display-action) drover-menu-display-action))))
  (should (eq (plist-get (cdr (transient-get-suffix 'drover-view "V")) :command)
              'transient-quit-one))
  ;; q closes every menu of drover's, as C-g does.
  (require 'drover-prompt)
  (require 'drover-usage-report)
  (dolist (menu '(drover-dispatch drover-view drover-usage-menu drover-prompt-options-menu))
    (ert-info ((symbol-name menu))
      (should (equal (assoc "q" (mapcar (lambda (entry) (list (car entry) (cadr entry)))
                                        (drover-keys-test-defined-keys menu)))
                     '("q" transient-quit-one)))
      (should (eq (plist-get (cdr (transient-get-suffix menu "q")) :command) 'transient-quit-one))))
  ;; A bottom side window, such as the prompt's, stays shown with the menu.
  (save-window-excursion
    (delete-other-windows)
    (let* ((prompt (generate-new-buffer " prompt"))
           (menu (generate-new-buffer " menu")))
      (unwind-protect
          (progn
            (display-buffer prompt '((display-buffer-in-side-window) (side . bottom) (slot . 0)))
            (should (window-live-p (display-buffer menu drover-menu-display-action)))
            (should (get-buffer-window prompt)))
        (kill-buffer prompt)
        (kill-buffer menu)))))

(ert-deftest drover-keys-test-dispatch-extension-points ()
  "Others place their commands relative to drover's keys.
Ways to pick a session or prompt chain after ', the prompt's last,
before the scheduled prompts of #, or after b; other lists of sessions
go after p, more prompt commands after O."
  (unwind-protect
      (progn
        (transient-append-suffix 'drover-dispatch "'" '("%" "Percent" ignore))
        (transient-append-suffix 'drover-dispatch "b" '("|" "Pick" ignore))
        (transient-append-suffix 'drover-dispatch "p" '("^" "Lists" ignore))
        (transient-append-suffix 'drover-dispatch "O" '("~" "Other" ignore))
        ;; In a prompt buffer, where every prompt key shows.
        (drover-keys-test-with nil
          (drover-keys-test-in 'prompt nil
            (let ((keys (mapcan #'cdr (drover-keys-test-keys 'drover-dispatch t))))
              (cl-flet ((follows (before after)
                          (equal (cadr (member before keys)) after)))
                (should (follows "b" "|"))
                (should (follows "|" "l"))
                (should (follows "\"" "N"))
                (should (follows "N" "E"))
                (should (follows "E" "'"))
                (should (follows "'" "%"))
                (should (follows "%" "#"))
                (should (follows "p" "^"))
                (should (follows "O" "~")))))))
    ;; Keys drover's menu has none of: removing one removes the first.
    (dolist (key '("%" "|" "^" "~"))
      (transient-remove-suffix 'drover-dispatch key))))

(ert-deftest drover-keys-test-dispatch-scope-computed-once ()
  "Setting up the menu asks for the session at point once."
  (drover-keys-test-with (list (drover-test-session "s"))
    (let ((asked 0))
      (with-temp-buffer
        (setq-local drover-view-p t
                    drover-session-at-point-function (lambda () (cl-incf asked) (drover-find 'fake "s")))
        (drover-keys-test-menu 'drover-dispatch)
        (should (= asked 1))))))

;;;; Laying out the menus

(defun drover-keys-test-block (&rest columns)
  "Return the layouts of a block of COLUMNS, each (WIDTH . ENTRIES).
Each column is titled \"T\" and holds ENTRIES lines WIDTH wide."
  (drover--menu-block-layouts
   (mapcar (lambda (column) (cons "T" (make-list (cdr column) (make-string (car column) ?x))))
           columns)))

(defun drover-keys-test-laid-out (blocks width)
  "Return the lines of BLOCKS laid out at most WIDTH wide, and their plan.
The value is (PLAN . LINES)."
  (let ((plan (drover--menu-plan blocks width)))
    (cons plan (with-temp-buffer
                 (drover--menu-insert blocks plan)
                 (split-string (string-remove-suffix "\n" (buffer-string)) "\n")))))

(ert-deftest drover-keys-test-menu-layout ()
  "Groups fill columns of balanced height, in as few lines as the width allows."
  (let ((small (drover-keys-test-block '(10 . 5)))
        (split (drover-keys-test-block '(10 . 5) '(10 . 5))))
    ;; Side by side when wide enough.
    (should (equal (car (drover-keys-test-laid-out (list small small small) 100)) '(((0) (0) (0)))))
    ;; Under each other, in one column, when not: as low as three rows,
    ;; and fewer.
    (should (equal (car (drover-keys-test-laid-out (list small small small) 10)) '(((0 0 0)))))
    ;; Two columns of balanced height: 13 lines.
    (pcase-let ((`(,plan . ,lines) (drover-keys-test-laid-out (list small small small) 22)))
      (should (= (length plan) 1))
      (should (= (length (car plan)) 2))
      (should (= (length lines) 13)))
    ;; A column continued shows beside its first, lower, or under it,
    ;; narrower, as the room asks.
    (should (equal (car (drover-keys-test-laid-out (list split) 100)) '(((0)))))
    (should (equal (car (drover-keys-test-laid-out (list split) 15)) '(((1)))))
    ;; Stacked where it makes no column higher.
    (let ((tall (drover-keys-test-block '(10 . 12))))
      (should (equal (car (drover-keys-test-laid-out (list tall split) 100)) '(((0) (1))))))
    ;; Wider than the window, a group still shows, alone in its row.
    (let ((wide (drover-keys-test-block '(60 . 2))))
      (pcase-let ((`(,plan . ,lines) (drover-keys-test-laid-out (list small wide small) 40)))
        (should (equal plan '(((0)) ((0)) ((0)))))
        ;; Each row its lines, an empty line between.
        (should (= (length lines) (+ 6 1 3 1 6)))))
    ;; Rows of columns, when one row would be higher: a wide group
    ;; leaves no room beside it for the columns after it.
    (let ((wide (drover-keys-test-block '(30 . 2))))
      (should (equal (car (drover-keys-test-laid-out (list small small wide small small) 30))
                     '(((0) (0)) ((0)) ((0) (0))))))
    (should-not (drover--menu-plan nil 80))))

(ert-deftest drover-keys-test-menu-plan-kept ()
  "A plan made for blocks of the same sizes is not made again."
  (let ((drover--menu-plans nil)
        (made 0)
        (anew (symbol-function 'drover--menu-plan-anew))
        (blocks (list (drover-keys-test-block '(10 . 5)) (drover-keys-test-block '(12 . 3) '(8 . 4))
                      (drover-keys-test-block '(20 . 2))))
        ;; Other texts of the same sizes.
        (alike (list (drover-keys-test-block '(10 . 5)) (drover-keys-test-block '(12 . 3) '(8 . 4))
                     (drover-keys-test-block '(20 . 2)))))
    (cl-letf (((symbol-function 'drover--menu-plan-anew)
               (lambda (&rest arguments)
                 (cl-incf made)
                 (apply anew arguments))))
      (let ((plan (drover--menu-plan blocks 40)))
        (should (= made 1))
        (should (equal plan (funcall anew blocks 40)))
        (should (equal (drover--menu-plan alike 40) plan))
        (should (= made 1))
        (should (equal (drover--menu-plan blocks 100) (funcall anew blocks 100)))
        (should (= made 2))
        (dotimes (width (* 2 drover--menu-plans-kept))
          (drover--menu-plan blocks (+ 200 width)))
        (should (= (length drover--menu-plans) drover--menu-plans-kept))))))

(ert-deftest drover-keys-test-menu-layout-sizes ()
  "A layout is as wide and high as its lines once inserted, though not made for it."
  (random "drover menu layouts")
  (dotimes (_ 50)
    (let ((block (mapcar (lambda (index)
                           (cons (if (zerop index) "Title" "")
                                 (mapcar (lambda (_) (make-string (1+ (random 14)) ?x))
                                         (number-sequence 0 (random 6)))))
                         (number-sequence 0 (random 3)))))
      (dolist (layout (drover--menu-block-layouts block))
        (let ((lines (with-temp-buffer
                       (drover--menu-insert (list (list layout)) '(((0))))
                       (split-string (string-remove-suffix "\n" (buffer-string)) "\n"))))
          (should (= (car layout) (apply #'max 0 (mapcar #'string-width lines))))
          (should (= (cadr layout) (length lines)))
          (should-not (seq-some (lambda (line) (string-suffix-p " " line)) lines)))))))

(ert-deftest drover-keys-test-menu-insert ()
  "Columns are aligned, titles first, no line padded at its end."
  (let ((a (drover--menu-block-layouts '(("A" " a1" " a2"))))
        (b (drover--menu-block-layouts '(("B" " b1"))))
        (c (drover--menu-block-layouts '(("C" " c1") ("" " c2")))))
    (should (equal (cdr (drover-keys-test-laid-out (list a b) 100)) '("A    B" " a1   b1" " a2")))
    ;; An empty line parts groups under each other: B's last, A's a2.
    (should (equal (cdr (drover-keys-test-laid-out (list a b c) 9))
                   '("A    B" " a1   b1" " a2" "     C" "      c1" "      c2")))
    (should (equal (cdr (drover-keys-test-laid-out (list c) 100)) '("C" " c1   c2")))))

;;;; Drawing the menus

(defun drover-keys-test-render (prefix)
  "Return the lines of PREFIX's suffixes as its menu would draw them here."
  (let* ((setup (drover-keys-test-suffixes prefix))
         (transient--prefix (car setup))
         (transient--suffixes (cdr setup))
         (transient--predicate-map (transient--make-predicate-map)))
    (mapcar (lambda (suffix)
              (let ((transient--pending-group (oref suffix parent)))
                (substring-no-properties (transient-format suffix))))
            (seq-filter (lambda (suffix)
                          (and (drover-keys-test--own-p suffix) (not (oref suffix inactive))))
                        transient--suffixes))))

(ert-deftest drover-keys-test-menus-draw ()
  (let ((zone (getenv "TZ")))
    (unwind-protect
        (drover-keys-test-with (list (drover-test-session "s" :project "drover"))
          (set-time-zone-rule "UTC")
          (drover-keys-test-in 'view "s"
            (let ((dispatch (drover-keys-test-render 'drover-dispatch)))
              (should (member " j Next" dispatch))
              (should (member " l List" dispatch))
              (should (member " =o sort urgency" dispatch))
              ;; The prompt keys editing a prompt buffer show there alone.
              (should-not (member " k Clear" dispatch))
              (should-not (member " S-<return> Schedule" dispatch))
              ;; In a list, RET opens the session rather than send.
              (should (member " RET Open" dispatch))
              (should-not (member " RET Send" dispatch))
              (should (member " C-n Next session" dispatch))
              ;; One entry shows the ten digits opening sessions by number.
              (should (member " 1…9 0 Open by number" dispatch)))
            (drover-keys-test-in 'prompt "s"
              (let ((dispatch (drover-keys-test-render 'drover-dispatch)))
                (should (member " k Clear" dispatch))
                (should (member " S-<return> Schedule" dispatch))))
            ;; The order of the layout is checked elsewhere.
            ;; The filters and the columns of fields with both show their
            ;; key and value alone, in the row naming the field.
            (should (seq-set-equal-p (drover-keys-test-render 'drover-view)
                                     '(" =o sort urgency" " =r order [asc|desc]" " =g group status"
                                       " -f follow [off|on]" " =u [all|active|none]"
                                       " =O [hidden|shown]" " =z [hidden|shown]"
                                       " =p any" " -p shown" " =s any" " =a any" " -a shown"
                                       " =m any" " -m shown" " =v any" " -v shown" " =H any" " -H shown"
                                       " -h shown" " =d any" " -d shown" " =f any" " =c clear"
                                       " -b branch" " -x context" " -+ changes" " -c created" " -k cache"
                                       " -s summary" " -$ cost" " -g goal" " -# attempt")))
            (setq drover-filter (list :project "drover" :statuses '(waiting done) :agent "build"
                                      :provider "Anthropic" :harness 'fake :since (- (float-time) 7200))
                  drover-sort-by 'updated
                  drover-sort-descending t
                  drover-group-by nil)
            (let ((view (drover-keys-test-render 'drover-view)))
              (dolist (line '(" =o sort last activity" " =g group nothing" " =p drover"
                              " =s needs you or done" " =a build" " =v Anthropic"
                              " =H Fake"
                              " =d since 2h"
                              " =f any"))
                (should (member line view)))
              ;; The dispatch menu shows the same values on the same keys.
              (dolist (line view)
                (should (member line (drover-keys-test-render 'drover-dispatch)))))))
      (set-time-zone-rule zone))))

;;;; The table of fields

(defun drover-keys-test-render-menu (prefix width)
  "Return the lines of the menu of PREFIX as drawn here, WIDTH columns wide."
  (let* ((setup (drover-keys-test-suffixes prefix))
         (transient--prefix (car setup))
         (transient--layout (transient--init-suffixes prefix))
         (transient--suffixes (transient--flatten-suffixes transient--layout))
         (transient--predicate-map (transient--make-predicate-map))
         (transient--shadowed-buffer (current-buffer))
         (transient--window nil))
    (cl-letf (((symbol-function 'drover--menu-width) (lambda () width)))
      (with-temp-buffer
        (transient--insert-groups)
        (split-string (string-trim-right (substring-no-properties (buffer-string))) "\n")))))

(defconst drover-keys-test-field-rows
  '(("project" "=p" :project "drover" "-p" location)
    ("status" "=s" :statuses (done) nil nil)
    ("agent" "=a" :agent "build" "-a" agent)
    ("model" "=m" :model "opus" "-m" model)
    ("provider" "=v" :provider "Anthropic" "-v" provider)
    ("harness" "=H" :harness fake "-H" harness)
    ("host" "=h" :host ("core") "-h" host)
    ("updated" "=d" :since nil "-d" age)
    ("text" "=f" :search "auth" nil nil))
  "The rows of the table of fields: (LABEL FILTER MEMBER VALUE COLUMN FIELD).
FILTER sets MEMBER of `drover-filter', VALUE one it may take; COLUMN lets
the list show FIELD, or hides it.")

(defun drover-keys-test-row-keys (menu)
  "Return the keys of the rows of the table of fields in MENU, set up here."
  (mapcar (lambda (row) (mapcar #'car row))
          (cdr (assoc "Field" (drover-keys-test-menu menu)))))

(ert-deftest drover-keys-test-field-rows ()
  "Each field shows in a row, its filter then its column, on the same letter.
The infixes of a row set what the filter and column keys set before
they shared it: a member of the filter, and the fields the list hides."
  (drover-keys-test-with (list (drover-test-session "a" :project "drover" :agent "build" :model "opus"
                                                    :provider-name "Anthropic"))
    (with-temp-buffer
      (setq-local drover-view-p t)
      (let ((drover-hosts-function (lambda () '("core"))))
        (should (equal (drover-keys-test-row-keys 'drover-view)
                       (append '(("= u") ("= O") ("= z"))
                               (mapcar (pcase-lambda (`(,_ ,filter ,_ ,_ ,column ,_))
                                         (mapcar (lambda (key) (key-description (kbd key)))
                                                 (delq nil (list filter column))))
                                       drover-keys-test-field-rows)
                               '(("= c")))))
        (pcase-dolist (`(,label ,filter ,member ,value ,column ,field) drover-keys-test-field-rows)
          (ert-info (label)
            (pcase-let ((`(,_ . ,infix) (drover-keys-test-setting filter)))
              ;; The row names the field, the infix filters it.
              (should (equal (transient--get-description (oref infix parent)) label))
              (should (eq (oref infix filter-key) member)))
            (when value
              (drover-set-filter member value)
              (should (equal (plist-get drover-filter member) value))
              (should-not (equal (drover-keys-test-value filter) "any")))
            (drover-filter-clear)
            (should (equal (drover-keys-test-value filter) "any"))
            (when column
              (pcase-let ((`(,_ . ,infix) (drover-keys-test-setting column)))
                (should (equal (transient--get-description (oref infix parent)) label)))
              (should (equal (drover-keys-test-value column) "shown"))
              (drover-keys-test-choose column)
              (should (equal drover-list-hidden-fields (list field)))
              (should (equal (drover-keys-test-value column) "hidden"))
              (drover-keys-test-choose column)
              (should-not drover-list-hidden-fields))))))))

(ert-deftest drover-keys-test-field-table-aligned ()
  "The table of fields lines its filters up, and its columns, under their titles.
Beside each other or one under the other, its two halves align alike:
each row's cells are as far from its name as the titles from the
table's title, the names one column in."
  (drover-keys-test-with (list (drover-test-session "s"))
    (with-temp-buffer
      (setq-local drover-view-p t)
      (drover-set-filter :project "drover")
      (let ((drover-hosts-function (lambda () '("core"))))
        (pcase-dolist (`(,width ,halves) '((60 1) (160 2)))
          (ert-info ((format "%d columns" width))
            (let* ((lines (drover-keys-test-render-menu 'drover-view width))
                   (title (seq-find (lambda (line) (string-match-p "Field +Filter +Column" line)) lines))
                   (field (string-search "Field" title))
                   (filter (- (string-search "Filter" title) field))
                   (column (- (string-search "Column" title) field))
                   (starts nil))
              (pcase-dolist (`(,label ,key ,_ ,_ ,switch ,_) drover-keys-test-field-rows)
                (ert-info (label)
                  (let* ((line (seq-find (lambda (line) (string-match-p (concat "\\_<" label " +" key " ") line))
                                         lines))
                         (start (1- (string-match (concat "\\_<" label " +" key " ") line))))
                    (push start starts)
                    (should (= (- (string-search (concat key " ") line start) start) filter))
                    (when switch
                      (should (= (- (string-search (concat switch " ") line start) start) column))))))
              ;; In one column, or in two halves side by side.
              (should (= (length (delete-dups starts)) halves))
              (should (seq-find (lambda (line) (string-search "=p drover" line)) lines)))))))))

(defconst drover-keys-test-menu-heights
  '((view 160 17) (view 240 14) (prompt-list 160 19) (prompt-list 240 14)
    (elsewhere 160 10) (elsewhere 240 10) (view-menu 160 8))
  "The most lines each menu takes, where, as wide: (WHERE WIDTH LINES).
In one of drover's lists, in a prompt buffer with a list in sight, in
another buffer, and the View menu, a session at point with a long
title.  The menus took 18 and 14 lines in a list at 160 and 240
columns, 17 and 13 in a prompt buffer and in another buffer, the View
menu 8.  A prompt buffer with a list in sight
shows the List group's entry opening sessions by number, a line more
at 160 columns.  Work through, t, made the Conversation group a line
longer, and the menus at 160 columns a line longer, 17 lines in a list
and 19 in a prompt buffer with a list in sight: every column was
full.  How it works, T, made the menu in a list at 240 columns a line
longer, as high as in a prompt buffer.")

(ert-deftest drover-keys-test-menu-heights ()
  "The menus take few lines: the settings of a field share a row."
  (drover-keys-test-with (list (drover-test-session "s" :status 'working :project "drover"
                                                    :title "Fix the login redirect after the OAuth callback")
                               (drover-test-session "sub" :parent "s"))
    (let ((list (generate-new-buffer " list")))
      (unwind-protect
          (save-window-excursion
            (delete-other-windows)
            (with-current-buffer list
              (setq-local drover-view-p t))
            (pcase-dolist (`(,where ,width ,bound) drover-keys-test-menu-heights)
              (ert-info ((format "%s at %d" where width))
                (cl-flet ((lines (kind prefix)
                            (drover-keys-test-in kind "s"
                              (drover-keys-test-render-menu prefix width))))
                  (let ((lines (pcase where
                                 ('view (lines 'view 'drover-dispatch))
                                 ('prompt-list
                                  (let ((side (split-window)))
                                    (set-window-buffer side list)
                                    (prog1 (lines 'prompt 'drover-dispatch)
                                      (delete-window side))))
                                 ('elsewhere (lines nil 'drover-dispatch))
                                 ('view-menu (lines 'view 'drover-view)))))
                    (should (<= (length lines) bound))
                    (should (<= (apply #'max (mapcar #'string-width lines)) width)))))))
        (kill-buffer list)))))

;;;; The menu README shows

(defconst drover-keys-test-readme
  (expand-file-name "../README.org" (file-name-directory (or load-file-name buffer-file-name default-directory)))
  "The file whose example shows the menu.")

(defun drover-keys-test-readme-menu ()
  "Return the lines of the menu README shows, as drawn now.
A session's buffer is current, a list in sight, the menu 160 columns
wide."
  ;; Loaded by the menu otherwise, over the definitions below.
  (require 'drover-items)
  (let ((list (generate-new-buffer " list"))
        (drover-bury-handed-off t))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (drover-keys-test-with (list (drover-test-session "s" :project "drover"))
            (drover-set-filter :project "drover")
            (with-current-buffer list
              (setq-local drover-view-p t))
            (cl-letf (((symbol-function 'drover--option-value)
                       (lambda (action)
                         (alist-get action '((agent "build") (model "Opus 5.5" . t) (provider "Anthropic")
                                             (effort "max" . t) (directory "~/src/drover")))))
                      ((symbol-function 'drover-items-shown-p) #'always)
                      ((symbol-function 'drover-items-list-of)
                       (lambda (_) (list :items (make-list 4 (list :title "Item" :status 'open))))))
              (drover-keys-test-in 'prompt "s"
                (set-window-buffer (split-window) list)
                (drover-keys-test-render-menu 'drover-dispatch 160)))))
      (kill-buffer list))))

(defun drover-keys-test-readme-example ()
  "Return the bounds of the menu's example in the current buffer, README's."
  (goto-char (point-min))
  (search-forward "160 columns wide, it reads:")
  (re-search-forward "^#\\+begin_example\n")
  (cons (point)
        (progn (re-search-forward "^#\\+end_example")
               (match-beginning 0))))

(defun drover-keys-test-readme-write ()
  "Write the menu as drawn now into README.  Run by make readme-menu."
  (with-temp-file drover-keys-test-readme
    (insert-file-contents drover-keys-test-readme)
    (pcase-let ((`(,start . ,end) (drover-keys-test-readme-example)))
      (delete-region start end)
      (goto-char start)
      (insert (string-join (drover-keys-test-readme-menu) "\n") "\n"))))

(ert-deftest drover-keys-test-readme-menu ()
  "README shows the menu as drawn: when it changed, make readme-menu writes it."
  (should (equal (with-temp-buffer
                   (insert-file-contents drover-keys-test-readme)
                   (pcase-let ((`(,start . ,end) (drover-keys-test-readme-example)))
                     (split-string (buffer-substring start end) "\n" t)))
                 (drover-keys-test-readme-menu))))

;;;; The View menu

(defun drover-keys-test-setting (key &optional menu)
  "Return the infix on KEY of MENU, `drover-view' by default, set up here.
The value is (PREFIX-OBJECT . SUFFIX), for `drover-keys-test-choose'."
  (let ((setup (drover-keys-test-suffixes (or menu 'drover-view))))
    (cons (car setup) (seq-find (lambda (suffix) (equal (oref suffix key) key)) (cdr setup)))))

(defun drover-keys-test-choose (key &optional menu)
  "Change the setting of KEY in MENU, `drover-view' by default, as pressing KEY would."
  (pcase-let* ((`(,prefix . ,infix) (drover-keys-test-setting key menu))
               (transient--prefix prefix))
    (cl-letf (((symbol-function 'transient--show) #'ignore))
      (transient-infix-set infix (transient-infix-read infix)))))

(defun drover-keys-test-value (key &optional menu)
  "Return the value the infix of KEY in MENU shows, with its faces.
MENU is `drover-view' by default."
  (pcase-let* ((`(,prefix . ,infix) (drover-keys-test-setting key menu))
               (transient--prefix prefix))
    (transient-format-value infix)))

(defun drover-keys-test-highlighted (string)
  "Return the parts of STRING in the face `transient-value'."
  (let ((parts nil)
        (position 0))
    (while (setq position (text-property-any position (length string) 'face 'transient-value string))
      (let ((end (or (next-single-property-change position 'face string) (length string))))
        (push (substring-no-properties string position end) parts)
        (setq position end)))
    (nreverse parts)))

(ert-deftest drover-keys-test-view-layout ()
  (drover-keys-test-with nil
    (with-temp-buffer
      (setq-local drover-view-p t)
      (should (equal (drover-keys-test-keys 'drover-view)
                     '(("View" "= o" "= r" "= g" "- f")
                       ("Field" "= u" "= O" "= z" "= p" "- p" "= s" "= a" "- a" "= m" "- m" "= v" "- v"
                        "= H" "- H" "- h" "= d" "- d" "= f" "= c")
                       ("Columns" "- b" "- x" "- +" "- c" "- k" "- s" "- $" "- g" "- #"))))
      ;; Hosts are filtered once there are others, in the row of the host.
      (let ((drover-hosts-function (lambda () '("core"))))
        (should (member '("= h" "- h")
                        (mapcar (lambda (row) (mapcar #'car row))
                                (cdr (assoc "Field" (drover-keys-test-menu 'drover-view)))))))
      ;; One key, one setting.
      (let ((keys (mapcan #'cdr (drover-keys-test-keys 'drover-view t))))
        (should (equal keys (delete-dups (copy-sequence keys)))))
      ;; Older sessions need a backend keeping them.
      (should-not (member "= O" (drover-keys-test-apt 'drover-view)))
      (setf (alist-get 'fake drover--backends)
            (append (list :history #'ignore) (alist-get 'fake drover--backends)))
      (should (member "= O" (drover-keys-test-apt 'drover-view)))
      ;; Archived sessions too, or drover's archive holding some.
      (should-not (member "= z" (drover-keys-test-apt 'drover-view)))
      (setf (alist-get 'fake drover--backends)
            (append (list :archived #'ignore) (alist-get 'fake drover--backends)))
      (should (member "= z" (drover-keys-test-apt 'drover-view))))))

(ert-deftest drover-keys-test-view-only-in-views ()
  (with-temp-buffer
    (should-error (drover-view) :type 'user-error)
    (drover-session-keys-mode)
    (should-error (drover-view) :type 'user-error)))

(ert-deftest drover-keys-test-view-defaults ()
  "The View menu shows the default view: no groups, last activity first."
  (drover-keys-test-with nil
    (let ((drover-group-by (eval (car (get 'drover-group-by 'standard-value)) t))
          (drover-sort-by (eval (car (get 'drover-sort-by 'standard-value)) t))
          (drover-sort-descending (eval (car (get 'drover-sort-descending 'standard-value)) t)))
      (with-temp-buffer
        (setq-local drover-view-p t)
        (let ((view (drover-keys-test-render 'drover-view)))
          (dolist (line '(" =o sort last activity" " =r order [asc|desc]" " =g group nothing"))
            (should (member line view))))
        (should (equal (drover-keys-test-highlighted (drover-keys-test-value "=o")) '("last activity")))
        (should (equal (drover-keys-test-highlighted (drover-keys-test-value "=r")) '("desc")))
        (should (equal (drover-keys-test-highlighted (drover-keys-test-value "=g")) '("nothing")))))))

(ert-deftest drover-keys-test-view-sort-and-group ()
  (drover-keys-test-with nil
    (let ((runs 0))
      (add-hook 'drover-changed-hook (lambda () (cl-incf runs)))
      (with-temp-buffer
        (setq-local drover-view-p t)
        (should (equal (drover-keys-test-highlighted (drover-keys-test-value "=o")) '("urgency")))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (prompt candidates &rest _)
                     (should (equal prompt "Sort by (default urgency): "))
                     (should (equal candidates (mapcar #'cdr drover-sort-labels)))
                     "last activity")))
          (drover-keys-test-choose "=o"))
        (should (eq drover-sort-by 'updated))
        (should (= runs 1))
        (should (equal (drover-keys-test-highlighted (drover-keys-test-value "=o")) '("last activity")))
        ;; The order shows both values, the current one highlighted.
        (should (equal (substring-no-properties (drover-keys-test-value "=r")) "[asc|desc]"))
        (should (equal (drover-keys-test-highlighted (drover-keys-test-value "=r")) '("asc")))
        (drover-keys-test-choose "=r")
        (should drover-sort-descending)
        (should (eq drover-sort-by 'updated))
        (should (equal (drover-keys-test-highlighted (drover-keys-test-value "=r")) '("desc")))
        (drover-keys-test-choose "=r")
        (should-not drover-sort-descending)
        ;; Grouping by nothing is a grouping too.
        (should (equal (drover-keys-test-highlighted (drover-keys-test-value "=g")) '("status")))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt candidates &rest _)
                     (should (member "last activity" candidates))
                     "nothing")))
          (drover-keys-test-choose "=g"))
        (should-not drover-group-by)
        (should (equal (drover-keys-test-highlighted (drover-keys-test-value "=g")) '("nothing")))
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "branch")))
          (drover-keys-test-choose "=g"))
        (should (eq drover-group-by 'branch))
        (should (= runs 5))))))

(defun drover-keys-test-candidates (table)
  "Return the candidates of TABLE, a completion table, in the order it keeps."
  (let ((candidates (all-completions "" table))
        (sort (completion-metadata-get (completion-metadata "" table nil) 'display-sort-function)))
    (if sort (funcall sort candidates) candidates)))

(ert-deftest drover-keys-test-view-filters ()
  (drover-keys-test-with (list (drover-test-session "a" :project "drover" :agent "build" :model "opus")
                               (drover-test-session "b" :project "opencode" :agent "plan")
                               (drover-test-session "c"))
    (let ((runs 0))
      (add-hook 'drover-changed-hook (lambda () (cl-incf runs)))
      (with-temp-buffer
        (setq-local drover-view-p t)
        (should (equal (drover-keys-test-value "=p") "any"))
        (should (eq (get-text-property 0 'face (drover-keys-test-value "=p")) 'transient-inactive-value))
        (cl-letf (((symbol-function 'drover-filter-read)
                   (lambda (_prompt candidates _current)
                     (should (equal (mapcar #'car candidates) '("drover" "opencode" "(unknown)")))
                     "drover")))
          (drover-keys-test-choose "=p"))
        (should (equal drover-filter '(:project "drover")))
        (should (= runs 1))
        (should (equal (drover-keys-test-value "=p") "drover"))
        (should (eq (get-text-property 0 'face (drover-keys-test-value "=p")) 'transient-value))
        (cl-letf (((symbol-function 'drover-filter-read)
                   (lambda (_prompt candidates _current)
                     (should (equal (mapcar #'car candidates)
                                    (mapcar #'opencode-session-status-label drover-status-order)))
                     '(waiting done))))
          (drover-keys-test-choose "=s"))
        (should (equal (plist-get drover-filter :statuses) '(waiting done)))
        (should (equal (drover-keys-test-value "=s") "needs you or done"))
        (cl-letf (((symbol-function 'drover-filter-read)
                   (lambda (_prompt candidates _current)
                     (should (equal (mapcar #'car candidates) '("build" "plan" "(unknown)")))
                     "plan")))
          (drover-keys-test-choose "=a"))
        (should (equal (plist-get drover-filter :agent) "plan"))
        (cl-letf (((symbol-function 'drover-filter-read)
                   (lambda (_prompt candidates _current)
                     (should (equal (mapcar #'car candidates) '("opus" "(unknown)")))
                     "opus")))
          (drover-keys-test-choose "=m"))
        (should (equal (drover-keys-test-value "=m") "opus"))
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "3d")))
          (drover-keys-test-choose "=d"))
        (should (< (abs (- (plist-get drover-filter :since) (- (float-time) (* 3 86400)))) 60))
        (cl-letf (((symbol-function 'read-string) (lambda (_prompt initial &rest _)
                                                    (should-not initial)
                                                    "auth")))
          (drover-keys-test-choose "=f"))
        (should (equal (plist-get drover-filter :search) "auth"))
        (should (equal (drover-keys-test-value "=f") "\"auth\""))
        ;; All removes the filter.
        (cl-letf (((symbol-function 'drover-filter-read) (lambda (&rest _) nil)))
          (drover-keys-test-choose "=p"))
        (should-not (plist-member drover-filter :project))
        (should (equal (drover-keys-test-value "=p") "any"))
        (drover-filter-clear)
        (should-not drover-filter)
        (should (= runs 8))))))

(ert-deftest drover-keys-test-filter-pickers-clear ()
  "Every categorical picker edits the current selection, and All clears it."
  (drover-keys-test-with (list (drover-test-session "a" :project "drover" :agent "build" :model "opus"
                                                    :provider-name "Anthropic")
                               (drover-test-session "b" :project "opencode" :agent "plan"))
    (with-temp-buffer
      (setq-local drover-view-p t)
      (let ((drover-hosts-function (lambda () '("core"))))
        (pcase-dolist (`(,key ,member ,value ,name)
                       `(("=p" :project "opencode" "opencode")
                         ("=a" :agent "plan" "plan")
                         ("=m" :model "opus" "opus")
                         ("=v" :provider "Anthropic" "Anthropic")
                         ("=H" :harness fake "Fake")
                         ("=s" :statuses (done) "Done")
                         ("=h" :host ("core") "core")))
          (ert-info (key)
            (drover-set-filter member value)
            (cl-letf (((symbol-function 'drover-filter-read)
                       (lambda (_prompt names current)
                         (should (assoc name names))
                         (should (equal current value))
                         current)))
              (drover-keys-test-choose key))
            (should (equal (plist-get drover-filter member) value))
            (dolist (selection (list nil '(:include)
                                     (cons :exclude (drover-filter-selection-values value))))
              (cl-letf (((symbol-function 'drover-filter-read)
                         (lambda (_prompt _names _current) selection)))
                (drover-keys-test-choose key))
              (should (equal (plist-get drover-filter member) selection)))
            (cl-letf (((symbol-function 'drover-filter-read) (lambda (&rest _) nil)))
              (drover-keys-test-choose key))
            (should-not (plist-member drover-filter member))
            (should (equal (drover-keys-test-value key) "any"))))
        ;; A value no session has any more is still offered, to keep.
        (drover-set-filter :project "gone")
        (cl-letf (((symbol-function 'drover-filter-read)
                   (lambda (_prompt names current)
                     (should (equal current "gone"))
                     (should (assoc "gone" names))
                     current)))
          (drover-keys-test-choose "=p"))
        (should (equal (plist-get drover-filter :project) "gone"))
        ;; Since and text: (any) or empty clears.
        (dolist (clearing '("" "(any)"))
          (drover-set-filter :since (- (float-time) 3600))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (prompt table &rest _)
                       (should (string-search "now since" prompt))
                       (should (equal (car (drover-keys-test-candidates table)) "(any)"))
                       clearing)))
            (drover-keys-test-choose "=d"))
          (should-not (plist-member drover-filter :since)))
        (drover-set-filter :search "auth")
        (cl-letf (((symbol-function 'read-string)
                   (lambda (_prompt initial &rest _)
                     (should (equal initial "auth"))
                     "")))
          (drover-keys-test-choose "=f"))
        (should-not (plist-member drover-filter :search))
        ;; =c clears them all.
        (drover-set-filter :project "drover")
        (drover-set-filter :statuses '(done))
        (drover-filter-clear)
        (should-not drover-filter)))))

(ert-deftest drover-keys-test-view-provider ()
  "The View menu sorts, groups and filters sessions by their provider's name."
  (drover-keys-test-with (list (drover-test-session "a" :provider "A" :provider-name "Anthropic")
                               (drover-test-session "b" :provider-name "OpenAI")
                               (drover-test-session "c" :provider "A" :provider-name "Anthropic")
                               (drover-test-session "d"))
    (let ((runs 0))
      (add-hook 'drover-changed-hook (lambda () (cl-incf runs)))
      (with-temp-buffer
        (setq-local drover-view-p t)
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt candidates &rest _)
                     (should (member "provider" candidates))
                     "provider")))
          (drover-keys-test-choose "=o")
          (should (eq drover-sort-by 'provider))
          (setq drover-group-by nil)
          (should (equal (mapcar #'car (drover-test-tree-shape (cdar (drover-view-groups))))
                         '("a" "c" "b" "d")))
          (drover-keys-test-choose "=g"))
        (should (eq drover-group-by 'provider))
        (should (equal (drover-keys-test-highlighted (drover-keys-test-value "=o")) '("provider")))
        (should (equal (drover-keys-test-highlighted (drover-keys-test-value "=g")) '("provider")))
        (should (equal (mapcar (lambda (group) (cons (cdar group) (mapcar #'car (drover-test-tree-shape (cdr group)))))
                               (drover-view-groups))
                       '(("Anthropic" "a" "c") ("OpenAI" "b") (nil "d"))))
        ;; The providers of the sessions, by name.
        (should (equal (drover-keys-test-value "=v") "any"))
        (cl-letf (((symbol-function 'drover-filter-read)
                   (lambda (prompt candidates _current)
                     (should (equal prompt "Provider"))
                     (should (equal (mapcar #'car candidates) '("Anthropic" "OpenAI" "(unknown)")))
                     "OpenAI")))
          (drover-keys-test-choose "=v"))
        (should (equal drover-filter '(:provider "OpenAI")))
        (should (equal (drover-keys-test-value "=v") "OpenAI"))
        (should (equal (mapcar #'car (drover-test-tree-shape (drover-view-trees))) '("b")))
        (should (equal (drover-filter-description) "provider OpenAI"))
        (should (= runs 3))))))

(ert-deftest drover-keys-test-view-harness ()
  "The View menu sorts, groups and filters sessions by their harness.
A session of another host is of its owner's harness, the proxy of the
host standing for none."
  (drover-keys-test-with (list (drover-test-session "f"))
    (drover-test-register-simple 'claude-code-ide (list (drover-session-create :backend 'claude-code-ide :id "i")))
    (drover-test-register-simple 'agent-shell (list (drover-session-create :backend 'agent-shell :id "s")))
    (drover-test-register-simple 'remote:core (list (drover-session-create :backend 'remote:core :id "r"
                                                                           :host "core" :origin 'opencode)))
    (drover-changed-now)
    (with-temp-buffer
      (setq-local drover-view-p t)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt candidates &rest _)
                   (should (member "harness" candidates))
                   "harness")))
        (drover-keys-test-choose "=o")
        (should (eq drover-sort-by 'harness))
        (setq drover-group-by nil
              drover-sort-descending nil)
        ;; By name: agent-shell, Claude IDE, Fake, OpenCode.
        (should (equal (mapcar #'car (drover-test-tree-shape (cdar (drover-view-groups))))
                       '("s" "i" "f" "r")))
        (drover-keys-test-choose "=g"))
      (should (eq drover-group-by 'harness))
      (should (equal (drover-keys-test-highlighted (drover-keys-test-value "=g")) '("harness")))
      (should (equal (sort (mapcar (lambda (group) (cons (cdar group) (mapcar #'car (drover-test-tree-shape (cdr group)))))
                                   (drover-view-groups))
                           (lambda (a b) (string< (symbol-name (car a)) (symbol-name (car b)))))
                     '((agent-shell "s") (claude-code-ide "i") (fake "f") (opencode "r"))))
      (should (equal (drover-group-label 'harness 'claude-code-ide) "Claude IDE"))
      ;; The harnesses of the sessions, by name.
      (should (equal (drover-keys-test-value "=H") "any"))
      (cl-letf (((symbol-function 'drover-filter-read)
                 (lambda (prompt candidates _current)
                   (should (equal prompt "Harness"))
                   (should (equal (mapcar #'car candidates)
                                  '("agent-shell" "Claude IDE" "Fake" "OpenCode")))
                   'opencode)))
        (drover-keys-test-choose "=H"))
      (should (equal drover-filter '(:harness opencode)))
      (should (equal (drover-keys-test-value "=H") "OpenCode"))
      (should (equal (mapcar #'car (drover-test-tree-shape (drover-view-trees))) '("r")))
      (should (equal (drover-filter-description) "harness OpenCode")))))

(ert-deftest drover-keys-test-view-toggles ()
  (drover-keys-test-with (list (drover-test-session "a"))
    (let ((fetched 0))
      (setf (alist-get 'fake drover--backends)
            (append (list :history (lambda (_) (cl-incf fetched))) (alist-get 'fake drover--backends)))
      (save-window-excursion
        (delete-other-windows)
        (drover-keys-test-in 'view "a"
          (switch-to-buffer (current-buffer))
          ;; Three values, the current one highlighted, cycled in turn.
          (should (equal (substring-no-properties (drover-keys-test-value "=u")) "[all|active|none]"))
          (should (equal (drover-keys-test-highlighted (drover-keys-test-value "=u")) '("active")))
          (drover-keys-test-choose "=u")
          (should (eq (default-value 'drover-show-subagents) 'none))
          (should (equal (drover-keys-test-highlighted (drover-keys-test-value "=u")) '("none")))
          (drover-keys-test-choose "=u")
          (should (eq drover-show-subagents 'all))
          (drover-keys-test-choose "=u")
          (should (eq drover-show-subagents 'active))
          (drover-keys-test-choose "=O")
          (should drover-show-history)
          (should (= fetched 1))
          (should (equal (drover-keys-test-highlighted (drover-keys-test-value "=O")) '("shown")))
          (drover-keys-test-choose "=O")
          (should-not drover-show-history)
          ;; Follow mode is the list's own.
          (should (equal (drover-keys-test-highlighted (drover-keys-test-value "-f")) '("off")))
          (drover-keys-test-choose "-f")
          (should drover-follow-mode)
          (should (equal (drover-keys-test-highlighted (drover-keys-test-value "-f")) '("on")))
          (should (equal (car drover-test-calls) '(:open "a" nil)))
          (drover-keys-test-choose "-f")
          (should-not drover-follow-mode))))))

(ert-deftest drover-keys-test-view-columns ()
  "Each field of the list but the title has a switch, applied at once."
  (drover-keys-test-with nil
    (let ((runs 0))
      (add-hook 'drover-changed-hook (lambda () (cl-incf runs)))
      (with-temp-buffer
        (setq-local drover-view-p t)
        ;; In the row of its field, shown or hidden, highlighted when on.
        (should (equal (drover-keys-test-value "-p") "shown"))
        (should (equal (drover-keys-test-highlighted (drover-keys-test-value "-p")) '("shown")))
        (drover-keys-test-choose "-p")
        (should (equal drover-list-hidden-fields '(location)))
        (should (= runs 1))
        (should (equal (drover-keys-test-value "-p") "hidden"))
        (should-not (drover-keys-test-highlighted (drover-keys-test-value "-p")))
        (should (eq (get-text-property 0 'face (drover-keys-test-value "-p")) 'transient-inactive-value))
        ;; Elsewhere, as Magit shows a switch: the name, highlighted when on.
        (should (equal (drover-keys-test-value "-k") "cache"))
        (should (equal (drover-keys-test-highlighted (drover-keys-test-value "-k")) '("cache")))
        (drover-keys-test-choose "-k")
        (should (equal drover-list-hidden-fields '(cache location)))
        (should (eq (get-text-property 0 'face (drover-keys-test-value "-k")) 'transient-inactive-value))
        (drover-keys-test-choose "-p")
        (should (equal drover-list-hidden-fields '(cache)))
        (should (= runs 3))
        ;; The title has none.
        (should-error (drover-set-list-field 'title nil))
        ;; A field the list does not have has no switch: the row of a
        ;; field then shows its filter alone.
        (dlet ((drover-list-fields '((title :priority 0) (agent :priority 1) (branch :priority 2))))
          (let ((keys (drover-keys-test-keys 'drover-view)))
            (should (equal (seq-filter (lambda (key) (string-prefix-p "-" key)) (mapcan #'cdr keys))
                           '("- f" "- a" "- b")))
            (should (equal (cdr (assoc "Columns" keys)) '("- b")))))))))

(ert-deftest drover-keys-test-view-stays-open ()
  "Every setting of the View menu leaves it open, and its values redrawn."
  (let ((prefix (get 'drover-view 'transient--prefix)))
    (should (oref prefix refresh-suffixes)))
  (with-temp-buffer
    (setq-local drover-view-p t)
    (let ((suffixes (seq-filter #'drover-keys-test--own-p (cdr (drover-keys-test-suffixes 'drover-view)))))
      (should (= (length suffixes) 33))
      (dolist (suffix suffixes)
        (should (oref suffix transient))))))

(ert-deftest drover-keys-test-parse-since ()
  (let ((zone (getenv "TZ")))
    (unwind-protect
        (let ((now drover-test-now))
          (set-time-zone-rule "UTC")
          (should-not (drover--parse-since "" now))
          (should-not (drover--parse-since "  " now))
          ;; drover-test-now is 08:00 UTC.
          (should (= (drover--parse-since "today" now) (- now (* 8 3600))))
          (should (= (drover--parse-since "Yesterday" now) (- now (* 32 3600))))
          (should (= (drover--parse-since "24h" now) (- now 86400)))
          (should (= (drover--parse-since "7 days" now) (- now (* 7 86400))))
          (should (= (drover--parse-since "30 days" now) (- now (* 30 86400))))
          (should (= (drover--parse-since "3d" now) (- now (* 3 86400))))
          (should (= (drover--parse-since "45m" now) (- now (* 45 60))))
          (should (= (drover--parse-since "2 weeks" now) (- now (* 14 86400))))
          (should (= (drover--parse-since "1.5h" now) (- now 5400)))
          (should (= (drover--parse-since "2027-01-14" now) (- now (* 32 3600))))
          (should-error (drover--parse-since "soon" now) :type 'user-error)
          (should-error (drover--parse-since "3x" now) :type 'user-error))
      (set-time-zone-rule zone))))

(ert-deftest drover-keys-test-filter-description ()
  (let ((zone (getenv "TZ")))
    (unwind-protect
        (let ((now drover-test-now)
              (drover-filter nil))
          (set-time-zone-rule "UTC")
          (should-not (drover-filter-description nil now))
          (should (equal (drover-filter-description
                          (list :project "drover" :statuses '(waiting) :agent "build" :model "opus"
                                :since (- now (* 2 86400)) :search "auth")
                          now)
                         "project drover, needs you, agent build, model opus, since 2d, \"auth\""))
          (should (equal (drover-filter-description (list :statuses '(done failed)) now) "done or failed"))
          (should (equal (drover-filter-description (list :since (- now (* 8 3600))) now) "today"))
          (setq drover-filter '(:search "x"))
          (should (equal (drover-filter-description nil now) "\"x\"")))
      (set-time-zone-rule zone))))

;;;; Projects

(ert-deftest drover-keys-test-select-project ()
  (drover-keys-test-with (list (drover-test-session "a" :project "drover")
                               (drover-test-session "b" :project "opencode")
                               (drover-test-session "c" :project "drover"))
    (let ((listed 0))
      (cl-letf (((symbol-function 'drover-list) (lambda () (cl-incf listed)))
                ((symbol-function 'completing-read)
                 (lambda (prompt candidates &rest _)
                   (should (equal prompt "Project: "))
                   (should (equal candidates '("drover" "opencode")))
                   "opencode")))
        (call-interactively #'drover-select-project))
      (should (equal drover-filter '(:project "opencode")))
      (should (= listed 1))
      (should (member '(:start nil) drover-test-calls))
      (drover-test-serve (list (drover-test-session "x")))
      (should-error (call-interactively #'drover-select-project) :type 'user-error))))

(provide 'drover-keys-test)
;;; drover-keys-test.el ends here


