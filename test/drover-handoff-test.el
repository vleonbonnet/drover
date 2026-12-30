;;; drover-handoff-test.el --- Tests for hand-offs  -*- lexical-binding: t; -*-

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

;; Handing a piece of a session off, on the fake backend.  The agent
;; writes the prompt: the lines /handoff of a prompt replaced as it is
;; sent, and `drover-handoff', whose prompt a :submit recording it takes
;; through the queue of scheduled prompts, from the region or the line
;; at point, a fork asked, a draft in the session's prompt, a running
;; turn, work left running, a session of another host.  The user writes
;; the prompt: a prompt quoting sessions sent to another, the question
;; asked, the piece noted in the list of each session told, by a
;; stand-in of the cheap model, and its notice.  Nothing is shown, and
;; nothing is asked but that question.  The tools the instruction names
;; are tested in drover-anvil-task-test.el, the notices in
;; drover-core-test.el, and what needs Org headings in
;; drover-items-test.el.

;;; Code:

(require 'ert)
(require 'drover-test-helpers)
;; Its fixture: a session of another host.
(require 'drover-anvil-test)
(require 'drover-handoff)
;; Loaded, so that its stand-in stays the one asked.
(require 'drover-cheap)
(require 'drover-items)
(require 'drover-prompt)
(require 'drover-keys)

;;;; The fixture

(defvar drover-handoff-test-submitted nil
  "Prompts the fake backend took, newest first, as (ID . TEXT).")

(defvar drover-handoff-test-blocker nil
  "What the fake :blocker answers, nil to take prompts.")

(defvar drover-handoff-test-buffer nil
  "The buffer of the fixture's session, with a process.")

(defvar drover-handoff-test-messages nil
  "Messages drover gave, newest first.")

(defvar drover-handoff-test-warnings nil
  "Warnings drover gave, newest first.")

(defvar drover-handoff-test-places nil
  "What the place reader was asked, newest first, as (PROMPT SESSION BY-ID).")

(defvar drover-handoff-test-asked nil
  "The questions asked, yes or no, newest first.")

(defvar drover-handoff-test-answers nil
  "The answers to the questions asked, in order; yes once none is left.")

(defvar drover-handoff-test-model nil
  "What the cheap model's stand-in answers.
A text, the symbol `fail' for a failure, or a function of the prompt
and its instructions returning either.  Nil fails the test when the
model is asked.")

(defvar drover-handoff-test-model-asked nil
  "What the cheap model's stand-in was asked, newest first, as (PROMPT . SYSTEM).")

(defconst drover-handoff-test-place
  (list :uri "org-id://PLACE-1" :name "work.org/Projects/Drover" :file "/notes/work.org" :id "PLACE-1")
  "The place the fixture's reader answers, a heading's.")

(defun drover-handoff-test-wait (predicate &optional seconds)
  "Run timers and processes until PREDICATE returns non-nil, SECONDS at most."
  (let ((deadline (+ (float-time) (or seconds 10))) value)
    (while (and (not (setq value (funcall predicate))) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    value))

(defun drover-handoff-test-session (&rest properties)
  "Serve the fixture's session with PROPERTIES over its own, and return it."
  (let ((session (apply #'drover-test-session "s1"
                        (append properties (list :engine 'handfake :engine-id "conv-1"
                                                 :directory temporary-file-directory)))))
    (setq drover-test-sessions (list session))
    (drover-backend-changed 'fake)
    session))

(defun drover-handoff-test-add (&rest properties)
  "Give the fake backend PROPERTIES over its own, registered as a backend's are."
  (apply #'drover-register-backend 'fake
         (append properties (alist-get 'fake drover--backends))))

(defun drover-handoff-test-sessions (&rest ids)
  "Serve the fake sessions IDS, idle, each of the conversation conv-ID, and return them.
s1 is the fixture's session, of the conversation conv-1."
  (setq drover-test-sessions
        (mapcar (lambda (id)
                  (drover-test-session id :status 'idle :engine 'handfake
                                       :engine-id (concat "conv-" (string-remove-prefix "s" id))
                                       :directory temporary-file-directory))
                ids))
  (drover-backend-changed 'fake)
  (drover-changed-now)
  drover-test-sessions)

(defun drover-handoff-test-quote (session text)
  "Return TEXT quoted from SESSION, in Org, as drover's prompt quotes a session's buffer."
  (format "From agent session %s:\n#+begin_src markdown\n%s\n#+end_src\n\n" (drover-session-link session) text))

(defun drover-handoff-test-sends ()
  "Return what the fake :send took, oldest first, as (ID . TEXT)."
  (seq-keep (lambda (call) (and (eq (car call) :send) (cons (nth 1 call) (nth 2 call))))
            (reverse drover-test-calls)))

(defun drover-handoff-test--generate (prompt system callback &rest _)
  "Answer CALLBACK later as `drover-handoff-test-model' tells, for PROMPT and SYSTEM.
A stand-in of `drover-cheap-generate': it never answers in the call."
  (push (cons prompt system) drover-handoff-test-model-asked)
  (let ((answer (if (functionp drover-handoff-test-model)
                    (funcall drover-handoff-test-model prompt system)
                  drover-handoff-test-model)))
    (unless answer
      (ert-fail "The cheap model was asked"))
    (run-at-time 0.02 nil callback
                 (if (eq answer 'fail)
                     (list :failure "no model answers")
                   (list :text answer :model "test/model" :name "Model"))))
  #'ignore)

(defmacro drover-handoff-test-with (&rest body)
  "Run BODY over the fixture's session, idle, its buffer taking prompts.
The queue of scheduled prompts, the state, the lists of items and the
prompt are fresh; what the fake :submit takes goes to
`drover-handoff-test-submitted', what its :send takes to
`drover-test-calls' (see `drover-handoff-test-sends').  Nothing reads
the minibuffer: a question, yes or no, is noted in
`drover-handoff-test-asked' and answered from
`drover-handoff-test-answers'; a place read is the fixture's; the cheap
model is `drover-handoff-test--generate'."
  (declare (indent 0) (debug t))
  `(drover-test-with-backend nil
     (drover-test-with-state
       (drover-test-with-engines
         (let ((drover-schedule--queue (drover-schedule--queue-make :loaded t))
               (drover-schedule--triggers nil)
               (drover-schedule-former-files nil)
               (drover-schedule-display-function #'ignore)
               (drover-schedule-changed-hook (list #'drover-handoff--schedule-changed))
               (drover-items--table nil)
               (drover-prompt-buffer-name "*drover hand-off test*")
               (drover-prompt-require-features nil)
               (drover-prompt-new-targets nil)
               (drover-prompt-default-engine 'handfake)
               (org-mode-hook nil)
               (kill-ring nil)
               (drover-handoff-test-submitted nil)
               (drover-handoff-test-blocker nil)
               (drover-handoff-test-messages nil)
               (drover-handoff-test-warnings nil)
               (drover-handoff-test-places nil)
               (drover-handoff-test-asked nil)
               (drover-handoff-test-answers nil)
               (drover-handoff-test-model nil)
               (drover-handoff-test-model-asked nil)
               (drover-handoff-test-buffer (generate-new-buffer " *hand-off session*")))
           (drover-test-register-engine 'handfake :directory (lambda (&rest _) temporary-file-directory))
           (with-current-buffer drover-handoff-test-buffer
             (make-pipe-process :name "hand-off-session" :buffer drover-handoff-test-buffer :noquery t)
             (setq-local drover-session-at-point-function (lambda () (drover-find 'fake "s1"))))
           (drover-handoff-test-add
            :buffer (lambda (session)
                      (and (equal (drover-session-id session) "s1")
                           (buffer-live-p drover-handoff-test-buffer)
                           drover-handoff-test-buffer))
            :blocker (lambda (_session) drover-handoff-test-blocker)
            :submit (lambda (session text then _else)
                      (push (cons (drover-session-id session) text) drover-handoff-test-submitted)
                      (funcall then)))
           (drover-handoff-test-session :status 'idle)
           (unwind-protect
               (cl-letf (((symbol-function 'drover-handoff-read-place)
                          (lambda (prompt session by-id)
                            (push (list prompt (drover-session-id session) by-id) drover-handoff-test-places)
                            drover-handoff-test-place))
                         ((symbol-function 'drover-known-sessions)
                          (lambda (&optional live _everything) (or live (drover-sessions))))
                         ((symbol-function 'drover-archived-live-sessions) #'ignore)
                         ((symbol-function 'drover-prompt--schedule-refresh) #'ignore)
                         ((symbol-function 'drover-cheap-generate) #'drover-handoff-test--generate)
                         ((symbol-function 'y-or-n-p)
                          (lambda (question)
                            (push question drover-handoff-test-asked)
                            (if drover-handoff-test-answers (pop drover-handoff-test-answers) t)))
                         ((symbol-function 'read-string) (lambda (&rest _) (ert-fail "Read in the minibuffer")))
                         ((symbol-function 'completing-read) (lambda (&rest _) (ert-fail "Read in the minibuffer")))
                         ((symbol-function 'org-refile-get-location)
                          (lambda (&rest _) (ert-fail "An Org node was asked")))
                         ((symbol-function 'drover-warn)
                          (lambda (format-string &rest arguments)
                            (push (apply #'format format-string arguments) drover-handoff-test-warnings)))
                         ((symbol-function 'drover-message)
                          (lambda (format-string &rest arguments)
                            (push (apply #'format format-string arguments) drover-handoff-test-messages))))
                 ,@body)
             (maphash (lambda (_ timer) (cancel-timer timer)) (drover-schedule--queue-timers drover-schedule--queue))
             (maphash (lambda (_ run) (when-let* ((timer (plist-get run :timer))) (cancel-timer timer)))
                      (drover-schedule--queue-active drover-schedule--queue))
             (when-let* ((prompt (get-buffer drover-prompt-buffer-name)))
               (kill-buffer prompt))
             (when (buffer-live-p drover-handoff-test-buffer)
               (let ((kill-buffer-query-functions nil))
                 (kill-buffer drover-handoff-test-buffer)))))))))

(defun drover-handoff-test-take ()
  "Wait for the fixture's session to take a prompt, and return its text."
  (should (drover-handoff-test-wait (lambda () drover-handoff-test-submitted)))
  (cdr (pop drover-handoff-test-submitted)))

(defun drover-handoff-test-jobs ()
  "Return the prompts of hand-offs the queue holds."
  (seq-filter (lambda (job) (equal (plist-get job :origin) "hand-off")) (drover-schedule--jobs)))

(defun drover-handoff-test-send (target text)
  "Send TEXT, in Org, from drover's prompt to TARGET, which the picker answers.
TARGET is a session, or a new session as the picker offers one."
  (with-current-buffer (drover-prompt-buffer t)
    (setq default-directory temporary-file-directory)
    (erase-buffer)
    (insert text)
    (cl-letf (((symbol-function 'drover-prompt-read-target) (lambda (&rest _) target)))
      (drover-prompt-submit))))

(defun drover-handoff-test-items (session)
  "Return the items of the list of SESSION, each as (NUMBER TITLE SESSION-LINK)."
  (mapcar (lambda (item)
            (list (plist-get item :id) (plist-get item :title)
                  (and (plist-get item :session) (drover-items-session-link (plist-get item :session)))))
          (plist-get (drover-items-list-of session) :items)))

(defun drover-handoff-test-notices (session)
  "Return the texts of the notices pending for SESSION, oldest first."
  (mapcar (lambda (notice) (plist-get notice :text))
          (drover-notices-pending (drover--conversation-key session))))

;;;; The agent writes the prompt

(ert-deftest drover-handoff-test-expand ()
  "A line /handoff alone under a quote becomes its instruction; any other stays as written."
  (let ((drover-handoff-instruction "Hand the piece above off to %m (100%%)."))
    (cl-flet ((expand (text) (drover-handoff-expand text)))
      ;; One line, under a quote of Markdown.
      (should (equal (expand "> the cache key\n/handoff")
                     '("> the cache key\nHand the piece above off to a fresh session (100%)." 1 0)))
      ;; Several, mixed with answers to other quotes, and one to a fork.
      (should (equal (expand "> quote of task A\nmy answer to A\n\n> quote of task B\n/handoff\n\n> quote of task C\n  /handoff to fork  ")
                     (list (concat "> quote of task A\nmy answer to A\n\n> quote of task B\n"
                                   "Hand the piece above off to a fresh session (100%).\n\n> quote of task C\n"
                                   "Hand the piece above off to a fork of this session (100%).")
                           2 0)))
      ;; A block of code, as the prompt quotes a buffer once in Markdown.
      (should (equal (expand "From agent session X:\n```markdown\nthe piece\n```\n\n/handoff")
                     '("From agent session X:\n```markdown\nthe piece\n```\n\nHand the piece above off to a fresh session (100%)."
                       1 0)))
      ;; A block of Org.
      (should (equal (nth 1 (expand "#+begin_quote\nthe piece\n#+end_quote\n/handoff")) 1))
      ;; Not alone on its line: text.
      (dolist (text '("> quote\nplease /handoff" "> quote\n/handoff now" "> quote\n/handoff to a fork"
                      "> quote\n- /handoff" "> quote\n/handoffs" "> quote\n/Handoff"))
        (should (equal (expand text) (list text 0 0))))
      ;; Inside a block quoted: text, whatever fence closes it.
      (let ((text "````markdown\n```\n/handoff\n```\n/handoff to fork\n````"))
        (should (equal (expand text) (list text 0 0)))
        (should (equal (expand (concat text "\n/handoff"))
                       (list (concat text "\nHand the piece above off to a fresh session (100%).") 1 0))))
      ;; Under no quote: left, and counted.
      (should (equal (expand "/handoff") '("/handoff" 0 1)))
      ;; Each line takes the quote above it: a second one needs its own.
      (should (equal (expand "> quote\n/handoff\n/handoff")
                     '("> quote\nHand the piece above off to a fresh session (100%).\n/handoff" 1 1)))
      (should (drover-handoff-lines-p "a\n /handoff to fork\nb"))
      (should-not (drover-handoff-lines-p "see /handoff there")))))

(ert-deftest drover-handoff-test-instruction ()
  "The default instruction tells every step, and nothing of a heading, a report or a skill."
  (let ((fresh (drover-handoff-instruction-text))
        (fork (drover-handoff-instruction-text t)))
    (should (string-prefix-p "Hand the piece quoted above off to a fresh session:\n" fresh))
    (should (string-prefix-p "Hand the piece quoted above off to a fork of this session:\n" fork))
    (dolist (text (list fresh fork))
      (dolist (step '("Write the first prompt of the new session yourself, so that it reads alone"
                      "the goal, what is known with paths and links, the decisions already made, the limits, and when it is done"
                      "call `drover-session-create` with that prompt"
                      "call `drover-session-fork` with `agent` and a `prompt` that names the piece"
                      "A refused fork ends this hand-off: say so, and start nothing in its place"
                      "`build` when the research is done and the prompt says what to build, `plan` when design decisions remain"
                      "Write no Org heading."
                      "call `drover-task-start` with the ID of the heading"
                      "Record it on your list with `drover-session-items-set`: the `id`"
                      "as `session`"
                      "Do not ask the new session to report back."
                      "Reply with the link of the new session"))
        (ert-info (step :prefix "Step: ")
          (should (string-search step text))))
      (should-not (string-search "org-add-todo" text))
      (should-not (string-search "drover-session-send" text))
      (should-not (string-match-p "skill" text)))))

(ert-deftest drover-handoff-test-prompt-lines ()
  "A prompt sent from drover's prompt has its lines /handoff replaced as it goes, and is kept as written."
  (drover-handoff-test-with
    (let* ((session (drover-find 'fake "s1"))
           (text (concat (drover-handoff-test-quote session "The cache key ignores the host.")
                         "Fix it here.\n\n"
                         (drover-handoff-test-quote session "The parser drops commas.")
                         "/handoff\n\n"
                         (drover-handoff-test-quote session "The retry loop never stops.")
                         "/handoff to fork\n\nAnd /handoff the rest later.")))
      (drover-handoff-test-send session text)
      (pcase-let ((`((,id . ,sent)) (drover-handoff-test-sends)))
        (should (equal id "s1"))
        ;; What Val wrote stays, around the instructions.
        (should (string-search "The cache key ignores the host.\n```\n\nFix it here." sent))
        (should (string-search (concat "The parser drops commas.\n```\n\n" (drover-handoff-instruction-text)) sent))
        (should (string-search (concat "The retry loop never stops.\n```\n\n" (drover-handoff-instruction-text t))
                               sent))
        (should (string-suffix-p "And /handoff the rest later." sent))
        (should-not (string-match-p "^/handoff" sent)))
      ;; The kill ring keeps what was written.
      (should (equal (car kill-ring) (string-trim text)))
      ;; Its own session quoted hands nothing over: nothing is asked.
      (should-not drover-handoff-test-asked)
      (should-not drover-handoff-test-messages))
    ;; A line under no quote goes as written, which is told.
    (setq drover-test-calls nil)
    (drover-handoff-test-send (drover-find 'fake "s1") "/handoff")
    (should (equal (drover-handoff-test-sends) '(("s1" . "/handoff"))))
    (should (equal drover-handoff-test-messages
                   '("A line /handoff under no quote went as written: quote the piece above it")))))

;;;; The command

(ert-deftest drover-handoff-test-region ()
  "In the session's buffer, h sends the region quoted and its instruction at once: nothing is asked."
  (drover-handoff-test-with
    (save-window-excursion
      (let ((windows (window-list)))
        (with-current-buffer drover-handoff-test-buffer
          (insert "Before.  The cache key ignores the host.  After.")
          (let ((transient-mark-mode t))
            (goto-char (point-min))
            (search-forward "The cache")
            (set-mark (match-beginning 0))
            (search-forward "host.")
            (activate-mark)
            ;; The fixture fails the test on any read in the minibuffer, and on an Org node asked.
            (call-interactively #'drover-handoff)
            ;; Read, the region ends.
            (should-not (region-active-p))))
        (let ((job (car (drover-handoff-test-jobs))))
          (should (eq (plist-get job :hidden) t))
          (should (equal (plist-get job :link) "agent-session:handfake/conv-1")))
        (should (equal (drover-handoff-test-take)
                       (concat "From agent session [[agent-session:handfake/conv-1][Session s1]]:\n"
                               "```fundamental\nThe cache key ignores the host.\n```\n\n"
                               (drover-handoff-instruction-text))))
        (should-not drover-handoff-test-places)
        (should-not drover-handoff-test-asked)
        (should (equal (window-list) windows))
        (should-not (get-buffer-window drover-handoff-test-buffer t))))
    (should (string-prefix-p "Session s1 is asked to hand off to a fresh session: From agent session"
                             (car (last drover-handoff-test-messages))))
    ;; Gone, its prompt leaves the queue.
    (should (drover-handoff-test-wait (lambda () (null (drover-handoff-test-jobs)))))
    (should-not drover-handoff-test-warnings)
    ;; The session keeps its buffer: the user goes on reading it.
    (should-not drover--handed-off)))

(ert-deftest drover-handoff-test-line ()
  "Without a region, h takes the line at point; a list tells no piece; one session at a time."
  (drover-handoff-test-with
    (with-current-buffer drover-handoff-test-buffer
      (insert "First line.\nThe flaky test fails on Windows.\nLast line.")
      (goto-char (point-min))
      (forward-line 1)
      (forward-char 4)
      (call-interactively #'drover-handoff))
    (let ((text (drover-handoff-test-take)))
      (should (string-search "```fundamental\nThe flaky test fails on Windows.\n```\n\n" text))
      (should-not (string-search "First line" text))
      (should (string-suffix-p (drover-handoff-instruction-text) text)))
    ;; A blank line tells nothing.
    (with-current-buffer drover-handoff-test-buffer
      (goto-char (point-max))
      (insert "\n\n")
      (should (equal (cadr (should-error (call-interactively #'drover-handoff) :type 'user-error))
                     "No piece to hand off: the line at point is blank")))
    ;; A list: its region selects sessions, and no text there is a session's.  The piece
    ;; is the session's last reply (see `drover-handoff-test-row').
    (with-temp-buffer
      (setq-local drover-view-p t)
      (setq-local drover-session-at-point-function (lambda () (drover-find 'fake "s1")))
      (insert "A row of the list")
      ;; From the menu, beside: what the buffer it was called from quotes.
      (let ((drover-dispatch-quote "From buffer notes line 3:\n```org\nAsked from the notes\n```"))
        (call-interactively #'drover-handoff))
      (should (equal (drover-handoff-test-take)
                     (concat "From buffer notes line 3:\n```org\nAsked from the notes\n```\n\n"
                             (drover-handoff-instruction-text))))
      ;; One session at a time.
      (setq-local drover-selected-sessions-function
                  (lambda () (list (drover-find 'fake "s1") (drover-test-session "other"))))
      (let ((drover-dispatch-quote "From buffer notes line 3:\n```org\nAsked from the notes\n```"))
        (should (string-match-p "A hand-off of a piece is of one session: 2 are selected"
                                (cadr (should-error (call-interactively #'drover-handoff) :type 'user-error))))))
    ;; Called with a text that is no quote, it quotes it.
    (drover-handoff (drover-find 'fake "s1") "A fence ``` inside\nand a second line")
    (should (equal (drover-handoff-test-take)
                   (concat "````\nA fence ``` inside\nand a second line\n````\n\n" (drover-handoff-instruction-text))))
    (should-error (drover-handoff (drover-find 'fake "s1") "   ") :type 'user-error)
    (should-not drover-handoff-test-submitted)
    (should-not drover-handoff-test-asked)))

(ert-deftest drover-handoff-test-menu-quote ()
  "The menu acting on a list beside runs the command there, the region of this buffer quoted."
  (save-window-excursion
    (delete-other-windows)
    (let ((notes (generate-new-buffer " *notes*"))
          (list (generate-new-buffer " *list*")))
      (unwind-protect
          (let ((list-window (split-window)))
            (set-window-buffer list-window list)
            (with-current-buffer list
              (setq-local drover-view-p t))
            (set-window-buffer (selected-window) notes)
            (with-current-buffer notes
              (insert "Keep this.  Not that.\nA second line.")
              (let ((transient-mark-mode t))
                (set-mark (point-min))
                (goto-char (+ (point-min) 10))
                (activate-mark)
                (cl-letf (((symbol-function 'drover--dispatch-window) (lambda () list-window)))
                  (should (equal (drover--dispatch-handoff (lambda () (list (current-buffer) drover-dispatch-quote)))
                                 (list list "From buffer  *notes* line 1:\n```fundamental\nKeep this.\n```")))
                  (should-not (region-active-p))
                  ;; Without a region, the line at point.
                  (goto-char (point-max))
                  (should (equal (cadr (drover--dispatch-handoff (lambda () (list (current-buffer) drover-dispatch-quote))))
                                 "From buffer  *notes* line 2:\n```fundamental\nA second line.\n```")))
                ;; Acting here, the command reads the region itself.
                (set-mark (point-min))
                (activate-mark)
                (cl-letf (((symbol-function 'drover--dispatch-window) #'ignore))
                  (should (equal (drover--dispatch-handoff (lambda () (list (current-buffer) drover-dispatch-quote)))
                                 (list notes nil))))
                (should (region-active-p)))))
        (kill-buffer notes)
        (kill-buffer list)))))

(ert-deftest drover-handoff-test-fork ()
  "A prefix argument sends /handoff to fork; a harness that cannot fork stops it, named."
  (drover-handoff-test-with
    (with-current-buffer drover-handoff-test-buffer
      (insert "The retry loop never stops.")
      (let* ((current-prefix-arg '(4))
             (err (should-error (call-interactively #'drover-handoff) :type 'user-error)))
        (should (equal (cadr err) "Session s1 cannot be forked: its harness, Fake, forks no session"))
        ;; Nothing went: never a fresh session in its place.
        (should-not (drover-handoff-test-jobs))
        (drover-handoff-test-add :fork-hidden #'ignore)
        (call-interactively #'drover-handoff)))
    (let ((text (drover-handoff-test-take)))
      (should (string-search "The retry loop never stops.\n```\n\n" text))
      (should (string-suffix-p (drover-handoff-instruction-text t) text))
      (should (string-search "Hand the piece quoted above off to a fork of this session:" text)))
    (should (string-prefix-p "Session s1 is asked to hand off to a fork of this session: "
                             (car (last drover-handoff-test-messages))))
    (should-not drover-handoff-test-asked)))

(ert-deftest drover-handoff-test-draft ()
  "A draft in the session's prompt is never written over: the prompt waits for it to go."
  (drover-handoff-test-with
    (setq drover-handoff-test-blocker "the input holds a draft")
    (drover-handoff (drover-find 'fake "s1") "The slow query")
    (should (drover-handoff-test-wait
             (lambda () (eq (plist-get (car (drover-handoff-test-jobs)) :status) 'waiting))))
    (should-not (drover-handoff-test-wait (lambda () drover-handoff-test-submitted) 1.2))
    (setq drover-handoff-test-blocker nil)
    (should (string-match-p "The slow query" (drover-handoff-test-take)))))

(ert-deftest drover-handoff-test-running-turn ()
  "A session in a turn gets the prompt once the turn ended."
  (drover-handoff-test-with
    (drover-handoff-test-session :status 'working)
    (drover-handoff (drover-find 'fake "s1") "The leak in the pool")
    (let ((job (car (drover-handoff-test-jobs))))
      (should (eq (plist-get job :turn) t))
      (should-not (plist-get job :due))
      (should (eq (plist-get job :hidden) t)))
    (should (equal (car drover-handoff-test-messages)
                   "Session s1 is asked to hand off to a fresh session, once its turn ends: The leak in the pool"))
    (should-not (drover-handoff-test-wait (lambda () drover-handoff-test-submitted) 0.8))
    ;; A question it asks is part of its turn.
    (drover-handoff-test-session :status 'waiting)
    (drover-schedule--turn-check)
    (should-not (drover-handoff-test-wait (lambda () drover-handoff-test-submitted) 0.8))
    (drover-handoff-test-session :status 'idle)
    (drover-schedule--turn-check)
    (should (string-match-p "The leak in the pool" (drover-handoff-test-take)))
    (should (drover-handoff-test-wait (lambda () (null (drover-handoff-test-jobs)))))))

(ert-deftest drover-handoff-test-work-left-running ()
  "Work an ended turn left running holds no hand-off back, though the user chose it shows as working."
  (drover-handoff-test-with
    ;; Its turn is done, a subagent runs on in the background.
    (drover-handoff-test-session :status 'done :since 5.0 :background '("Probe the cache"))
    (drover-set-background-work (drover-find 'fake "s1") t)
    (drover-changed-now)
    (let ((session (drover-index-session '(fake . "s1"))))
      ;; Shown as working, as the user chose with J.
      (should (eq (drover-session-status session) 'working))
      (should (eq (drover-session-turn-status session) 'done))
      (should-not (drover-session-turn-open-p session))
      (should-not (drover-session-working-p session))
      (should (drover-session-busy-p session))
      (drover-handoff session "The leak in the pool")
      ;; It goes now: nothing waits for the subagent.
      (should-not (plist-get (car (drover-handoff-test-jobs)) :turn))
      (should (equal (car drover-handoff-test-messages)
                     "Session s1 is asked to hand off to a fresh session: The leak in the pool"))
      (should (string-match-p "The leak in the pool" (drover-handoff-test-take)))
      ;; A prompt scheduled for the end of its turn goes too.
      (let ((job (drover-schedule-for-session session "when turn ends" "After the turn"
                                              (list :hidden t :origin "hand-off"))))
        (should (drover-schedule--turn-over-p job (list session)))
        (should (equal (drover-handoff-test-take) "After the turn")))
      ;; A turn that runs does hold both back.
      (drover-handoff-test-session :status 'working :background nil)
      (drover-changed-now)
      (let ((session (drover-index-session '(fake . "s1"))))
        (should (eq (drover-session-turn-status session) 'working))
        (should (drover-session-turn-open-p session))
        (drover-handoff session "The second piece")
        (should (plist-get (car (drover-handoff-test-jobs)) :turn))))))

(ert-deftest drover-handoff-test-refused-sessions ()
  "A session taking no prompt here is refused, and a failed delivery stays in the queue."
  (drover-handoff-test-with
    (setq drover-test-sessions (list (drover-test-session "bare")))
    (drover-backend-changed 'fake)
    ;; A backend taking no prompt from drover.
    (drover-test-register-simple 'mute (list (drover-session-create :backend 'mute :id "m")))
    (should-not (drover-handoff-p (drover-find 'mute "m")))
    (should-not (drover-handoff-p nil))
    (should (drover-handoff-p (drover-find 'fake "bare")))
    ;; Its conversation is not known: the queue names none.
    (should-error (drover-handoff (drover-find 'fake "bare") "A piece") :type 'user-error)
    (should-not (drover-handoff-test-jobs))
    ;; A prompt its front end refuses stays, for the list of scheduled prompts.
    (drover-handoff-test-session :status 'idle)
    (drover-handoff-test-add :submit (lambda (_session _text _then else) (funcall else "refused" 'refused)))
    (drover-handoff (drover-find 'fake "s1") "A piece")
    (should (drover-handoff-test-wait
             (lambda () (eq (plist-get (car (drover-handoff-test-jobs)) :status) 'failed))))
    (should (length= (drover-handoff-test-jobs) 1))))

(ert-deftest drover-handoff-test-other-host ()
  "A session of another host gets the prompt through its host, its lines replaced here."
  (drover-handoff-test-with
    (let ((scheduled nil)
          (submitted nil)
          (there nil))
      (drover-test-register-simple
       'remote:core (lambda () there) :remote "core"
       :submit (lambda (session text then else) (push (list (drover-session-id session) text then else) submitted)))
      (setq there (list (drover-anvil-test-peer-session "ses_1" :status 'working)))
      (drover-backend-changed 'remote:core)
      (cl-letf (((symbol-function 'drover-remote-schedule-later)
                 (lambda (session when text argument by callback)
                   (push (list (drover-session-id session) when text argument by callback) scheduled))))
        (drover-handoff (drover-index-session '(remote:core . (opencode . "ses_1"))) "The stale lock" t)
        (pcase-let ((`(,id ,when ,text ,argument ,by ,callback) (car scheduled)))
          (should (equal id '(opencode . "ses_1")))
          (should (equal when "when turn ends"))
          ;; Whether it forks is its host's to tell; the instruction is this host's.
          (should (equal text (concat "```\nThe stale lock\n```\n\n" (drover-handoff-instruction-text t))))
          (should-not argument)
          (should (equal by "hand-off"))
          (funcall callback (list :failure "it takes no prompt from another host")))
        (should (string-match-p "Could not prompt Core ses_1: .* refused its prompt: it takes no prompt"
                                (car drover-handoff-test-warnings)))
        (should-not submitted)
        ;; Idle, its host takes it as a prompt sent, queued there behind a draft.
        (setq there (list (drover-anvil-test-peer-session "ses_1" :status 'idle)))
        (drover-backend-changed 'remote:core)
        (drover-handoff (drover-index-session '(remote:core . (opencode . "ses_1"))) "The stale lock")
        (should (length= scheduled 1))
        (should (equal (nth 1 (car submitted))
                       (concat "```\nThe stale lock\n```\n\n" (drover-handoff-instruction-text))))
        ;; Nothing of it in this host's queue, and nothing asked.
        (should-not (drover-handoff-test-jobs))
        (should-not drover-handoff-test-places)
        (should-not drover-handoff-test-asked)))))

;;;; The last reply of a session, from its row

;; h on a session's row was refused: a list holds no text of the
;; session to quote.  It hands the session's last reply off, read as the
;; recap of its last turn reads it, and quoted as its own buffer's text.

(defmacro drover-handoff-test-on-row (sessions &rest body)
  "Run BODY in a list of sessions, point on the row of the fixture's session.
SESSIONS, when non-nil, is a form returning the sessions its region
selects."
  (declare (indent 1) (debug t))
  `(with-temp-buffer
     (setq-local drover-view-p t)
     (setq-local drover-session-at-point-function (lambda () (drover-find 'fake "s1")))
     (insert "A row of the list")
     (when ',sessions
       (setq-local drover-selected-sessions-function (lambda () ,sessions)))
     ,@body))

(defconst drover-handoff-test-reply "The cache key ignores the host.\n\nNext: add the host to the key."
  "A reply of the fixture's session.")

(ert-deftest drover-handoff-test-row ()
  "On a session's row, h sends the session its last reply quoted, then the line /handoff."
  (drover-handoff-test-with
    (let ((drover-test-recaps (list (list "s1" :prompt "Why does it fail?" :reply drover-handoff-test-reply)))
          (drover-test-recap-calls nil))
      (drover-handoff-test-on-row nil
        ;; The key of the list, and of the sidebar, which share the session keys.
        (should (eq (keymap-lookup drover-session-map "h") #'drover-handoff))
        (call-interactively #'drover-handoff))
      ;; Exactly the quote, as drover's prompt quotes a text of the session, and the line,
      ;; which its instruction replaced.
      (should (equal (drover-handoff-test-take)
                     (concat "From agent session [[agent-session:handfake/conv-1][Session s1]]:\n"
                             "```markdown\n"
                             "The cache key ignores the host.\n\nNext: add the host to the key.\n"
                             "```\n\n"
                             (drover-handoff-instruction-text))))
      (should (string-prefix-p "Hand the piece quoted above off to a fresh session:" (drover-handoff-instruction-text)))
      (should (equal drover-test-recap-calls '("s1")))
      (should (member (concat "Session s1 is asked to hand its last reply off to a fresh session: "
                              "The cache key ignores the host. Next: add the host to the key.")
                      drover-handoff-test-messages))
      ;; It asks nothing, and nothing of it stays in the queue.
      (should-not drover-handoff-test-asked)
      (should-not drover-handoff-test-warnings)
      (should (drover-handoff-test-wait (lambda () (null (drover-handoff-test-jobs)))))
      ;; The same quote is what the prompt would hold of the reply selected in the session's buffer.
      (should (equal (drover-handoff-reply-quote (drover-find 'fake "s1") (list :reply drover-handoff-test-reply))
                     (string-trim (drover-prompt-to-markdown
                                   (drover-handoff-test-quote (drover-find 'fake "s1") drover-handoff-test-reply)))))
      ;; A reply holding a block of code is quoted in a longer fence; one that reads as Org is quoted as it is.
      (setq drover-test-recaps
            '(("s1" :reply "Run:\n```sh\nmake test\n```\n* Not a heading\n#+end_src\n/handoff")))
      (drover-handoff-test-on-row nil
        (call-interactively #'drover-handoff))
      (should (equal (drover-handoff-test-take)
                     (concat "From agent session [[agent-session:handfake/conv-1][Session s1]]:\n"
                             "````markdown\n"
                             "Run:\n```sh\nmake test\n```\n* Not a heading\n#+end_src\n/handoff\n"
                             "````\n\n"
                             (drover-handoff-instruction-text))))
      ;; The command of its own does the same wherever the session is at point.
      (setq drover-test-recaps (list (list "s1" :reply "Short.")))
      (with-current-buffer drover-handoff-test-buffer
        (call-interactively #'drover-handoff-last-reply))
      (should (equal (drover-handoff-test-take)
                     (concat "From agent session [[agent-session:handfake/conv-1][Session s1]]:\n```markdown\nShort.\n```\n\n"
                             (drover-handoff-instruction-text))))
      ;; A turn running: the prompt waits for its end, said so.
      (drover-handoff-test-session :status 'working)
      (drover-handoff-test-on-row nil
        (call-interactively #'drover-handoff))
      (should (equal (car drover-handoff-test-messages)
                     "Session s1 is asked to hand its last reply off to a fresh session, once its turn ends: Short."))
      (should-not drover-handoff-test-submitted)
      (should (length= (drover-handoff-test-jobs) 1)))))

(ert-deftest drover-handoff-test-row-fork ()
  "With a prefix argument, the line is /handoff to fork; a harness that cannot fork is refused."
  (drover-handoff-test-with
    (let ((drover-test-recaps (list (list "s1" :reply drover-handoff-test-reply)))
          (drover-test-recap-calls nil)
          (current-prefix-arg '(4)))
      (drover-handoff-test-on-row nil
        (should (equal (cadr (should-error (call-interactively #'drover-handoff) :type 'user-error))
                       (concat "Session s1 is not asked to hand its last reply off: "
                               "it cannot be forked: its harness, Fake, forks no session")))
        ;; Its reply was not read, and nothing went.
        (should-not drover-test-recap-calls)
        (should-not (drover-handoff-test-jobs))
        (drover-handoff-test-add :fork-hidden #'ignore)
        (call-interactively #'drover-handoff))
      (should (equal (drover-handoff-test-take)
                     (concat "From agent session [[agent-session:handfake/conv-1][Session s1]]:\n"
                             "```markdown\n"
                             "The cache key ignores the host.\n\nNext: add the host to the key.\n"
                             "```\n\n"
                             (drover-handoff-instruction-text t))))
      (should (string-prefix-p "Hand the piece quoted above off to a fork of this session:"
                               (drover-handoff-instruction-text t)))
      (should (seq-some (lambda (message)
                          (string-prefix-p "Session s1 is asked to hand its last reply off to a fork of this session: "
                                           message))
                        drover-handoff-test-messages)))))

(ert-deftest drover-handoff-test-row-no-reply ()
  "A session that replied nothing yet is refused, said so; so is one whose reply is not read."
  (drover-handoff-test-with
    (let ((drover-test-recaps (list (list "s1" :prompt "Hello")))
          (drover-test-recap-calls nil))
      (drover-handoff-test-on-row nil
        (should (equal (cadr (should-error (call-interactively #'drover-handoff) :type 'user-error))
                       "Session s1 is not asked to hand its last reply off: it has no reply yet"))
        ;; A reply of blanks is none.
        (setq drover-test-recaps (list (list "s1" :prompt "Hello" :reply " \n\n ")))
        (should (equal (cadr (should-error (call-interactively #'drover-handoff) :type 'user-error))
                       "Session s1 is not asked to hand its last reply off: it has no reply yet"))
        ;; A recap that fails tells why.
        (setq drover-test-recaps (list (list "s1" :failure "The service is down")))
        (should (equal (cadr (should-error (call-interactively #'drover-handoff) :type 'user-error))
                       (concat "Session s1 is not asked to hand its last reply off: "
                               "its last reply was not read: The service is down")))
        ;; Read later, as from a service: the command returns, and the refusal is a warning.
        (let ((drover-test-recap-later t)
              (drover-test-recap-pending nil))
          (call-interactively #'drover-handoff)
          (should-not drover-handoff-test-warnings)
          (funcall (cdr (car drover-test-recap-pending)) (list :prompt "Hello"))
          (should (equal drover-handoff-test-warnings
                         '("Session s1 is not asked to hand its last reply off: it has no reply yet"))))
        ;; A harness drover sends no prompt to is refused before its reply is read.
        (setq drover-test-recap-calls nil)
        (drover-handoff-test-add :submit nil)
        (should (equal (cadr (should-error (call-interactively #'drover-handoff) :type 'user-error))
                       (concat "Session s1 is not asked to hand its last reply off: "
                               "its harness, Fake, takes no prompt from drover")))
        (should-not drover-test-recap-calls))
      ;; Nothing went, and nothing was said done.
      (should-not drover-handoff-test-submitted)
      (should-not (drover-handoff-test-jobs))
      (should-not drover-handoff-test-messages)
      ;; A reply that comes later is handed off once it does.
      (drover-handoff-test-add :submit (lambda (session text then _else)
                                         (push (cons (drover-session-id session) text) drover-handoff-test-submitted)
                                         (funcall then)))
      (let ((drover-test-recap-later t)
            (drover-test-recap-pending nil))
        (drover-handoff-test-on-row nil
          (call-interactively #'drover-handoff))
        (should-not drover-handoff-test-messages)
        (funcall (cdr (car drover-test-recap-pending)) (list :reply "Late."))
        (should (string-search "```markdown\nLate.\n```" (drover-handoff-test-take)))))))

(ert-deftest drover-handoff-test-row-long-reply ()
  "A long reply is quoted whole up to `drover-reply-limit' characters; past it, cut, and the quote says so."
  (drover-handoff-test-with
    (let* ((line (lambda (number) (format "Line %04d of a long reply, as an agent writes one." number)))
           (within (mapconcat line (number-sequence 1 300) "\n"))
           (long (mapconcat line (number-sequence 1 500) "\n"))
           (kept (string-trim-right (string-limit long drover-reply-limit)))
           (drover-test-recaps (list (list "s1" :reply within))))
      (should (= drover-reply-limit 20000))
      (should (< 4000 (length within) drover-reply-limit (length long)))
      ;; Longer than a recap tells, and within the bound: whole.
      (drover-handoff-test-on-row nil
        (call-interactively #'drover-handoff))
      (should (equal (drover-handoff-test-take)
                     (concat "From agent session [[agent-session:handfake/conv-1][Session s1]]:\n```markdown\n"
                             within "\n```\n\n" (drover-handoff-instruction-text))))
      ;; Past the bound: its first characters, and a line under the quote saying so.
      (setq drover-test-recaps (list (list "s1" :reply long)))
      (drover-handoff-test-on-row nil
        (call-interactively #'drover-handoff))
      (should (equal (drover-handoff-test-take)
                     (concat "From agent session [[agent-session:handfake/conv-1][Session s1]]:\n```markdown\n"
                             kept "\n```\n\n"
                             (format "The quote above is cut: it holds the first %d of the %d characters of the reply."
                                     (length kept) (length long))
                             "\n\n" (drover-handoff-instruction-text))))
      (should (<= (length kept) drover-reply-limit))
      (should (string-prefix-p kept long))
      ;; A reply of exactly the bound is whole, and nothing says otherwise.
      (let ((exact (string-limit long drover-reply-limit)))
        (should (equal (drover-handoff-reply-quote (drover-find 'fake "s1") (list :reply exact))
                       (concat "From agent session [[agent-session:handfake/conv-1][Session s1]]:\n```markdown\n"
                               exact "\n```"))))
      ;; What a host of an older drover tells of a long reply is its first lines: said so.
      (should (string-suffix-p "\n```\n\nThe quote above is cut: it holds the first lines of the reply."
                               (drover-handoff-reply-quote (drover-find 'fake "s1") (list :reply "Start…" :cut t)))))))

(ert-deftest drover-handoff-test-rows ()
  "On several rows selected, each session hands its last reply off, as a job; those refused are named."
  (drover-handoff-test-with
    (pcase-let ((`(,s1 ,s2 ,s3) (drover-handoff-test-sessions "s1" "s2" "s3")))
      (let ((drover-test-recaps (list (list "s1" :reply "First reply.")
                                      (list "s2" :prompt "Asked, not answered")
                                      (list "s3" :reply "Third reply.")))
            (third (generate-new-buffer " *hand-off session 3*"))
            (reports nil))
        ;; The third session takes prompts in a buffer of its own, as the first.
        (with-current-buffer third
          (make-pipe-process :name "hand-off-session-3" :buffer third :noquery t)
          (setq-local drover-session-at-point-function (lambda () (drover-find 'fake "s3"))))
        (drover-handoff-test-add
         :buffer (lambda (session)
                   (pcase (drover-session-id session)
                     ("s1" drover-handoff-test-buffer)
                     ("s3" (and (buffer-live-p third) third)))))
        (cl-letf (((symbol-function 'message)
                   (lambda (format-string &rest arguments)
                     (when format-string
                       (push (apply #'format-message format-string arguments) reports)))))
          (drover-handoff-test-on-row (list s1 s2 s3)
            (let ((transient-mark-mode t))
              (set-mark (point-min))
              (activate-mark)
              (call-interactively #'drover-handoff)
              ;; Done with the selection, as the other actions on several sessions are.
              (should-not (region-active-p))))
          (should (drover-handoff-test-wait (lambda () (and (null drover--bulk-jobs)
                                                            (length= drover-handoff-test-submitted 2))))))
        ;; Each session that replied got its own reply quoted, and the line.
        (should (equal (sort (copy-sequence drover-handoff-test-submitted) :key #'car)
                       (list (cons "s1" (concat "From agent session [[agent-session:handfake/conv-1][Session s1]]:\n"
                                                "```markdown\nFirst reply.\n```\n\n"
                                                (drover-handoff-instruction-text)))
                             (cons "s3" (concat "From agent session [[agent-session:handfake/conv-3][Session s3]]:\n"
                                                "```markdown\nThird reply.\n```\n\n"
                                                (drover-handoff-instruction-text))))))
        ;; One report, as a job gives one: what was done, and the session refused, with why.
        (should (equal (seq-filter (lambda (report) (string-search "hand-off" report))
                                   (append reports drover-handoff-test-warnings))
                       '("Asked for a hand-off of the last reply of 2 sessions; failed for Session s2 (it has no reply yet)")))
        (should-not drover-handoff-test-asked)
        ;; A piece quoted is of one session: several rows hand off no piece but their replies.
        (should (string-match-p "A hand-off of a piece is of one session"
                                (cadr (should-error (drover-handoff-test-on-row (list s1 s3)
                                                      (let ((drover-dispatch-quote "```\nA piece\n```"))
                                                        (call-interactively #'drover-handoff)))
                                                    :type 'user-error))))
        ;; With a prefix argument, each is asked for a fork.
        (setq drover-handoff-test-submitted nil)
        (drover-handoff-test-add :fork-hidden #'ignore)
        (drover-handoff-test-on-row (list s1 s3)
          (let ((current-prefix-arg '(4)))
            (call-interactively #'drover-handoff)))
        (should (drover-handoff-test-wait (lambda () (and (null drover--bulk-jobs)
                                                          (length= drover-handoff-test-submitted 2)))))
        (dolist (sent drover-handoff-test-submitted)
          (should (string-suffix-p (concat "\n```\n\n" (drover-handoff-instruction-text t)) (cdr sent))))
        (let ((kill-buffer-query-functions nil))
          (kill-buffer third))))))

(ert-deftest drover-handoff-test-row-other-host ()
  "A session of another host has its reply read from its host, whole, and gets its prompt through it."
  (drover-handoff-test-with
    (let ((submitted nil)
          (asked nil)
          (reply (list :reply "The lock is stale.\nRemove it."))
          (there (list (drover-anvil-test-peer-session "ses_1" :status 'idle
                                                        :engine 'handfake :engine-id "conv-9"))))
      (drover-test-register-simple
       'remote:core (lambda () there) :remote "core"
       :recap (lambda (&rest _) (ert-fail "Its recap, cut to a few lines, was asked"))
       :last-reply (lambda (session limit callback)
                     (push (list (drover-session-id session) limit) asked)
                     (funcall callback reply))
       :submit (lambda (session text then _else)
                 (push (cons (drover-session-id session) text) submitted)
                 (funcall then)))
      (drover-backend-changed 'remote:core)
      (let* ((session (drover-index-session '(remote:core . (opencode . "ses_1"))))
             (link (drover-session-link session)))
        (should (equal link "[[agent-session://core/handfake/conv-9][Core ses_1]]"))
        (drover-handoff-test-on-row nil
          (setq-local drover-session-at-point-function (lambda () session))
          (call-interactively #'drover-handoff))
        ;; Its host was asked for the reply whole, and is given the prompt: the quote, naming
        ;; the session with its host, and the line, replaced here.
        (should (equal asked (list (list '(opencode . "ses_1") drover-reply-limit))))
        (should (equal submitted
                       (list (cons '(opencode . "ses_1")
                                   (concat "From agent session [[agent-session://core/handfake/conv-9][Core ses_1]]:\n"
                                           "```markdown\nThe lock is stale.\nRemove it.\n```\n\n"
                                           (drover-handoff-instruction-text))))))
        (should (string-match-p "\\`Core ses_1 is asked to hand its last reply off to a fresh session: The lock is stale"
                                (car drover-handoff-test-messages)))
        ;; A long one: cut by its host, which tells its length.
        (setq reply (list :reply (make-string 20000 ?x) :length 31000)
              submitted nil)
        (drover-handoff-test-on-row nil
          (setq-local drover-session-at-point-function (lambda () session))
          (call-interactively #'drover-handoff))
        (should (string-search (concat "\n```\n\nThe quote above is cut: it holds the first 20000 of the 31000 "
                                       "characters of the reply.\n\n")
                               (cdr (car submitted))))
        ;; None there: refused, and nothing goes to its host.
        (setq reply nil
              submitted nil)
        (drover-handoff-test-on-row nil
          (setq-local drover-session-at-point-function (lambda () session))
          (should (string-suffix-p "is not asked to hand its last reply off: it has no reply yet"
                                   (cadr (should-error (call-interactively #'drover-handoff) :type 'user-error)))))
        (should-not submitted)
        ;; Nothing of it in this host's queue.
        (should-not (drover-handoff-test-jobs))))))

;;;; The user writes the prompt

(ert-deftest drover-handoff-test-quotes ()
  "The sessions a prompt quotes are those whose buffers it quotes a text of, but the one it goes to."
  (drover-handoff-test-with
    (pcase-let ((`(,s1 ,s2 ,s3) (drover-handoff-test-sessions "s1" "s2" "s3")))
      ;; As the prompt quotes a session's own buffer.
      (let ((quoted (with-current-buffer drover-handoff-test-buffer
                      (insert "* A heading\n#+begin_src elisp\n(cache)\n#+end_src\n")
                      (drover-prompt-format-context (current-buffer) (buffer-string) "markdown"))))
        (should (equal (drover-handoff-quotes quoted)
                       '(((:engine handfake :id "conv-1" :host nil)
                          . "* A heading\n#+begin_src elisp\n(cache)\n#+end_src"))))
        (should (equal (drover-handoff-sources quoted s2)
                       (list (cons s1 "* A heading\n#+begin_src elisp\n(cache)\n#+end_src"))))
        (should-not (drover-handoff-sources quoted s1)))
      (let ((text (concat "Look at these.\n\n"
                          (drover-handoff-test-quote s1 "The cache key ignores the host.")
                          (drover-handoff-test-quote s3 "The retry loop never stops.")
                          (drover-handoff-test-quote s1 "And its tests are missing.")
                          ;; A file quoted, a session on a line and one drover does not know hand nothing over.
                          "From [[file:/tmp/a.el::3][a.el:3]]:\n#+begin_src elisp\n(a)\n#+end_src\n\n"
                          "Agent session: " (drover-session-link s2) " — idle\n\n"
                          "From agent session [[agent-session:handfake/gone][Gone]]:\n#+begin_src markdown\nx\n#+end_src\n")))
        (should (equal (drover-handoff-sources text s2)
                       (list (cons s1 "The cache key ignores the host.\n\nAnd its tests are missing.")
                             (cons s3 "The retry loop never stops."))))
        ;; Sent to a session it quotes, that one is no source.
        (should (equal (mapcar #'car (drover-handoff-sources text s3)) (list s1)))
        ;; For a session not started yet, each is.
        (should (equal (mapcar #'car (drover-handoff-sources text nil)) (list s1 s3))))
      (should (equal (drover-handoff-question s1 "Session s2")
                     "Tell Session s1 that the piece quoted from it went to Session s2? ")))))

(ert-deftest drover-handoff-test-offer-declined ()
  "A prompt quoting another session offers to tell it, at each send; declined, nothing is noted."
  (drover-handoff-test-with
    (pcase-let ((`(,s1 ,s2) (drover-handoff-test-sessions "s1" "s2")))
      (let ((text (concat (drover-handoff-test-quote s1 "The cache key ignores the host.")
                          "Fix this in your branch.")))
        (setq drover-handoff-test-answers '(nil))
        (drover-handoff-test-send s2 text)
        ;; Asked once, in the command, once the target is known.
        (should (equal drover-handoff-test-asked
                       '("Tell Session s1 that the piece quoted from it went to Session s2? ")))
        ;; The prompt went as written.
        (should (equal (drover-handoff-test-sends)
                       (list (cons "s2" (concat "From agent session [[agent-session:handfake/conv-1][Session s1]]:\n"
                                                "```markdown\nThe cache key ignores the host.\n```\n\n"
                                                "Fix this in your branch.")))))
        (drover-handoff-test-wait #'ignore 0.2)
        (should-not (drover-items-list-of s1))
        (should-not (drover-handoff-test-notices s1))
        (should-not drover-handoff-test-model-asked)
        ;; Asked again at the next send.
        (setq drover-handoff-test-answers '(nil))
        (drover-handoff-test-send s2 text)
        (should (length= drover-handoff-test-asked 2))
        (should-not drover-handoff-test-submitted)))))

(ert-deftest drover-handoff-test-match ()
  "A source told has the piece's item, found by the cheap model, tell the session that took it, and a notice."
  (drover-handoff-test-with
    (pcase-let ((`(,s1 ,s2) (drover-handoff-test-sessions "s1" "s2")))
      (drover-items-set s1 (list (list :title "Fix the redraw" :status 'open)
                                 (list :title "Rework the cache key" :status 'open)
                                 (list :title "Ship the release" :status 'done)))
      (setq drover-handoff-test-model "2")
      (drover-handoff-test-send s2 (concat (drover-handoff-test-quote s1 "The cache key ignores the host.")
                                           "Fix this in your branch."))
      (should (length= drover-handoff-test-asked 1))
      ;; The model is not waited for: the command returned, the prompt gone.
      (should (length= (drover-handoff-test-sends) 1))
      (should-not (nth 2 (nth 1 (drover-handoff-test-items s1))))
      (should (drover-handoff-test-wait (lambda () (nth 2 (nth 1 (drover-handoff-test-items s1))))))
      ;; Given the piece and the titles of the items not done.
      (pcase-let ((`((,prompt . ,system)) drover-handoff-test-model-asked))
        (should (equal prompt (concat "Items:\n1. Fix the redraw\n2. Rework the cache key\n\n"
                                      "Piece:\nThe cache key ignores the host.")))
        (should (string-search "Answer with the number alone" system)))
      (should (equal (drover-handoff-test-items s1)
                     '((1 "Fix the redraw" nil)
                       (2 "Rework the cache key" "agent-session:handfake/conv-2")
                       (3 "Ship the release" nil))))
      ;; The source's agent is asked nothing.
      (should-not drover-handoff-test-submitted)
      (should (equal (drover-handoff-test-sends) (list (cons "s2" (cdar (drover-handoff-test-sends))))))
      ;; The item tells its session, with its status now, though it has no heading.
      (let ((item (drover-items--find (drover-items-list-of s1) 2)))
        (should (equal (mapcar #'drover-session-key (drover-items-sessions item)) '((fake . "s2"))))
        (should (eq (drover-session-status (car (drover-items-sessions item))) 'idle))
        (setq drover-test-sessions (list s1 (drover-test-session "s2" :status 'working :engine 'handfake
                                                                  :engine-id "conv-2")))
        (drover-backend-changed 'fake)
        (drover-changed-now)
        (should (eq (drover-session-status (car (drover-items-sessions item))) 'working)))
      ;; The notice: a fact, the item's number and title, the link of the session that took it.
      (should (equal (drover-handoff-test-notices s1)
                     '("The user handed item 2 of this session's list, \"Rework the cache key\", off to another session: [[agent-session:handfake/conv-2][Session s2]].  This notice needs no reply.")))
      (should (equal (car drover-handoff-test-messages)
                     "Session s1 is told that item 2, Rework the cache key, went to Session s2"))
      (should-not drover-handoff-test-warnings))))

(ert-deftest drover-handoff-test-two-sources ()
  "Each session quoted is asked about, and told alone when the user says so."
  (drover-handoff-test-with
    (pcase-let ((`(,s1 ,s2 ,s3) (drover-handoff-test-sessions "s1" "s2" "s3")))
      (drover-items-set s1 (list (list :title "Rework the cache key" :status 'open)))
      (drover-items-set s3 (list (list :title "Stop the retry loop" :status 'open)))
      (setq drover-handoff-test-model "1"
            drover-handoff-test-answers '(nil t))
      (drover-handoff-test-send s2 (concat (drover-handoff-test-quote s1 "The cache key ignores the host.")
                                           (drover-handoff-test-quote s3 "The retry loop never stops.")
                                           "Take both."))
      (should (equal (reverse drover-handoff-test-asked)
                     '("Tell Session s1 that the piece quoted from it went to Session s2? "
                       "Tell Session s3 that the piece quoted from it went to Session s2? ")))
      (should (drover-handoff-test-wait (lambda () (drover-handoff-test-notices s3))))
      (should (equal (drover-handoff-test-items s3) '((1 "Stop the retry loop" "agent-session:handfake/conv-2"))))
      (should (equal (drover-handoff-test-items s1) '((1 "Rework the cache key" nil))))
      (should-not (drover-handoff-test-notices s1))
      ;; Both told.
      (setq drover-handoff-test-answers '(t t))
      (drover-handoff-test-send s2 (concat (drover-handoff-test-quote s1 "The cache key ignores the host.")
                                           (drover-handoff-test-quote s3 "The retry loop never stops.")
                                           "Take both."))
      (should (drover-handoff-test-wait (lambda () (drover-handoff-test-notices s1))))
      (should (equal (drover-handoff-test-items s1) '((1 "Rework the cache key" "agent-session:handfake/conv-2"))))
      (should (length= (drover-handoff-test-notices s3) 2)))))

(ert-deftest drover-handoff-test-no-match ()
  "A piece no item is about, or one the model fails on, becomes an item titled from its first line."
  (drover-handoff-test-with
    (pcase-let ((`(,s1 ,s2) (drover-handoff-test-sessions "s1" "s2")))
      (drover-items-set s1 (list (list :title "Fix the redraw" :status 'open)))
      ;; None of them.
      (setq drover-handoff-test-model "0")
      (drover-handoff-test-send s2 (concat (drover-handoff-test-quote
                                            s1 (concat "\n- " (make-string 100 ?k) " is the cache key\nand more"))
                                           "Yours."))
      (should (drover-handoff-test-wait (lambda () (length= (drover-handoff-test-items s1) 2))))
      (let ((added (nth 1 (drover-handoff-test-items s1))))
        (should (equal (car added) 2))
        ;; Its first line saying something, bounded.
        (should (equal (nth 1 added) (concat (make-string 80 ?k) "…")))
        (should (equal (nth 2 added) "agent-session:handfake/conv-2")))
      (should (eq (plist-get (drover-items--find (drover-items-list-of s1) 2) :status) 'open))
      (should (string-match-p "handed item 2 of this session's list" (car (drover-handoff-test-notices s1))))
      ;; An answer naming no item of the list.
      (setq drover-handoff-test-model "Item 7, I think")
      (drover-handoff-test-send s2 (concat (drover-handoff-test-quote s1 "The parser drops commas.") "Yours."))
      (should (drover-handoff-test-wait (lambda () (length= (drover-handoff-test-items s1) 3))))
      (should (equal (nth 2 (drover-handoff-test-items s1))
                     '(3 "The parser drops commas." "agent-session:handfake/conv-2")))
      ;; The model failing.
      (setq drover-handoff-test-model 'fail)
      (drover-handoff-test-send s2 (concat (drover-handoff-test-quote s1 "The retry loop never stops.") "Yours."))
      (should (drover-handoff-test-wait (lambda () (length= (drover-handoff-test-items s1) 4))))
      (should (equal (nth 3 (drover-handoff-test-items s1))
                     '(4 "The retry loop never stops." "agent-session:handfake/conv-2")))
      (should (length= (drover-handoff-test-notices s1) 3))
      (should-not drover-handoff-test-warnings))))

(ert-deftest drover-handoff-test-no-list ()
  "A session without a list gets one, holding the piece, without the model."
  (drover-handoff-test-with
    (pcase-let ((`(,s1 ,s2) (drover-handoff-test-sessions "s1" "s2")))
      (should-not (drover-items-list-of s1))
      (drover-handoff-test-send s2 (concat (drover-handoff-test-quote s1 "The cache key ignores the host.") "Yours."))
      (should (drover-handoff-test-wait (lambda () (drover-items-list-of s1))))
      (should (equal (drover-handoff-test-items s1)
                     '((1 "The cache key ignores the host." "agent-session:handfake/conv-2"))))
      (should-not drover-handoff-test-model-asked)
      (should (length= (drover-handoff-test-notices s1) 1))
      ;; A list whose items are all done asks the model nothing either.
      (drover-items-set s1 (list (list :id 1 :title "The cache key ignores the host." :status 'done)))
      (drover-handoff-test-send s2 (concat (drover-handoff-test-quote s1 "The parser drops commas.") "Yours."))
      (should (drover-handoff-test-wait (lambda () (length= (drover-handoff-test-items s1) 2))))
      (should-not drover-handoff-test-model-asked))))

(ert-deftest drover-handoff-test-new-session ()
  "A piece sent to a session the prompt starts is noted once that session tells its conversation."
  (drover-handoff-test-with
    (pcase-let ((`(,s1) (drover-handoff-test-sessions "s1")))
      (setq drover-test-backend-engines '(handfake))
      (drover-handoff-test-send '(:backend fake :engine handfake :label "Fake session")
                                (concat (drover-handoff-test-quote s1 "The cache key ignores the host.")
                                        "Fix this."))
      ;; Asked before it starts, named by what starts.
      (should (equal drover-handoff-test-asked
                     '("Tell Session s1 that the piece quoted from it went to a new Fake session? ")))
      (let ((new (car (last drover-test-sessions))))
        (should (equal (drover-session-id new) "new-1"))
        (should (equal (drover-handoff-test-sends)
                       (list (cons "new-1" (concat "From agent session [[agent-session:handfake/conv-1][Session s1]]:\n"
                                                   "```markdown\nThe cache key ignores the host.\n```\n\nFix this.")))))
        ;; Its conversation is not known yet: nothing is noted, nor waited for.
        (should-not (drover-items-list-of s1))
        (setq drover-test-sessions
              (list s1 (drover-test-session "new-1" :engine 'handfake :engine-id "conv-new" :status 'working)))
        (drover-backend-changed 'fake)
        (drover-changed-now)
        (should (drover-handoff-test-wait (lambda () (drover-items-list-of s1)) 5))
        (should (equal (drover-handoff-test-items s1)
                       '((1 "The cache key ignores the host." "agent-session:handfake/conv-new"))))
        (should (string-search "[[agent-session:handfake/conv-new][Session new-1]]"
                               (car (drover-handoff-test-notices s1))))
        (should (equal (car drover-handoff-test-messages)
                       "Session s1 is told that item 1, The cache key ignores the host., went to a new Fake session"))))))

(ert-deftest drover-handoff-test-unnamed-target ()
  "A session that never tells its conversation is named by its key, past the wait."
  (drover-handoff-test-with
    (pcase-let ((`(,s1) (drover-handoff-test-sessions "s1")))
      (let ((drover-handoff-name-wait 0.5)
            (bare (drover-test-session "bare" :status 'working)))
        (setq drover-test-sessions (list s1 bare))
        (drover-backend-changed 'fake)
        (drover-changed-now)
        (drover-handoff-over (list (cons s1 "The cache key ignores the host.")) bare "Session bare")
        (should-not (drover-items-list-of s1))
        (should (drover-handoff-test-wait (lambda () (drover-items-list-of s1)) 5))
        (let ((item (car (plist-get (drover-items-list-of s1) :items))))
          (should (equal (plist-get (plist-get item :session) :key) '(fake . "bare")))
          (should (equal (mapcar #'drover-session-key (drover-items-sessions item)) '((fake . "bare")))))
        (should (string-search "off to another session: \"Session bare\" (fake/bare)."
                               (car (drover-handoff-test-notices s1))))
        ;; Once its engine tells its conversation, the item names it by that, which outlives its buffer.
        (setq drover-test-sessions
              (list s1 (drover-test-session "bare" :status 'idle :engine 'handfake :engine-id "conv-bare")))
        (drover-backend-changed 'fake)
        (drover-changed-now)
        (let ((list (drover-items-list-of s1)))
          (should (drover-items--refresh list))
          (should (equal (plist-get (car (plist-get list :items)) :session)
                         '(:engine handfake :id "conv-bare" :host nil :title "Session bare")))
          (should-not (drover-items--refresh list)))))))

(ert-deftest drover-handoff-test-notice-never-alone ()
  "The notice of a piece handed over starts no turn: it goes with the next prompt its session is sent."
  (drover-handoff-test-with
    (pcase-let ((`(,s1 ,s2) (drover-handoff-test-sessions "s1" "s2")))
      (drover-handoff-test-send s2 (concat (drover-handoff-test-quote s1 "The cache key ignores the host.") "Yours."))
      (should (drover-handoff-test-wait (lambda () (drover-handoff-test-notices s1))))
      (drover-handoff-test-wait #'ignore 0.3)
      ;; Nothing went to the session quoted.
      (should-not drover-handoff-test-submitted)
      (should (equal (mapcar #'car (drover-handoff-test-sends)) '("s2")))
      ;; Its next prompt carries it.
      (drover-handoff s1 "The parser drops commas.")
      (let ((text (drover-handoff-test-take)))
        (should (string-prefix-p "```\nThe parser drops commas.\n```\n\nHand the piece quoted above off" text))
        (should (string-suffix-p (concat "\n\nThe user handed item 1 of this session's list, "
                                         "\"The cache key ignores the host.\", off to another session: "
                                         "[[agent-session:handfake/conv-2][Session s2]].  This notice needs no reply.")
                                 text)))
      (should-not (drover-handoff-test-notices s1))
      ;; So does each kind of prompt drover sends: the prompt's own send,
      (drover-notice s1 "Fact two.")
      (setq drover-test-calls nil)
      (drover-handoff-test-send s1 "From the prompt")
      (should (equal (drover-handoff-test-sends) '(("s1" . "From the prompt\n\nFact two."))))
      ;; a prompt a command sends for the user, as building does,
      (drover-notice s1 "Fact three.")
      (setq drover-test-calls nil)
      (drover-prompt-send-to s1 "Go ahead")
      (should (equal (drover-handoff-test-sends) '(("s1" . "Go ahead\n\nFact three."))))
      ;; a prompt an agent sends through the tools,
      (drover-notice s1 "Fact four.")
      (let ((drover-anvil-callers nil)
            (drover-anvil-log-file nil))
        (drover-anvil--tool-send "fake/s1" "From an agent"))
      (should (equal (drover-handoff-test-take) "From an agent\n\nFact four."))
      ;; and a scheduled prompt, as it is delivered.
      (drover-notice s1 "Fact five.")
      (drover-notice s1 "Fact six.")
      (drover-schedule-deliver (drover-schedule-session-target s1) "Scheduled" :hidden t :origin "hand-off")
      (should (equal (drover-handoff-test-take) "Scheduled\n\nFact five.\n\nFact six."))
      (should-not (drover-handoff-test-notices s1)))))

(ert-deftest drover-handoff-test-scheduled-lines ()
  "A prompt scheduled from drover's prompt has its lines /handoff replaced as one sent has."
  (drover-handoff-test-with
    (let ((s1 (drover-find 'fake "s1")))
      (with-current-buffer (drover-prompt-buffer t)
        (setq default-directory temporary-file-directory)
        (insert (drover-handoff-test-quote s1 "The parser drops commas.") "/handoff\n")
        (cl-letf (((symbol-function 'drover-prompt-read-target) (lambda (&rest _) s1))
                  ((symbol-function 'drover-schedule-read-when)
                   (lambda (&optional _) (drover-schedule-when "in 1h"))))
          (drover-schedule-prompt)))
      (let ((job (seq-find (lambda (job) (equal (plist-get job :instruction) "in 1h")) (drover-schedule--jobs))))
        (should (string-suffix-p (concat "The parser drops commas.\n```\n\n" (drover-handoff-instruction-text))
                                 (plist-get job :prompt)))))))

(ert-deftest drover-handoff-test-scheduled-told-once-sent ()
  "A prompt scheduled that quotes another session asks as a send asks, and tells it once the prompt went.
Before, scheduling asked nothing.  Told at once, the source would learn
of a piece that had not gone, and might never go."
  (drover-handoff-test-with
    (pcase-let ((`(,s1 ,s2) (drover-handoff-test-sessions "s1" "s2")))
      (drover-items-set s2 (list (list :title "Rework the cache key" :status 'open)))
      (setq drover-handoff-test-model "1")
      (with-current-buffer (drover-prompt-buffer t)
        (setq default-directory temporary-file-directory)
        (insert (drover-handoff-test-quote s2 "The cache key ignores the host.") "Fix this later.")
        (cl-letf (((symbol-function 'drover-prompt-read-target) (lambda (&rest _) s1))
                  ((symbol-function 'drover-schedule-read-when)
                   (lambda (&optional _) (drover-schedule-when "in 1h"))))
          (drover-schedule-prompt)))
      ;; Asked as a send asks, at once.
      (should (equal drover-handoff-test-asked
                     '("Tell Session s2 that the piece quoted from it went to Session s1? ")))
      (let ((job (seq-find (lambda (job) (equal (plist-get job :instruction) "in 1h")) (drover-schedule--jobs))))
        (should (equal (plist-get job :handoff)
                       '((:conversation (:engine handfake :id "conv-2" :host nil)
                                        :piece "The cache key ignores the host."))))
        ;; Kept with the prompt, across a restart, and nothing told before it goes.
        (drover-schedule--save)
        (setq drover-schedule--queue (drover-schedule--queue-make))
        (drover-schedule-load)
        (should (plist-get (seq-find (lambda (other) (equal (plist-get other :id) (plist-get job :id)))
                                     (drover-schedule--jobs))
                           :handoff))
        (should-not (nth 2 (car (drover-handoff-test-items s2))))
        ;; It goes: then the session quoted is told.
        (let ((job (seq-find (lambda (other) (equal (plist-get other :id) (plist-get job :id)))
                             (drover-schedule--jobs))))
          (drover-schedule--status job 'sent)
          (drover-handoff--scheduled-sent)
          (should-not (plist-get job :handoff))))
      (should (drover-handoff-test-wait (lambda () (nth 2 (car (drover-handoff-test-items s2))))))
      (should (equal (drover-handoff-test-items s2) '((1 "Rework the cache key" "agent-session:handfake/conv-1"))))
      ;; Once: the queue changing again tells nothing more.
      (drover-handoff--scheduled-sent)
      (should (length= (drover-handoff-test-notices s2) 1))
      ;; Said no, nothing is kept.
      (setq drover-handoff-test-asked nil
            drover-handoff-test-answers (list nil))
      (with-current-buffer (drover-prompt-buffer t)
        (erase-buffer)
        (insert (drover-handoff-test-quote s2 "Another piece.") "Later too.")
        (cl-letf (((symbol-function 'drover-prompt-read-target) (lambda (&rest _) s1))
                  ((symbol-function 'drover-schedule-read-when)
                   (lambda (&optional _) (drover-schedule-when "in 2h"))))
          (drover-schedule-prompt)))
      (should (length= drover-handoff-test-asked 1))
      (should-not (plist-get (seq-find (lambda (job) (equal (plist-get job :instruction) "in 2h")) (drover-schedule--jobs))
                             :handoff)))))

(ert-deftest drover-handoff-test-scheduled-there-told-once-sent ()
  "A prompt another host keeps tells the sessions it quotes once that host says it went."
  (drover-handoff-test-with
    (pcase-let ((`(,s1) (drover-handoff-test-sessions "s1")))
      (drover-items-set s1 (list (list :title "Rework the cache key" :status 'open)))
      (setq drover-handoff-test-model "1")
      (require 'drover-remote-schedule)
      (let ((views nil)
            (drover-handoff--there-read nil))
        (cl-letf (((symbol-function 'drover-remote-schedule-views) (lambda () views))
                  ((symbol-function 'drover-remote--peer) #'ignore))
          (drover-handoff-scheduled-there
           (list :host "core" :id "job-1" :link "agent-session://core/handfake/conv-9" :title "Over there")
           (drover-handoff-scheduled-sources (list (cons s1 "The cache key ignores the host."))))
          (should (file-exists-p (drover-handoff-there-file)))
          (should (drover-handoff--there-wanted-p))
          ;; Pending there: nothing told.
          (setq views (list (list :host "core" :id "job-1" :status 'pending)))
          (drover-handoff--there-told "core")
          (should (length= (drover-handoff--there) 1))
          (should-not (drover-handoff-test-notices s1))
          ;; Across a restart, read again.
          (setq drover-handoff--there nil drover-handoff--there-read nil)
          (should (length= (drover-handoff--there) 1))
          ;; Sent there: told, as of a session of that host.
          (setq views (list (list :host "core" :id "job-1" :status 'sent)))
          (drover-handoff--there-told "core")
          (should-not (drover-handoff--there))
          (should-not (file-exists-p (drover-handoff-there-file)))
          (should (drover-handoff-test-wait (lambda () (drover-handoff-test-notices s1)))))))))

(provide 'drover-handoff-test)
;;; drover-handoff-test.el ends here
