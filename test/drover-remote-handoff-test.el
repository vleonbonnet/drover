;;; drover-remote-handoff-test.el --- Tests for pieces handed over between hosts  -*- lexical-binding: t; -*-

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

;; Handing a piece off when the user writes on one host about a session
;; another host runs, through two batch Emacs: this one, where the
;; user writes, and the agent of test/drover-remote-agent.el, which
;; owns the sessions s0 and s1, their lists of items, its cheap model,
;; answering what the tests say, and their notices.  The user writes
;; the prompt: a session of the agent quoted here has its piece noted
;; there, and its notice kept there, which goes with its next prompt.
;; The agent writes the prompt: the lines /handoff are replaced here,
;; or there for a peer that asks, as a phone does.  What a phone sends
;; is asked as a phone asks it.

;;; Code:

(require 'drover-remote-test)
(require 'drover-remote-items-test)
(require 'drover-remote-handoff)
(require 'drover-handoff)
(require 'drover-prompt)

(defconst drover-remote-handoff-test-notice
  "The user handed item %d of this session's list, \"%s\", off to another session: %s.  This notice needs no reply."
  "The notice a session is given, for `format'.")

(defmacro drover-remote-handoff-test-with (environment &rest body)
  "Run BODY as `drover-remote-items-test-with' does, with a session of this host, t.
ENVIRONMENT is the agent's more.  The session t runs the conversation
conv-t of the engine fake, which links name here; questions are
answered yes, noted in `asked'; the agent's session s0 holds a list of
three items, 1, open, 2, done, and 3, whose heading waits."
  (declare (indent 1) (debug t))
  `(drover-test-with-engines
     (drover-remote-items-test-with ,environment
       (let ((asked nil)
             (drover-prompt-buffer-name "*drover remote hand-off test*")
             (drover-prompt-require-features nil)
             (drover-prompt-new-targets nil)
             (org-mode-hook nil)
             (kill-ring nil))
         (drover-test-register-engine 'fake :directory #'ignore)
         (setq drover-test-sessions (list (drover-test-session "t" :engine 'fake :engine-id "conv-t" :status 'idle)))
         (drover-backend-changed 'fake)
         (drover-changed-now)
         (drover-remote-items-test-give)
         (unwind-protect
             (cl-letf (((symbol-function 'y-or-n-p) (lambda (question) (push question asked) t))
                       ((symbol-function 'drover-prompt--schedule-refresh) #'ignore))
               ,@body)
           (when-let* ((prompt (get-buffer drover-prompt-buffer-name)))
             (kill-buffer prompt)))))))

(defun drover-remote-handoff-test-notices (&optional id)
  "Return the notices pending for the agent's session ID, s0 by default, as (TEXT HELD)."
  (mapcar (lambda (notice) (list (aref notice 0) (eq (aref notice 1) t)))
          (plist-get (drover-remote-test-command "notices" :id (or id "s0")) :notices)))

(defun drover-remote-handoff-test-sessions (&optional id)
  "Return the session each item of the agent's session ID, s0 by default, records there."
  (mapcar (lambda (session) (and (stringp session) session))
          (plist-get (drover-remote-test-command "item-sessions" :id (or id "s0")) :sessions)))

(defun drover-remote-handoff-test-model (answer)
  "Have the agent's cheap model answer ANSWER, nil for a failure; return what it was asked since."
  (append (plist-get (drover-remote-test-command "cheap-model" :answer (or answer :false)) :asked) nil))

(defun drover-remote-handoff-test-send (target text)
  "Send TEXT, in Org, from drover's prompt to TARGET, which the picker answers."
  (with-current-buffer (drover-prompt-buffer t)
    (setq default-directory temporary-file-directory)
    (erase-buffer)
    (insert text)
    (cl-letf (((symbol-function 'drover-prompt-read-target) (lambda (&rest _) target)))
      (drover-prompt-submit))))

(ert-deftest drover-remote-handoff-test-source-there ()
  "A session of another host quoted here has its piece noted there, and its notice kept there."
  (drover-remote-handoff-test-with nil
    (let ((s0 (drover-remote-items-test-session))
          (target (drover-find 'fake "t")))
      (drover-remote-handoff-test-model "1")
      (drover-remote-handoff-test-send
       target
       (concat (format "From agent session %s:\n#+begin_src markdown\nThe cache key ignores the host.\n#+end_src\n\n"
                       (drover-session-link s0))
               "Fix this here."))
      ;; Asked here, in the command; the prompt went as written, to this host's session.
      (should (equal asked '("Tell Session s0 that the piece quoted from it went to Session t? ")))
      (should (equal (car drover-test-calls)
                     '(:send "t" "From agent session [[agent-session://agent/fake/s0][Session s0]]:\n```markdown\nThe cache key ignores the host.\n```\n\nFix this here."
                             fake-token)))
      ;; Its host is not waited for: told once it answered.
      (should (drover-remote-test-wait
               (lambda () (drover-remote-items-test-told "\\`Session s0 is told that item 1, Cache key, went to Session t\\'"))))
      ;; There: its own cheap model was given the piece and its items not done.
      (should (equal (drover-remote-handoff-test-model "1")
                     '("Items:\n1. Cache key\n3. Vendor\n\nPiece:\nThe cache key ignores the host.")))
      ;; The item records the session, named with its host.
      (should (equal (drover-remote-handoff-test-sessions) '("agent-session://viewer/fake/conv-t" nil nil)))
      ;; The notice is kept there, and started no turn.
      (should (equal (drover-remote-handoff-test-notices)
                     (list (list (format drover-remote-handoff-test-notice 1 "Cache key"
                                         "[[agent-session://viewer/fake/conv-t][Session t]]")
                                 nil))))
      (should-not (drover-remote-test-calls "send"))
      ;; Nothing of it is kept here.
      (should-not (file-exists-p (drover-items-file)))
      (should-not (drover-notices-pending '(fake . "conv-t")))
      (should-not (drover-notices-pending (drover--conversation-key s0)))
      ;; Read from there, the item tells this host's session, with its status here.
      (let ((item (car (plist-get (drover-remote-items-test-read) :items))))
        (should (equal (mapcar #'drover-session-key (drover-items-sessions item)) '((fake . "t"))))
        ;; And that it went there: its host told so, nobody chose it.
        (should-not (plist-get item :goes))
        (should (eq (drover-items-goes item) 'taken))
        (should (eq (drover-items-chosen-by item) 'handoff))
        (should (equal (drover-session-key (drover-items-taker item)) '(fake . "t")))
        (should (equal (drover-items--goes-words item) "another session: Session t"))
        (should-not (drover-items--to-send-p item)))
      ;; The tool that reads the list tells the same, the session by its link.
      (let ((first (car (alist-get 'items (drover-remote-items-test-tool #'drover-anvil--tool-items
                                                                         "remote:agent/fake/s0")))))
        (should (equal (alist-get 'goes first) "taken"))
        (should (equal (alist-get 'chosen_by first) "handoff"))
        (should (equal (alist-get 'session first) "agent-session:fake/conv-t")))
      ;; The next prompt its session is sent, from here, carries the notice, added there.
      (drover-handoff s0 "The parser drops commas.")
      (should (drover-remote-test-wait (lambda () (drover-remote-test-calls "send"))))
      (let ((text (nth 2 (car (drover-remote-test-calls "send")))))
        ;; Its line /handoff was replaced here, with this host's instruction.
        (should (string-prefix-p (concat "```\nThe parser drops commas.\n```\n\n" (drover-handoff-instruction-text))
                                 text))
        (should (string-suffix-p (concat "\n\n" (format drover-remote-handoff-test-notice 1 "Cache key"
                                                        "[[agent-session://viewer/fake/conv-t][Session t]]"))
                                 text)))
      (should-not (drover-remote-handoff-test-notices)))))

(ert-deftest drover-remote-handoff-test-notice-before-the-conversation ()
  "The notice a host gives its session before it knows its conversation reaches it once known, once.
Its host kept it by the session's own key, and looked at it no more once
the session told its conversation."
  (drover-remote-handoff-test-with nil
    (let ((target (drover-find 'fake "t"))
          (told nil)
          (file nil))
      (drover-remote-test-command "unlinked" :id "s1")
      (should (drover-remote-test-wait
               (lambda () (null (drover-session-engine-id (drover-remote-test-session "s1"))))))
      (drover-remote-handoff-test-model nil)
      (drover-remote-handoff-over (drover-remote-test-session "s1") "The export drops the footer."
                                  (drover-items-session-of target) (lambda (kept) (setq told kept)))
      (should (drover-remote-test-wait (lambda () told)))
      (should (plist-get told :number))
      ;; There, by the session's key meanwhile.
      (should (equal (mapcar #'car (drover-remote-handoff-test-notices "s1"))
                     (list (format drover-remote-handoff-test-notice (plist-get told :number)
                                   "The export drops the footer."
                                   "[[agent-session://viewer/fake/conv-t][Session t]]"))))
      ;; The session tells its conversation, of Claude Code, whose hooks take notices there.
      (setq file (plist-get (drover-remote-test-command "claude-notices" :id "s1" :hooks t
                                                        :conversation "0f1e2d3c-aaaa-bbbb-cccc-0000000000ff")
                            :file))
      ;; The notice went to its conversation, held for the hooks, written to their file, once.
      (should (equal (drover-remote-handoff-test-notices "s1")
                     (list (list (format drover-remote-handoff-test-notice (plist-get told :number)
                                         "The export drops the footer."
                                         "[[agent-session://viewer/fake/conv-t][Session t]]")
                                 t))))
      (should (file-exists-p file))
      (should (length= (alist-get 'notices (with-temp-buffer
                                             (insert-file-contents file)
                                             (json-parse-buffer :object-type 'alist :array-type 'list)))
                       1)))))

(ert-deftest drover-remote-handoff-test-items-there ()
  "Its host finds the item: one with a heading is tracked by it, a piece of none becomes an item."
  (drover-remote-handoff-test-with nil
    (let ((s0 (drover-remote-items-test-session))
          (s1 (drover-remote-test-session "s1"))
          (target (drover-find 'fake "t"))
          (told nil))
      (cl-flet ((over (piece to)
                  (setq told nil)
                  (drover-remote-handoff-over s0 piece (drover-items-session-of to)
                                              (lambda (kept) (setq told kept)))
                  ;; Nothing is waited for.
                  (should-not told)
                  (should (drover-remote-test-wait (lambda () told)))
                  told))
        ;; An item with a heading: the session serves the heading there, and the item records it too.
        (drover-remote-handoff-test-model "3")
        (should (equal (over "The vendor never answered." target) '(:number 3 :title "Vendor" :added nil)))
        (should (equal (drover-remote-handoff-test-sessions) '(nil nil "agent-session://viewer/fake/conv-t")))
        ;; The session that took it comes first of those its heading has.
        (let ((third (nth 2 (plist-get (drover-remote-items-test-read) :items))))
          (should (equal (drover-session-key (car (drover-items-sessions third))) '(fake . "t")))
          (should (eq (drover-items-goes third) 'taken)))
        ;; No item is about it: a new one, titled from the piece.
        (drover-remote-handoff-test-model "0")
        (should (equal (over "The retry loop never stops.\nIt spins." s1)
                       '(:number 4 :title "The retry loop never stops." :added t)))
        ;; The session that took it is the owner's own: named without a host there.
        (should (equal (drover-remote-handoff-test-sessions)
                       '(nil nil "agent-session://viewer/fake/conv-t" "agent-session:fake/s1")))
        ;; The model failing there: a new item as well.
        (drover-remote-handoff-test-model nil)
        (should (equal (over "The parser drops commas." target)
                       '(:number 5 :title "The parser drops commas." :added t)))
        (should (equal (mapcar #'car (drover-remote-handoff-test-notices))
                       (list (format drover-remote-handoff-test-notice 3 "Vendor"
                                     "[[agent-session://viewer/fake/conv-t][Session t]]")
                             (format drover-remote-handoff-test-notice 4 "The retry loop never stops."
                                     "[[agent-session:fake/s1][Session s1]]")
                             (format drover-remote-handoff-test-notice 5 "The parser drops commas."
                                     "[[agent-session://viewer/fake/conv-t][Session t]]"))))
        ;; A session telling no conversation cannot be named for another host.
        (setq told nil)
        (drover-remote-handoff-over s0 "A piece." (list :key '(fake . "bare") :title "Bare")
                                    (lambda (kept) (setq told kept)))
        (should (string-match-p "tells no conversation yet" (plist-get told :failure)))
        (should-not (drover-remote-test-calls "send"))))))

(ert-deftest drover-remote-handoff-test-scheduled-there ()
  "A prompt scheduled here on another host's queue, quoting a session there for another there, names the target with its host.
As on 2026-12-01: scheduled on Core for two sessions of Reaver, the
prompt went there, and the source's item named the target as Core's,
agent-session://core/opencode/…, archived: the link Reaver's queue told
of the prompt names no host, as a host names its own conversations, and
read here it named one of this host."
  (drover-remote-handoff-test-with nil
    (require 'drover-remote-schedule)
    (let* ((s0 (drover-remote-items-test-session))
           (s1 (drover-remote-test-session "s1"))
           (drover-handoff--there nil)
           (drover-handoff--there-read nil)
           (job nil))
      (drover-remote-test-command "terminal" :id "s1")
      (drover-remote-handoff-test-model "1")
      (with-current-buffer (drover-prompt-buffer t)
        (setq default-directory temporary-file-directory)
        (erase-buffer)
        (insert (format "From agent session %s:\n#+begin_src markdown\nThe cache key ignores the host.\n#+end_src\n\n"
                        (drover-session-link s0))
                "Fix this there.")
        (cl-letf (((symbol-function 'drover-prompt-read-target) (lambda (&rest _) s1))
                  ((symbol-function 'drover-schedule-read-when)
                   (lambda (&optional _) (drover-schedule-when "when turn ends"))))
          (drover-schedule-prompt)))
      (should (equal asked '("Tell Session s0 that the piece quoted from it went to Session s1? ")))
      ;; Kept there, its hand-off here until it went, the target named with its host.
      (setq job (car (drover-handoff--there)))
      (should (equal (plist-get job :host) "agent"))
      (should (equal (plist-get job :link) "agent-session://agent/fake/s1"))
      ;; What that host tells of the prompt names its host too.
      (should (drover-remote-test-wait
               (lambda () (seq-find (lambda (view) (equal (plist-get view :id) (plist-get job :id)))
                                    (drover-remote-schedule-views)))
               20))
      (should (equal (plist-get (seq-find (lambda (view) (equal (plist-get view :id) (plist-get job :id)))
                                          (drover-remote-schedule-views))
                                :link)
                     "agent-session://agent/fake/s1"))
      ;; It goes there; the source's item then names the target as its owner's own.
      (should (drover-remote-test-wait (lambda () (car (drover-remote-handoff-test-sessions))) 30))
      (should-not (drover-handoff--there))
      (should (equal (drover-remote-handoff-test-sessions) '("agent-session:fake/s1" nil nil)))
      (should (equal (car (car (drover-remote-handoff-test-notices)))
                     (format drover-remote-handoff-test-notice 1 "Cache key"
                             "[[agent-session:fake/s1][Session s1]]")))
      ;; A prompt this host keeps, for its own session, quoting one there:
      ;; the target is named as this host's.
      (drover-remote-handoff-test-model nil)
      (with-current-buffer (drover-prompt-buffer t)
        (erase-buffer)
        (insert (format "From agent session %s:\n#+begin_src markdown\nThe report is out.\n#+end_src\n\n"
                        (drover-session-link s0))
                "Read it later.")
        (let* ((buffer (generate-new-buffer " *session t*"))
               (session-buffer (symbol-function 'drover-session-buffer)))
          (with-current-buffer buffer
            (setq-local drover-session-at-point-function (lambda () (drover-find 'fake "t"))))
          (unwind-protect
              (cl-letf (((symbol-function 'drover-prompt-read-target) (lambda (&rest _) (drover-find 'fake "t")))
                        ((symbol-function 'drover-session-buffer)
                         (lambda (session)
                           (if (equal (drover-session-id session) "t") buffer (funcall session-buffer session))))
                        ((symbol-function 'drover-schedule-read-when)
                         (lambda (&optional _) (drover-schedule-when "in 1h"))))
                (drover-schedule-prompt))
            (kill-buffer buffer))))
      (should-not (drover-handoff--there))
      (let ((job (seq-find (lambda (job) (equal (plist-get job :instruction) "in 1h")) (drover-schedule--jobs))))
        (should (equal (plist-get job :handoff)
                       '((:conversation (:engine fake :id "s0" :host "agent") :piece "The report is out."))))
        (drover-schedule--status job 'sent)
        (drover-handoff--scheduled-sent))
      ;; Its piece, matching no item, becomes item 4 there.
      (should (drover-remote-test-wait (lambda () (nth 3 (drover-remote-handoff-test-sessions))) 30))
      (should (equal (drover-remote-handoff-test-sessions)
                     '("agent-session:fake/s1" nil nil "agent-session://viewer/fake/conv-t"))))))

(ert-deftest drover-remote-handoff-test-row-last-reply ()
  "The last reply of another host's session is read from its host, whole, and its prompt goes through it."
  (drover-remote-handoff-test-with nil
    (let ((s0 (drover-remote-items-test-session))
          (warnings nil)
          (sent (lambda () (mapcar (lambda (call) (nth 2 call)) (drover-remote-test-calls "send")))))
      (cl-letf (((symbol-function 'drover-warn)
                 (lambda (format-string &rest arguments) (push (apply #'format format-string arguments) warnings))))
        ;; On its row in a list here: nothing is waited for, and its host gives it the prompt.
        (with-temp-buffer
          (setq-local drover-view-p t)
          (setq-local drover-session-at-point-function (lambda () s0))
          (call-interactively #'drover-handoff))
        (should (drover-remote-test-wait (lambda () (funcall sent))))
        ;; Exactly the quote, the session named with its host, and the line, replaced here.
        (should (equal (funcall sent)
                       (list (concat "From agent session [[agent-session://agent/fake/s0][Session s0]]:\n"
                                     "```markdown\nReply of s0\n```\n\n"
                                     (drover-handoff-instruction-text)))))
        ;; A reply longer than a recap tells, and than the bound: its host cuts it at the bound,
        ;; and tells its length.
        (let* ((length (plist-get (drover-remote-test-command "reply" :id "s0" :lines 1500) :length))
               (told nil))
          (should (> length drover-reply-limit))
          (drover-recap s0 (lambda (recap) (setq told recap)))
          (should (drover-remote-test-wait (lambda () told)))
          (should (length< (plist-get told :reply) 4002))
          (setq told nil)
          (drover-last-reply s0 (lambda (reply) (setq told (or reply 'none))))
          (should (drover-remote-test-wait (lambda () told)))
          (should (equal (plist-get told :length) length))
          (should (length= (plist-get told :reply) drover-reply-limit))
          (should (string-prefix-p "Line 1 of the reply.\nLine 2 of the reply.\n" (plist-get told :reply)))
          (drover-handoff-last-reply s0 t)
          (should (drover-remote-test-wait (lambda () (length= (funcall sent) 2))))
          (let ((text (seq-find (lambda (text) (string-search "Line 2 of the reply." text)) (funcall sent))))
            (should (string-prefix-p (concat "From agent session [[agent-session://agent/fake/s0][Session s0]]:\n"
                                             "```markdown\nLine 1 of the reply.\nLine 2 of the reply.\n")
                                     text))
            (should (string-suffix-p (format (concat "\n```\n\nThe quote above is cut: it holds the first %d of the %d "
                                                     "characters of the reply.\n\n%s")
                                             drover-reply-limit length (drover-handoff-instruction-text t))
                                     text))))
        ;; A session that replied nothing: refused once its host told so, and nothing goes.
        (drover-remote-test-command "reply" :id "s0")
        (should-not warnings)
        (drover-handoff-last-reply s0)
        (should (drover-remote-test-wait (lambda () warnings)))
        (should (equal warnings '("Session s0 is not asked to hand its last reply off: it has no reply yet")))
        (drover-remote-test-settle 0.3)
        (should (length= (funcall sent) 2))
        ;; Nothing of it is kept here.
        (should-not (drover-notices-pending (drover--conversation-key s0)))))))

(ert-deftest drover-remote-handoff-test-phone ()
  "What a phone sends: a request `handoff' for a session quoted, and a prompt whose lines its host replaces."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-handoff-test-with '("DROVER_AGENT_VIEWERS=viewer" "DROVER_AGENT_ACCESS=act")
    (drover-remote-test-command "terminal" :id "s0")
    (let ((key ["fake" "s0"]))
      (drover-remote-handoff-test-model "1")
      ;; The user writes the prompt: once it went, the session quoted is told through its host.
      (pcase-let ((`(,reply ,error)
                   (drover-remote-items-test-ask
                    (list :op "handoff" :id "phone-h1" :key key :piece "The cache key ignores the host."
                          :to "agent-session:fake/s1" :title "Session s1"))))
        (should-not error)
        (should (equal reply '(:n 1 :ti "Cache key" :added :false))))
      (should (equal (drover-remote-handoff-test-sessions) '("agent-session:fake/s1" nil nil)))
      (should (equal (drover-remote-handoff-test-notices)
                     (list (list (format drover-remote-handoff-test-notice 1 "Cache key"
                                         "[[agent-session:fake/s1][Session s1]]")
                                 nil))))
      ;; The list tells the phone where the item went: taken, by the first of its sessions.
      (let* ((list (plist-get (car (drover-remote-items-test-ask (list :op "items" :key key))) :list))
             (first (aref (plist-get list :items) 0)))
        (should (equal (plist-get first :g) "taken"))
        (should (equal (plist-get (aref (plist-get first :ss) 0) :k) ["fake" "s1"]))
        ;; An item no session took tells what the user chose, nothing yet.
        (should (eq (plist-get (aref (plist-get list :items) 2) :g) :false)))
      ;; Asked again, its answer lost, it is told what was done, and nothing is noted twice.
      (pcase-let ((`(,reply ,error)
                   (drover-remote-items-test-ask
                    (list :op "handoff" :id "phone-h1" :key key :piece "The cache key ignores the host."
                          :to "agent-session:fake/s1" :title "Session s1"))))
        (should-not error)
        (should (equal reply '(:n 1 :ti "Cache key" :added :false))))
      (should (length= (drover-remote-handoff-test-notices) 1))
      ;; What it asks is checked.
      (dolist (bad `(((:op "handoff" :key ,key :piece "A piece." :to "agent-session:fake/s1") . "no identifier")
                     ((:op "handoff" :id "phone-h2" :key ["fake" "none"] :piece "A piece." :to "agent-session:fake/s1")
                      . "no such session here")
                     ((:op "handoff" :id "phone-h3" :key ,key :piece "  " :to "agent-session:fake/s1") . "no piece")
                     ((:op "handoff" :id "phone-h4" :key ,key :piece "A piece." :to "fake/s1")
                      . "the session that took the piece is named by no link")
                     ((:op "handoff" :id "phone-h5" :key ,key :piece "A piece."
                           :to "agent-session:no-such-engine-anywhere/x")
                      . "the session that took the piece is named by no link")))
        (should (equal (cadr (drover-remote-items-test-ask (car bad))) (cdr bad))))
      (should (length= (drover-remote-handoff-test-notices) 1))
      ;; The agent writes the prompt: a prompt asking for it has its lines /handoff replaced there.
      (pcase-let ((`(,reply ,error)
                   (drover-remote-items-test-ask
                    (list :op "act" :id "phone-a1" :action "send" :keys (vector key)
                          :args (list :text "> The parser drops commas.\n\n/handoff to fork" :handoff t)))))
        (should-not error)
        (should (equal (plist-get reply :out) [t])))
      (should (drover-remote-test-wait (lambda () (drover-remote-test-calls "send"))))
      (let ((text (nth 2 (car (drover-remote-test-calls "send")))))
        (should (string-prefix-p "> The parser drops commas.\n\nHand the piece quoted above off to a fork of this session:\n"
                                 text))
        ;; And it carried the notice pending for its session.
        (should (string-suffix-p "This notice needs no reply." text)))
      (should-not (drover-remote-handoff-test-notices))
      ;; Without asking, its prompt goes as written.
      (drover-remote-items-test-ask
       (list :op "act" :id "phone-a2" :action "send" :keys (vector key)
             :args (list :text "> The parser drops commas.\n\n/handoff")))
      (should (drover-remote-test-wait (lambda () (length= (drover-remote-test-calls "send") 2))))
      (should (equal (nth 2 (car (last (drover-remote-test-calls "send")))) "> The parser drops commas.\n\n/handoff")))))

(defun drover-remote-handoff-test-instruction (&optional fork)
  "Return the instruction the agent replaces a line /handoff with: drover's own.
To a fork with FORK.  Whatever this host's `drover-handoff-instruction'."
  (let ((drover-handoff-instruction (eval (car (get 'drover-handoff-instruction 'standard-value)) t)))
    (drover-handoff-instruction-text fork)))

(ert-deftest drover-remote-handoff-test-phone-lines ()
  "What a phone sends to have its lines /handoff replaced in a session started and in a prompt scheduled.
The host replaces them with its own instruction when asked (handoff
true): before a session it starts takes its prompt, and as a prompt it
keeps goes, not as it is scheduled.  A request without the member has
its lines go as written, as before."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-handoff-test-with '("DROVER_AGENT_VIEWERS=viewer" "DROVER_AGENT_ACCESS=act")
    (drover-remote-test-command "terminal" :id "s0")
    (let* ((peer (drover-remote--peer "agent"))
           (work (drover-remote-test-mkdir "work"))
           (text "> The parser drops commas.\n\n/handoff\n\n> The lexer too.\n\n/handoff to fork")
           (expanded (concat "> The parser drops commas.\n\n" (drover-remote-handoff-test-instruction)
                             "\n\n> The lexer too.\n\n" (drover-remote-handoff-test-instruction t)))
           ;; Not this host's instruction: a phone holds none, and its host's is the one that goes.
           (drover-handoff-instruction "This host's own, which must not go: %m.")
           (prompts (lambda () (mapcar #'cdr (drover-remote-test-calls "prompt"))))
           (sent (lambda () (mapcar (lambda (call) (nth 2 call)) (drover-remote-test-calls "send"))))
           (jobs (lambda ()
                   (mapcar (lambda (job) (list (plist-get job :p) (plist-get job :st)))
                           (plist-get (car (drover-remote--wait peer (list :op "jobs") 10)) :jobs)))))
      ;; The host tells that it does so.
      (should (member "handoff-lines" (drover-remote--peer-caps peer)))
      (should (string-prefix-p "Hand the piece quoted above off to a fresh session:\n" (drover-remote-handoff-test-instruction)))
      ;; A session started with a prompt: its lines replaced before it takes the prompt.
      (pcase-let ((`(,reply ,error) (drover-remote--wait peer (list :op "new" :id "phone-n1" :b "fake" :e "fake"
                                                                    :directory work :text text :handoff t)
                                                         30)))
        (should-not error)
        (should (equal (plist-get reply :key) ["fake" "new1"]))
        (should (eq (plist-get reply :unsent) :false)))
      (should (equal (funcall prompts) (list (list "new1" expanded))))
      ;; Without the member, as an older app asks: the prompt as written.
      (pcase-let ((`(,reply ,error) (drover-remote--wait peer (list :op "new" :id "phone-n2" :b "fake" :e "fake"
                                                                    :directory work :text text)
                                                         30)))
        (should-not error)
        (should (equal (plist-get reply :key) ["fake" "new2"])))
      (should (equal (car (last (funcall prompts))) (list "new2" text)))
      ;; Anything but true is not asked.
      (pcase-let ((`(,_reply ,error) (drover-remote--wait peer (list :op "new" :id "phone-n3" :b "fake" :e "fake"
                                                                     :directory work :text text :handoff "yes")
                                                          30)))
        (should-not error))
      (should (equal (car (last (funcall prompts))) (list "new3" text)))
      ;; A prompt scheduled: kept as written, its lines replaced as it goes.
      (pcase-let ((`(,reply ,error) (drover-remote--wait
                                     peer (list :op "schedule" :id "phone-s1" :key ["fake" "s0"] :text text
                                                :at (+ (float-time) 3) :handoff t)
                                     10)))
        (should-not error)
        (should (equal (plist-get (plist-get reply :job) :p) text))
        (should (equal (plist-get (plist-get reply :job) :st) "pending"))
        (should-not (funcall sent)))
      (should (drover-remote-test-wait (lambda () (funcall sent)) 30))
      (should (equal (funcall sent) (list expanded)))
      ;; The queue tells it as written still, once it went.
      (should (drover-remote-test-wait (lambda () (equal (funcall jobs) (list (list text "sent")))) 30))
      ;; One without the member goes as written.
      (pcase-let ((`(,_reply ,error) (drover-remote--wait
                                      peer (list :op "schedule" :id "phone-s2" :key ["fake" "s0"] :text text
                                                 :at (+ (float-time) 2))
                                      10)))
        (should-not error))
      (should (drover-remote-test-wait (lambda () (length= (funcall sent) 2)) 30))
      (should (equal (funcall sent) (list expanded text)))
      ;; A prompt that recurs: each copy has its lines replaced as it goes, the prompt kept as written.
      (pcase-let ((`(,reply ,error) (drover-remote--wait
                                     peer (list :op "schedule" :id "phone-s3" :key ["fake" "s0"]
                                                :text "> Every morning.\n\n/handoff" :w "every day 9:00" :handoff t)
                                     10)))
        (should-not error)
        (should (equal (plist-get (plist-get reply :job) :p) "> Every morning.\n\n/handoff"))
        (should (plist-get (plist-get (plist-get reply :job) :w) :ev))
        (should (equal (plist-get (drover-remote-test-command "recur" :job (plist-get (plist-get reply :job) :id))
                                  :prompt)
                       (concat "> Every morning.\n\n" (drover-remote-handoff-test-instruction))))))))

(defun drover-remote-handoff-test-schedule (id key text &rest more)
  "Ask the agent to schedule TEXT for its session KEY, as request ID with MORE; return (REPLY ERROR)."
  (drover-remote--wait (drover-remote--peer "agent")
                       (append (list :op "schedule" :id id :key key :text text) more)
                       20))

(defun drover-remote-handoff-test-job-status (id)
  "Return the status the agent tells of its scheduled prompt ID, a string, or nil."
  (when-let* ((job (seq-find (lambda (job) (equal (plist-get job :id) id))
                             (plist-get (car (drover-remote--wait (drover-remote--peer "agent") (list :op "jobs") 10))
                                        :jobs))))
    (plist-get job :st)))

(ert-deftest drover-remote-handoff-test-phone-scheduled-tells ()
  "What a phone sends to have the sessions a scheduled prompt quotes told, once the prompt went.
The host keeping the queue tells them, as it tells those its own user's
scheduled prompt quotes: a session of its own in its list and with a
notice, one of the host that asked through that host's request
`handoff'.  A prompt cancelled tells nothing; one that recurs, with its
first copy; a request naming no session works as before."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-handoff-test-with nil
    (drover-remote-test-command "terminal" :id "s1")
    (let ((peer (drover-remote--peer "agent"))
          (s1 ["fake" "s1"])
          (sent (lambda () (mapcar (lambda (call) (nth 2 call)) (drover-remote-test-calls "send")))))
      (should (member "jobs-handoff" (drover-remote--peer-caps peer)))
      ;; A session of the host keeping the queue, quoted in a prompt for another of its sessions.
      (drover-remote-handoff-test-model "1")
      (pcase-let ((`(,reply ,error)
                   (drover-remote-handoff-test-schedule
                    "phone-t1" s1 "Fix this there." :at (+ (float-time) 3)
                    :tell (vector (list :key ["fake" "s0"] :piece "The cache key ignores the host.")
                                  ;; Where the prompt goes: quoting it hands nothing over.
                                  (list :key s1 :host :false :piece "Its own lines.")
                                  ;; Quoted twice: told once, both pieces.
                                  (list :key ["fake" "s0"] :host "agent" :piece "And the port.")))))
        (should-not error)
        (should (equal (plist-get (plist-get reply :job) :st) "pending"))
        ;; Not as it is scheduled: once it went.
        (should (equal (drover-remote-handoff-test-sessions) '(nil nil nil)))
        (should-not (drover-remote-handoff-test-notices)))
      (should (drover-remote-test-wait (lambda () (car (drover-remote-handoff-test-sessions))) 30))
      (should (equal (funcall sent) '("Fix this there.")))
      (should (equal (drover-remote-handoff-test-sessions) '("agent-session:fake/s1" nil nil)))
      (should (equal (drover-remote-handoff-test-notices)
                     (list (list (format drover-remote-handoff-test-notice 1 "Cache key"
                                         "[[agent-session:fake/s1][Session s1]]")
                                 nil))))
      ;; The model there was given both pieces of the session quoted twice, and no session was told its own.
      (should (equal (drover-remote-handoff-test-model "0")
                     '("Items:\n1. Cache key\n3. Vendor\n\nPiece:\nThe cache key ignores the host.\n\nAnd the port.")))
      (should-not (drover-remote-handoff-test-notices "s1"))
      ;; A prompt cancelled tells nothing.
      (pcase-let ((`(,reply ,error)
                   (drover-remote-handoff-test-schedule
                    "phone-t2" s1 "Never mind." :at (+ (float-time) 2)
                    :tell (vector (list :key ["fake" "s0"] :piece "The retry loop never stops.")))))
        (should-not error)
        (let ((job (plist-get (plist-get reply :job) :id)))
          (pcase-let ((`(,_ ,error) (drover-remote--wait peer (list :op "unschedule" :job job) 10)))
            (should-not error))
          (drover-remote-test-settle 4)
          (should (equal (drover-remote-handoff-test-job-status job) "cancelled"))))
      (should (equal (funcall sent) '("Fix this there.")))
      (should (length= (drover-remote-handoff-test-sessions) 3))
      (should (length= (drover-remote-handoff-test-notices) 1))
      ;; A session of the host that asked: told through that host, which keeps its list and its notice.
      ;; It grants the queue's host what a prompt takes, as hosts grant each other.
      (setopt drover-remote-peers (mapcar (lambda (entry) (append entry (list :access 'act))) drover-remote-peers))
      (drover-remote-reconfigure)
      ;; A grant is told as hosts greet: connected anew.
      (spyglass-disconnect (drover-remote--peer-connection peer))
      (should (drover-remote-test-wait
               (lambda ()
                 (and (eq (drover-remote--peer-state peer) 'open)
                      (equal (plist-get (drover-remote-test-command "granted" :peer "viewer") :access) "act")))
               30))
      (cl-letf (((symbol-function 'drover-cheap-generate) (lambda (&rest _) (ert-fail "This host's model was asked"))))
        (pcase-let ((`(,_reply ,error)
                     (drover-remote-handoff-test-schedule
                      "phone-t3" s1 "Look at this one." :at (+ (float-time) 2)
                      :tell (vector (list :key ["fake" "t"] :host "viewer" :piece "The report is out.\nSecond line.")))))
          (should-not error))
        (should (drover-remote-test-wait (lambda () (drover-items-list-of (drover-find 'fake "t"))) 30))
        (let ((item (car (plist-get (drover-items-list-of (drover-find 'fake "t")) :items))))
          (should (equal (plist-get item :title) "The report is out."))
          (should (equal (drover-items-session-link (plist-get item :session)) "agent-session://agent/fake/s1")))
        (should (equal (mapcar (lambda (notice) (plist-get notice :text))
                               (drover-notices-pending (drover--conversation-key (drover-find 'fake "t"))))
                       (list (format drover-remote-handoff-test-notice 1 "The report is out."
                                     "[[agent-session://agent/fake/s1][Session s1]]")))))
      ;; A prompt that recurs tells them with its first copy, and no more with the next.
      (pcase-let ((`(,reply ,error)
                   (drover-remote-handoff-test-schedule
                    "phone-t4" s1 "Each morning." :w "every day 9:00"
                    :tell (vector (list :key ["fake" "s0"] :piece "The parser drops commas.")))))
        (should-not error)
        (let ((job (plist-get (plist-get reply :job) :id)))
          (should (length= (drover-remote-handoff-test-sessions) 3))
          (drover-remote-test-command "recur" :job job)
          (should (drover-remote-test-wait (lambda () (length= (drover-remote-handoff-test-sessions) 4)) 30))
          (should (equal (nth 3 (drover-remote-handoff-test-sessions)) "agent-session:fake/s1"))
          (drover-remote-test-command "recur" :job job)
          (should (drover-remote-test-wait (lambda () (length= (funcall sent) 4)) 30))
          (drover-remote-test-settle 1)
          (should (length= (drover-remote-handoff-test-sessions) 4))))
      ;; Without the member, as an older app asks: scheduled as before, and nobody told.
      (pcase-let ((`(,reply ,error) (drover-remote-handoff-test-schedule "phone-t5" s1 "Plain." :at (+ (float-time) 2))))
        (should-not error)
        (should (equal (plist-get (plist-get reply :job) :p) "Plain.")))
      (should (drover-remote-test-wait (lambda () (member "Plain." (funcall sent))) 30))
      (drover-remote-test-settle 1)
      (should (length= (drover-remote-handoff-test-sessions) 4))
      ;; What it sends is checked, each refusal named, and nothing scheduled.
      (let ((count (length (plist-get (car (drover-remote--wait peer (list :op "jobs") 10)) :jobs)))
            (piece "A piece."))
        (dolist (bad `(("t-b1" "nobody" . "sessions to tell of no known shape")
                       ("t-b2" ,(make-vector 21 (list :key ["fake" "s0"] :piece piece)) . "more than 20 sessions to tell")
                       ("t-b3" ["s0"] . "a session to tell of no known shape")
                       ("t-b4" ,(vector (list :key "fake/s0" :piece piece)) . "a session to tell of no known shape")
                       ("t-b5" ,(vector (list :key ["fake" "s0"] :piece "  ")) . "a session to tell of no known shape")
                       ("t-b6" ,(vector (list :key ["fake" "s0"] :host "no such host!" :piece piece))
                        . "a session to tell of no known shape")
                       ("t-b7" ,(vector (list :key ["fake" "s0"] :host "elsewhere" :piece piece))
                        . "a session to tell runs on elsewhere, which is no peer of this host")
                       ("t-b8" ,(vector (list :key ["fake" "nope"] :piece piece)) . "no session fake/nope to tell")
                       ("t-b9" ,(vector (list :key ["fake" "nope"] :host "viewer" :piece piece))
                        . "no session fake/nope of viewer to tell")))
          (ert-info ((car bad))
            (should (equal (cadr (drover-remote-handoff-test-schedule (car bad) s1 "x" :turn t :tell (cadr bad)))
                           (cddr bad)))))
        (should (length= (plist-get (car (drover-remote--wait peer (list :op "jobs") 10)) :jobs) count)))
      ;; A long piece is cut as one that travels to a session's host.
      (let ((told (drover-remote-schedule--told
                   (drover-session-create :backend 'fake :id "none")
                   (vector (list :key ["fake" "t"] :piece (make-string 30000 ?p))))))
        (should (length= (plist-get (car told) :piece) drover-remote-handoff-piece-limit))
        (should (equal (plist-get (car told) :conversation) '(:engine fake :id "conv-t" :host nil)))))))

(ert-deftest drover-remote-handoff-test-phone-scheduled-tells-third-host ()
  "A scheduled prompt quoting a session of a third host has that host told, by the host keeping the queue.
The phone asks the host of the prompt's session alone; that host asks
the third, its peer, the request `handoff', once the prompt went."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-handoff-test-with nil
    (drover-remote-test-command "terminal" :id "s1")
    ;; Another host, a peer of the agent, which it dials, and of this one, for what the test asks it.
    (let ((registration (with-environment-variables
                            (("DROVER_AGENT_DIAL" (expand-file-name "agent/server.json" dir))
                             ("DROVER_AGENT_ACCESS" "full") ("DROVER_AGENT_LINKABLE" "1") ("DROVER_AGENT_ORG" "1"))
                          (drover-remote-test-start-another dir "other" "agent"))))
      (setopt drover-remote-peers (append drover-remote-peers `(("other" :dial t :local ,registration))))
      (drover-remote-reconfigure))
    (should (drover-remote-test-wait
             (lambda () (when-let* ((other (drover-remote--peer "other"))) (eq (drover-remote--peer-state other) 'open)))
             30))
    (let ((drover-remote-test-agent-name "other"))
      (drover-remote-test-command "add" :ids ["o1"])
      (drover-remote-test-command "change" :ids ["o1"] :status "idle" :now t))
    ;; The agent lists the third host's session.
    (should (drover-remote-test-wait
             (lambda () (member "other/fake/o1" (append (plist-get (drover-remote-test-command "listed") :keys) nil)))
             30))
    (pcase-let ((`(,_reply ,error)
                 (drover-remote-handoff-test-schedule
                  "phone-o1" ["fake" "s1"] "Fix what the other host found." :at (+ (float-time) 3)
                  :tell (vector (list :key ["fake" "o1"] :host "other" :piece "The lock is stale.\nRemove it.")))))
      (should-not error))
    (let ((drover-remote-test-agent-name "other"))
      ;; Nothing before the prompt went; then its list holds the piece, naming the session that
      ;; took it with its host, and its notice waits there.
      (should-not (drover-remote-handoff-test-sessions "o1"))
      (should (drover-remote-test-wait (lambda () (drover-remote-handoff-test-sessions "o1")) 40))
      (should (equal (drover-remote-handoff-test-sessions "o1") '("agent-session://agent/fake/s1")))
      (should (equal (drover-remote-handoff-test-notices "o1")
                     (list (list (format drover-remote-handoff-test-notice 1 "The lock is stale."
                                         "[[agent-session://agent/fake/s1][Session s1]]")
                                 nil)))))
    ;; The prompt went to its session, on the agent, where nothing of the piece is kept.
    (should (equal (mapcar (lambda (call) (nth 2 call)) (drover-remote-test-calls "send"))
                   '("Fix what the other host found.")))
    (should (equal (drover-remote-handoff-test-sessions) '(nil nil nil)))
    (should-not (drover-remote-handoff-test-notices "s1"))))

(ert-deftest drover-remote-handoff-test-read-access ()
  "A host granted read access notes nothing there."
  (drover-remote-handoff-test-with '("DROVER_AGENT_ACCESS=read")
    (let ((s0 (drover-remote-items-test-session))
          (told nil))
      (should (equal (drover-remote-handoff-refusal s0) "agent grants this host read access"))
      (drover-handoff-over (list (cons s0 "A piece.")) (drover-find 'fake "t") "Session t")
      (should (equal (drover-remote-items-test-told "is not told")
                     "Session s0 is not told its piece went to Session t: agent grants this host read access"))
      ;; Asked all the same, as a peer of an older drover's might, it is refused there.
      (pcase-let ((`(,_reply ,error)
                   (drover-remote-items-test-ask
                    (list :op "handoff" :id "viewer-h1" :key ["fake" "s0"] :piece "A piece."
                          :to "agent-session:fake/s1"))))
        (setq told error))
      (should (string-match-p "has read access" told))
      (should-not (drover-remote-handoff-test-notices))
      (should (equal (drover-remote-handoff-test-sessions) '(nil nil nil))))))

(ert-deftest drover-remote-handoff-test-notice-given-there ()
  "A notice given another host's session is kept there, once, and starts no turn."
  (drover-remote-handoff-test-with nil
    (let ((s0 (drover-remote-items-test-session))
          (told 'waiting))
      (drover-notice-give s0 "  The cache was emptied.\n" (lambda (why) (setq told why)))
      (should (eq told 'waiting))
      (should (drover-remote-test-wait (lambda () (not (eq told 'waiting)))))
      (should-not told)
      (should (equal (drover-remote-handoff-test-notices) '(("The cache was emptied." nil))))
      (should-not (drover-remote-test-calls "send"))
      (should-not (drover-notices-pending (drover--conversation-key s0)))
      ;; Asked again after its stream ended, it is not given twice.
      (dotimes (_ 2)
        (should (equal (plist-get (car (drover-remote-items-test-ask
                                        (list :op "notice" :id "viewer-n1" :key ["fake" "s1"] :text "Once.")))
                                  :kept)
                       t)))
      (should (equal (drover-remote-handoff-test-notices "s1") '(("Once." nil))))
      ;; Its host says why it keeps none.
      (dolist (case '((["fake" "nobody"] "Lost." "no such session here")
                      (["fake" "s1"] " \n" "an empty notice tells nothing")
                      (["fake" "s1"] :false "an empty notice tells nothing")))
        (pcase-let ((`(,key ,text ,why) case))
          (should (equal (cadr (drover-remote-items-test-ask
                                (list :op "notice" :id (format "viewer-%s" (random 1000000)) :key key :text text)))
                         why)))))))

(ert-deftest drover-remote-handoff-test-notice-read-access ()
  "A host granted read access gives no notice there, asked or not."
  (drover-remote-handoff-test-with '("DROVER_AGENT_ACCESS=read")
    (let ((told nil))
      (drover-notice-give (drover-remote-items-test-session) "Fact." (lambda (why) (setq told why)))
      (should (equal told "agent grants this host read access"))
      (should (string-match-p "has read access"
                              (cadr (drover-remote-items-test-ask
                                     (list :op "notice" :id "viewer-n2" :key ["fake" "s0"] :text "Fact.")))))
      (should-not (drover-remote-handoff-test-notices)))))

(ert-deftest drover-remote-handoff-test-session-of-an-item-given ()
  "An agent here gives an item of another host's list its session: named there by its link, its host told."
  (drover-remote-handoff-test-with nil
    (let ((answer (drover-remote-items-test-tool
                   #'drover-anvil--tool-items-set
                   (vector '((id . 1) (title . "Cache key") (status . "open") (session . "fake/t"))
                           '((title . "Of the agent") (status . "open") (session . "remote:agent/fake/s1")))
                   "remote:agent/fake/s0" :json-false)))
      (should (equal (alist-get 'outcome answer) "kept"))
      (should (equal (drover-remote-handoff-test-sessions)
                     '("agent-session://viewer/fake/conv-t" nil nil "agent-session:fake/s1")))
      ;; Told back with the list: this host's own session, and the owner's.
      (let ((items (alist-get 'items answer)))
        (should (equal (alist-get 'key (car (alist-get 'sessions (nth 0 items)))) "fake/t"))
        (should (equal (alist-get 'key (car (alist-get 'sessions (nth 3 items)))) "remote:agent/fake/s1")))
      ;; One the owner does not know is refused there, named.
      (let ((refusal (cadr (should-error
                            (drover-remote-items-test-tool
                             #'drover-anvil--tool-items-set
                             (vector '((title . "Made up") (status . "open") (session . "agent-session:fake/nobody")))
                             "remote:agent/fake/s0" :json-false)))))
        (should (string-search "#1 \"Made up\" names a session drover does not know, agent-session:fake/nobody" refusal))))))

(ert-deftest drover-remote-handoff-test-claude-code-there ()
  "The notice of a Claude Code session of another host is written there, for its hooks."
  (drover-remote-handoff-test-with nil
    (let* ((conversation "0f1e2d3c-aaaa-bbbb-cccc-0000000000aa")
           (file (plist-get (drover-remote-test-command "claude-notices" :id "s1" :conversation conversation
                                                        :hooks t)
                            :file))
           (told nil))
      (should (drover-remote-test-wait
               (lambda () (eq (drover-session-engine (drover-remote-test-session "s1")) 'claude-code))))
      (should (eq (plist-get (drover-remote-test-command "file-info" :file file) :size) :false))
      (drover-remote-handoff-over (drover-remote-test-session "s1") "The cache key ignores the host."
                                  (drover-items-session-of (drover-find 'fake "t"))
                                  (lambda (kept) (setq told kept)))
      (should (drover-remote-test-wait (lambda () told)))
      (should (equal told '(:number 1 :title "The cache key ignores the host." :added t)))
      ;; Its owner wrote the file its hook takes, and holds the notice: no prompt carries it.
      (should (string-suffix-p (concat "claude-code-notices/" conversation ".json") file))
      (should (natnump (plist-get (drover-remote-test-command "file-info" :file file) :size)))
      (should (equal (drover-remote-handoff-test-notices "s1")
                     (list (list (format drover-remote-handoff-test-notice 1 "The cache key ignores the host."
                                         "[[agent-session://viewer/fake/conv-t][Session t]]")
                                 t))))
      ;; Nothing is written on this host.
      (should-not (file-exists-p (drover-claude-code-notices-directory))))))

(ert-deftest drover-remote-handoff-test-turn-travels ()
  "A record tells the status of its turn when its status shows another, and a peer reads it."
  (drover-test-with-state
    (drover-test-with-backend (list (drover-test-session "a" :status 'done :since 5.0 :engine-id "e-a"
                                                         :background '("Probe")))
      (let ((plain (drover-remote-encode-record '(fake . "a") (drover-index-session '(fake . "a")))))
        (should-not (plist-member plain :turn)))
      (drover-set-background-work (drover-index-session '(fake . "a")) t)
      (drover-changed-now)
      (let* ((record (drover-index-session '(fake . "a")))
             (wire (drover-remote-encode-record '(fake . "a") record))
             (there (drover-remote-decode-record wire "agent" 'remote:agent 0)))
        (should (equal (plist-get wire :status) "working"))
        (should (equal (plist-get wire :turn) "done"))
        ;; Shown as working there too, its turn over: nothing waits for its work.
        (should (eq (drover-session-status there) 'working))
        (should (eq (drover-session-turn-status there) 'done))
        (should-not (drover-session-turn-open-p there))
        (should-not (drover-session-working-p there)))
      ;; A value that is no status tells none.
      (let ((there (drover-remote-decode-record (list :k ["fake" "a"] :status "idle" :turn 7) "agent" 'remote:agent 0)))
        (should (eq (drover-session-turn-status there) 'idle))))))

(provide 'drover-remote-handoff-test)
;;; drover-remote-handoff-test.el ends here
