;;; drover-subagent-notice-test.el --- Tests of telling a parent of its subagent's question  -*- lexical-binding: t; -*-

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

;; The questions of OpenCode subagents told to their parents: a notice
;; once, the wake of an idle parent once the question has waited, and
;; nothing told again across a restart.  The OpenCode backend is a fake
;; one, named opencode, whose prompts are recorded.

;;; Code:

(require 'ert)
(require 'drover-test-helpers)
(require 'drover-subagent-notice)

(defvar drover-subagent-notice-test--served nil
  "The sessions the fake OpenCode backend serves.")

(defvar drover-subagent-notice-test--submitted nil
  "The prompts the fake OpenCode backend took, newest first, as (ID . TEXT).")

(defconst drover-subagent-notice-test-child-key '(opencode . "ses_child")
  "The key of the subagent the tests give a question to.")

(defmacro drover-subagent-notice-test-with (&rest body)
  "Run BODY with a fake OpenCode backend, its state fresh, and the mode on."
  (declare (indent 0) (debug t))
  `(drover-test-with-backend nil
     (drover-test-with-state
       (let ((drover-subagent-notice-test--served nil)
             (drover-subagent-notice-test--submitted nil)
             (drover-subagent-notice-wake-delay 300)
             (drover-subagent-notice--told nil)
             (drover-subagent-notice--read nil)
             (drover-subagent-notice--timers nil)
             (drover-subagent-notice-mode nil))
         (drover-register-backend
          'opencode
          :label "OpenCode"
          :sessions (lambda () drover-subagent-notice-test--served)
          :submit (lambda (session text then _else)
                    (push (cons (drover-session-id session) text)
                          drover-subagent-notice-test--submitted)
                    (funcall then)))
         (unwind-protect
             (progn
               (drover-subagent-notice-mode 1)
               ,@body)
           (drover-subagent-notice-mode -1))))))

(defun drover-subagent-notice-test-session (id &rest properties)
  "Return an OpenCode session ID with PROPERTIES, as the fake backend serves it."
  (apply #'drover-session-create
         (append properties
                 (list :backend 'opencode :id id :engine 'opencode :engine-id id
                       :title (concat "Session " id)))))

(defun drover-subagent-notice-test-parent (&optional status)
  "Return the parent session, its turn at STATUS, `done' by default."
  (drover-subagent-notice-test-session "ses_parent" :status (or status 'done)))

(defun drover-subagent-notice-test-child (&rest properties)
  "Return the subagent asking a question, with PROPERTIES replacing its own."
  (apply #'drover-subagent-notice-test-session "ses_child"
         (append properties
                 (list :status 'waiting :parent "ses_parent" :title "Rework the cache"
                       :requests '((:kind question :summary "Delete branch fix-login?"))))))

(defun drover-subagent-notice-test-change (sessions)
  "Make SESSIONS the fake OpenCode backend's, and run what changed."
  (setq drover-subagent-notice-test--served sessions)
  (drover-backend-changed 'opencode)
  (drover-changed-now))

(defun drover-subagent-notice-test-notices ()
  "Return the texts of the notices pending for the parent, oldest first, or nil unlisted."
  (when-let* ((parent (drover-index-session '(opencode . "ses_parent"))))
    (mapcar (lambda (notice) (plist-get notice :text))
            (drover-notices-pending (drover--conversation-key parent)))))

(defun drover-subagent-notice-test-told ()
  "Return what is told of the subagent, (KEY SIGNATURE WOKEN), or nil."
  (assoc drover-subagent-notice-test-child-key drover-subagent-notice--told))

(ert-deftest drover-subagent-notice-test-question-told-once ()
  "A subagent's question is noted to its parent once, whatever changes meanwhile."
  (drover-subagent-notice-test-with
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent) (drover-subagent-notice-test-child)))
    (let ((notices (drover-subagent-notice-test-notices)))
      (should (length= notices 1))
      (should (string-match-p "opencode/ses_child" (car notices)))
      (should (string-match-p "Delete branch fix-login\\?" (car notices)))
      (should (string-match-p "drover-session-answer" (car notices))))
    (should (equal (drover-subagent-notice-test-told) '((opencode . "ses_child") "Delete branch fix-login?" nil)))
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent) (drover-subagent-notice-test-child)))
    (should (length= (drover-subagent-notice-test-notices) 1))
    ;; The parent is idle, so the question is timed to wake it.
    (should (assoc drover-subagent-notice-test-child-key drover-subagent-notice--timers))
    (should-not drover-subagent-notice-test--submitted)))

(ert-deftest drover-subagent-notice-test-on-as-drover-starts ()
  "Drover turns the mode on as it starts, with no setting of the user's."
  (should (memq #'drover-subagent-notice-mode drover-start-hook)))

(ert-deftest drover-subagent-notice-test-same-title-told-again ()
  "Two questions of one subagent, titled alike, are told one after the other by their identifiers."
  (drover-subagent-notice-test-with
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent)
           (drover-subagent-notice-test-child :requests '((:kind question :id "frm_1" :summary "Questions")))))
    (should (length= (drover-subagent-notice-test-notices) 1))
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent)
           (drover-subagent-notice-test-child :requests '((:kind question :id "frm_2" :summary "Questions")))))
    (should (length= (drover-subagent-notice-test-notices) 2))
    (should (equal (nth 1 (drover-subagent-notice-test-told)) "frm_2"))))

(ert-deftest drover-subagent-notice-test-notice-quotes-the-title ()
  "The notice names the subagent and the title of its question, and tells the question is read apart."
  (drover-subagent-notice-test-with
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent) (drover-subagent-notice-test-child)))
    (let ((notice (car (drover-subagent-notice-test-notices))))
      (should (string-match-p "The subagent \"Rework the cache\" (opencode/ses_child) waits on a question titled \"Delete branch fix-login\\?\"" notice))
      (should (string-match-p "Read it with the drover-session tool" notice))
      (should-not (string-match-p "asks:" notice)))))

(ert-deftest drover-subagent-notice-test-permission-left-alone ()
  "A permission request is the user's: no notice, no wake."
  (drover-subagent-notice-test-with
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent)
           (drover-subagent-notice-test-child :requests '((:kind permission :summary "Run rm -rf build")))))
    (should-not (drover-subagent-notice-test-notices))
    (should-not drover-subagent-notice--timers)
    (should-not (drover-subagent-notice-test-told))))

(ert-deftest drover-subagent-notice-test-answered-before-told ()
  "A question answered before its parent is told is told to nobody, and a new one is."
  (drover-subagent-notice-test-with
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent)
           (drover-subagent-notice-test-child :requests nil :status 'working)))
    (should-not (drover-subagent-notice-test-notices))
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent) (drover-subagent-notice-test-child)))
    (should (length= (drover-subagent-notice-test-notices) 1))
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent)
           (drover-subagent-notice-test-child :requests nil :status 'working)))
    (should-not (drover-subagent-notice-test-told))
    (should-not drover-subagent-notice--timers)
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent) (drover-subagent-notice-test-child)))
    (should (length= (drover-subagent-notice-test-notices) 2))))

(ert-deftest drover-subagent-notice-test-running-parent-not-woken ()
  "A parent in the middle of its turn reads the notice itself: no wake is timed."
  (drover-subagent-notice-test-with
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent 'working) (drover-subagent-notice-test-child)))
    (should (length= (drover-subagent-notice-test-notices) 1))
    (should-not drover-subagent-notice--timers)
    ;; Idle when its turn ends, without having read it: the wake is timed then.
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent 'done) (drover-subagent-notice-test-child)))
    (should (assoc drover-subagent-notice-test-child-key drover-subagent-notice--timers))
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent 'working) (drover-subagent-notice-test-child)))
    (should-not drover-subagent-notice--timers)))

(ert-deftest drover-subagent-notice-test-idle-parent-woken-once ()
  "An idle parent is woken by a prompt once the question still waits, and never twice."
  (drover-subagent-notice-test-with
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent) (drover-subagent-notice-test-child)))
    (should (assoc drover-subagent-notice-test-child-key drover-subagent-notice--timers))
    (drover-subagent-notice--wake drover-subagent-notice-test-child-key "Delete branch fix-login?")
    (should (length= drover-subagent-notice-test--submitted 1))
    (let ((text (cdr (car drover-subagent-notice-test--submitted))))
      (should (equal (car (car drover-subagent-notice-test--submitted)) "ses_parent"))
      (should (string-match-p "has waited 5 minutes" text))
      (should (string-match-p "opencode/ses_child" text))
      ;; The notice pending for the parent rode with the prompt.
      (should (string-match-p "waits on a question titled" text))
      ;; Its summary reads that a tool sent it, not its text.
      (should (drover-subagent-notice-prompt-p text))
      (should-not (drover-subagent-notice-prompt-p "The subagent of the parser has waited too long.")))
    (should (nth 2 (drover-subagent-notice-test-told)))
    (should-not (drover-subagent-notice-test-notices))
    (drover-subagent-notice--wake drover-subagent-notice-test-child-key "Delete branch fix-login?")
    (should (length= drover-subagent-notice-test--submitted 1))))

(ert-deftest drover-subagent-notice-test-answered-before-wake ()
  "A question answered before its wake is due wakes nobody."
  (drover-subagent-notice-test-with
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent) (drover-subagent-notice-test-child)))
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent)
           (drover-subagent-notice-test-child :requests nil :status 'working)))
    (should-not drover-subagent-notice--timers)
    (drover-subagent-notice--wake drover-subagent-notice-test-child-key "Delete branch fix-login?")
    (should-not drover-subagent-notice-test--submitted)))

(ert-deftest drover-subagent-notice-test-no-wake-when-untimed ()
  "Nil `drover-subagent-notice-wake-delay' tells the parent and never wakes it."
  (drover-subagent-notice-test-with
    (let ((drover-subagent-notice-wake-delay nil))
      (drover-subagent-notice-test-change
       (list (drover-subagent-notice-test-parent) (drover-subagent-notice-test-child)))
      (should (length= (drover-subagent-notice-test-notices) 1))
      (should-not drover-subagent-notice--timers))))

(ert-deftest drover-subagent-notice-test-restart-tells-nothing-again ()
  "A restart tells the parent of a question already told nothing again."
  (drover-subagent-notice-test-with
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent) (drover-subagent-notice-test-child)))
    (should (length= (drover-subagent-notice-test-notices) 1))
    (setq drover-subagent-notice--told nil
          drover-subagent-notice--read nil)
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent) (drover-subagent-notice-test-child)))
    (should (length= (drover-subagent-notice-test-notices) 1))
    (should (equal (drover-subagent-notice-test-told) '((opencode . "ses_child") "Delete branch fix-login?" nil)))))

(ert-deftest drover-subagent-notice-test-unreadable-file-written-anew ()
  "A file of questions that does not read is replaced by the next question told."
  (drover-subagent-notice-test-with
    (make-directory drover-state-directory t)
    (with-temp-file (drover-subagent-notice-file)
      (insert "not data"))
    (setq drover-subagent-notice--read nil)
    (let ((warned nil))
      (cl-letf (((symbol-function 'drover-warn)
                 (lambda (&rest _) (push t warned))))
        (drover-subagent-notice-test-change
         (list (drover-subagent-notice-test-parent) (drover-subagent-notice-test-child))))
      (should warned))
    (should (length= (drover-subagent-notice-test-notices) 1))
    (should (equal (drover-read-data (drover-subagent-notice-file) 1 :questions)
                   '(((opencode . "ses_child") "Delete branch fix-login?" nil))))))

(ert-deftest drover-subagent-notice-test-parent-listed-later ()
  "A question whose parent is not listed yet is told once the parent is."
  (drover-subagent-notice-test-with
    (drover-subagent-notice-test-change (list (drover-subagent-notice-test-child)))
    (should-not (drover-subagent-notice-test-told))
    (should-not (drover-subagent-notice-test-notices))
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent) (drover-subagent-notice-test-child)))
    (should (length= (drover-subagent-notice-test-notices) 1))))

(ert-deftest drover-subagent-notice-test-on-again-keeps-wakes ()
  "Turned on while on, as reloading drover does, the mode keeps the wakes due; turned off, it cancels them."
  (should (get 'drover-subagent-notice-mode 'restart-on-reload))
  (drover-subagent-notice-test-with
    (drover-subagent-notice-test-change
     (list (drover-subagent-notice-test-parent) (drover-subagent-notice-test-child)))
    (let ((timer (alist-get drover-subagent-notice-test-child-key drover-subagent-notice--timers nil nil #'equal)))
      (should (memq timer timer-list))
      (drover-subagent-notice-mode 1)
      (should (equal drover-subagent-notice--timers (list (cons drover-subagent-notice-test-child-key timer))))
      (should (memq timer timer-list))
      (should (length= (drover-subagent-notice-test-notices) 1))
      (drover-subagent-notice-mode -1)
      (should-not drover-subagent-notice--timers)
      (should-not (memq timer timer-list)))))

(provide 'drover-subagent-notice-test)
;;; drover-subagent-notice-test.el ends here
