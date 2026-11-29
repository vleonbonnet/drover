;;; drover-pending-test.el --- Tests of prompts sent to a session waiting on its user  -*- lexical-binding: t; -*-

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

;; A backend `pend', registered over the fake one, asks as front ends
;; that do not ask themselves do (`drover-pending-check'), and delivers
;; through `drover-pending-deliver', recording what it sends, dismisses
;; and answers.  The question is answered by stubbing
;; `read-multiple-choice', the queue of prompts by stubbing its delivery.

;;; Code:

(require 'drover-test-helpers)
(require 'drover-pending)

(defvar drover-pending-test-calls nil
  "What the backend `pend' did, newest first.")

(defvar drover-pending-test-dismiss-fails nil
  "A message the backend's :dismiss fails with, or nil to succeed.")

(defun drover-pending-test-register (&optional dismisses)
  "Register the backend `pend'; with DISMISSES, it dismisses requests."
  (apply #'drover-test-register-simple 'pend (lambda () drover-test-sessions)
         :respond (lambda (session) (push (list :respond (drover-session-id session)) drover-pending-test-calls))
         :check #'drover-pending-check
         :waits #'drover-pending-waits
         :send (lambda (session text token)
                 (drover-pending-deliver session text token
                                         (lambda () (push (list :send (drover-session-id session) text)
                                                          drover-pending-test-calls))))
         (and dismisses
              (list :dismiss (lambda (session then else)
                               (push (list :dismiss (drover-session-id session)) drover-pending-test-calls)
                               (if drover-pending-test-dismiss-fails
                                   (funcall else drover-pending-test-dismiss-fails)
                                 (funcall then)))
                    :dismiss-confirms t))))

(defun drover-pending-test-session (id status)
  "Return a session ID of the backend `pend' in STATUS, waiting on a question when `waiting'."
  (drover-session-create :backend 'pend :id id :title (concat "Session " id) :status status
                         :requests (and (eq status 'waiting)
                                        (list (list :kind 'question :summary "Which file?")))))

(defmacro drover-pending-test-with (dismisses &rest body)
  "Run BODY with the backend `pend' registered, dismissing when DISMISSES."
  (declare (indent 1) (debug t))
  `(drover-test-with-backend nil
     (let ((drover-pending-test-calls nil)
           (drover-pending-test-dismiss-fails nil))
       (drover-pending-test-register ,dismisses)
       ,@body)))

(defmacro drover-pending-test-answering (key &rest body)
  "Run BODY with the question answered KEY; the choices offered go to `offered'."
  (declare (indent 1) (debug t))
  `(let ((offered nil)
         (asked nil))
     (cl-letf (((symbol-function 'read-multiple-choice)
                (lambda (prompt choices &rest _)
                  (setq asked prompt
                        offered (mapcar #'cadr choices))
                  (assq ,key choices))))
       ,@body)))

(ert-deftest drover-pending-test-not-waiting ()
  "A session waiting on nothing asks nothing: its prompt goes."
  (drover-pending-test-with t
    (let ((session (drover-pending-test-session "a" 'working)))
      (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) (error "Asked"))))
        (should-not (drover-backend-call session :check "Go" nil)))
      (drover-backend-call session :send "Go" nil)
      (should (equal drover-pending-test-calls '((:send "a" "Go")))))))

(ert-deftest drover-pending-test-choices ()
  "Waiting, it asks; sending is offered only where the backend dismisses requests."
  (drover-pending-test-with t
    (let ((session (drover-pending-test-session "a" 'waiting)))
      (drover-pending-test-answering ?s
        (should (equal (drover-backend-call session :check "Go" nil) '(:pending dismiss)))
        (should (equal offered '("send" "queue" "answer" "cancel" "discard")))
        (should (string-match-p "\\`Session a waits for your answer to a question (.Which file\\?.); it reads" asked)))
      (drover-pending-test-answering ?q
        (should (equal (drover-backend-call session :check "Go" nil) '(:pending queue))))
      (drover-pending-test-answering ?c
        (should (eq (drover-backend-call session :check "Go" nil) 'cancel)))
      (drover-pending-test-answering ?d
        (should (eq (drover-backend-call session :check "Go" nil) 'discard)))))
  (drover-pending-test-with nil
    (let ((session (drover-pending-test-session "a" 'waiting)))
      (drover-pending-test-answering ?q
        (drover-backend-call session :check "Go" nil)
        (should (equal offered '("queue" "answer" "cancel" "discard")))))))

(ert-deftest drover-pending-test-answer ()
  "Answering opens the request, the prompt kept."
  (drover-pending-test-with t
    (let ((drover-test-sessions (list (drover-pending-test-session "a" 'waiting))))
      (drover-pending-test-answering ?a
        (should (eq (drover-backend-call (car drover-test-sessions) :check "Go" nil) 'cancel)))
      (should (equal drover-pending-test-calls '((:respond "a")))))))

(ert-deftest drover-pending-test-waits ()
  "A prompt queued behind the requests does not hand the session its turn; one sent past them does."
  (should (drover-pending-waits nil '(:pending queue)))
  (should-not (drover-pending-waits nil '(:pending dismiss)))
  (should-not (drover-pending-waits nil nil))
  (should-not (drover-pending-waits nil 'fake-token)))

(ert-deftest drover-pending-test-deliver-dismiss ()
  "Sending past the requests dismisses them first; a dismissal refused sends nothing, told."
  (drover-pending-test-with t
    (let ((session (drover-pending-test-session "a" 'waiting))
          (warnings nil))
      (drover-backend-call session :send "Go" '(:pending dismiss))
      (should (equal (reverse drover-pending-test-calls) '((:dismiss "a") (:send "a" "Go"))))
      (setq drover-pending-test-calls nil
            drover-pending-test-dismiss-fails "the terminal died")
      (cl-letf (((symbol-function 'drover-warn) (lambda (format &rest args) (push (apply #'format format args) warnings))))
        (drover-backend-call session :send "Go" '(:pending dismiss)))
      (should (equal drover-pending-test-calls '((:dismiss "a"))))
      (should (equal warnings '("Could not dismiss the requests of Session a: the terminal died; the prompt is in the kill ring"))))))

(ert-deftest drover-pending-test-deliver-queue ()
  "Queued, the prompt goes through the queue of prompts, to the session's conversation, unsent now."
  (drover-pending-test-with t
    (let ((session (drover-pending-test-session "a" 'waiting))
          (delivered nil))
      (require 'drover-schedule)
      (cl-letf (((symbol-function 'drover-schedule-session-target) (lambda (s) (list :target (drover-session-id s))))
                ((symbol-function 'drover-schedule-deliver)
                 (lambda (target prompt &rest properties) (push (list target prompt properties) delivered))))
        (drover-backend-call session :send "Go" '(:pending queue)))
      (should-not drover-pending-test-calls)
      (should (equal delivered '(((:target "a") "Go" (:hidden t :origin "queued behind its requests"))))))))

(ert-deftest drover-pending-test-queue-refused ()
  "A prompt the queue cannot take is told, in the kill ring."
  (drover-pending-test-with t
    (let ((session (drover-pending-test-session "a" 'waiting))
          (warnings nil))
      (require 'drover-schedule)
      (cl-letf (((symbol-function 'drover-schedule-session-target)
                 ;; As an argument: `user-error' curves the quotes of its format, by the locale.
                 (lambda (_) (user-error "%s" "Session a does not know its conversation's identifier yet")))
                ((symbol-function 'drover-warn) (lambda (format &rest args) (push (apply #'format format args) warnings))))
        (should-not (drover-pending-queue session "Go")))
      (should (equal warnings '("Could not queue the prompt for Session a: Session a does not know its conversation's identifier yet; it is in the kill ring"))))))

(ert-deftest drover-pending-test-dismiss-command ()
  "Dismissing acts on the sessions waiting on their user, through their backends."
  (drover-pending-test-with t
    (let ((session (drover-pending-test-session "a" 'waiting))
          (dismissed nil))
      (drover-dismiss-requests session (lambda () (setq dismissed t)) #'ignore)
      (should dismissed)
      (cl-letf (((symbol-function 'drover--confirm) #'ignore))
        (drover-dismiss session))
      (should (equal drover-pending-test-calls '((:dismiss "a") (:dismiss "a")))))))

(ert-deftest drover-pending-test-dismiss-unsupported ()
  "A backend dismissing no request says so, through ELSE."
  (drover-pending-test-with nil
    (let ((session (drover-pending-test-session "a" 'waiting))
          (refused nil))
      (drover-dismiss-requests session #'ignore (lambda (message) (setq refused message)))
      (should (equal refused "Pend sessions do not support dismiss")))))

(provide 'drover-pending-test)
;;; drover-pending-test.el ends here
