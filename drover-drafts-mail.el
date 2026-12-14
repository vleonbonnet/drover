;;; drover-drafts-mail.el --- Send the drafts of emails through mu4e  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: mail, tools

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

;; The sender of the drafts of emails (see `drover-drafts-senders'):
;; mu4e composes the message in a buffer no window shows, and message
;; sends it.  A reply goes to all the recipients of the message it
;; replies to, found by its Message-ID with mu, in its thread, from the
;; mu4e context that message came to; a new message goes from the
;; context of its From address, else the current one.  The context the
;; user was in is restored after.  The functions of `message-sent-hook'
;; that would ask the user something, such as one capturing the
;; message in Org, are left out (`drover-drafts-mail-hooks-left-out').
;; The files the draft carries are attached as MML parts, which message
;; encodes as it sends.
;; The draft's outcome is the message's mu4e:msgid: link.
;;
;; mu4e has no function composing a message without showing it, so
;; this follows `mu4e--draft' without its display, through mu4e's
;; internal functions as of mu4e 1.14: one mu4e no longer has is told
;; as the draft's failure.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)

(declare-function drover-command-run "drover-command" (name command callback &optional directory tail))
(declare-function mu4e-context-current "ext:mu4e-context" (&optional output))
(declare-function mu4e-context-name "ext:mu4e-context" (context))
(declare-function mu4e-context-vars "ext:mu4e-context" (context))
(declare-function mu4e-context-switch "ext:mu4e-context" (&optional force name))
(declare-function mu4e-context-determine "ext:mu4e-context" (msg &optional policy))
(declare-function mu4e--prepare-draft "ext:mu4e-draft" (&optional parent))
(declare-function mu4e--prepare-draft-buffer "ext:mu4e-draft" (compose-type parent))
(declare-function mu4e--message-call "ext:mu4e-draft" (func &rest params))
(declare-function mu4e--decoded-message "ext:mu4e-draft" (msg &optional headers-only))
(declare-function mu4e--compose-cite "ext:mu4e-compose" (msg &optional region))
(declare-function message-goto-body "message" (&optional interactive))
(declare-function message-fetch-field "message" (header &optional first))
(declare-function message-replace-header "message" (header new-value &optional after force))
(declare-function message-send-and-exit "message" (&optional arg))
(declare-function mml-attach-file "mml" (file &optional type description disposition))
(declare-function mm-default-file-type "mm-encode" (file))
(defvar mml-attach-file-at-the-end)
(defvar mu4e-contexts)
(defvar mu4e-mu-binary)
(defvar mu4e-mu-home)
(defvar mu4e-compose-context-policy)
(defvar mu4e-compose-pre-hook)
(defvar mu4e-compose-parent-message)
(defvar mu4e-compose-type)
(defvar message-sent-hook)
(defvar message-reply-headers)

(defcustom drover-drafts-mail-hooks-left-out nil
  "Functions of `message-sent-hook' not run as drover sends a draft.
Those that would ask the user something, or show a buffer, as one
capturing the message sent in Org: nobody is there to answer."
  :type '(repeat function)
  :group 'drover)

(defcustom drover-drafts-mail-cite t
  "Non-nil when a reply cites the message it replies to, under the draft."
  :type 'boolean
  :group 'drover)

(defconst drover-drafts-mail--internals
  '(mu4e--prepare-draft mu4e--prepare-draft-buffer mu4e--message-call mu4e--decoded-message mu4e--compose-cite)
  "The internal functions of mu4e a draft is composed with.")

(defun drover-drafts-mail-send (draft callback)
  "Send DRAFT, an email, through mu4e, and call CALLBACK with how it went.
\(:link \"mu4e:msgid:ID\" :label LABEL) once sent, or (:failure WHY).  A
reply looks for the message it replies to first, with mu."
  (cond
   ((not (require 'mu4e nil t)) (funcall callback (list :failure (format "%s has no mu4e" drover-host))))
   ((seq-remove #'fboundp drover-drafts-mail--internals)
    (funcall callback (list :failure (format "this mu4e lacks %s, which composing a hidden message needs"
                                             (string-join (mapcar #'symbol-name (seq-remove #'fboundp drover-drafts-mail--internals))
                                                          ", ")))))
   ((plist-get (plist-get draft :to) :reply)
    (drover-drafts-mail--find
     (plist-get (plist-get draft :to) :reply)
     (lambda (parent)
       (if (stringp parent)
           (funcall callback (list :failure parent))
         (funcall callback (drover-drafts-mail--compose draft parent))))))
   (t (funcall callback (drover-drafts-mail--compose draft nil)))))

(defun drover-drafts-mail--find (id callback)
  "Find the message whose Message-ID is ID with mu, and call CALLBACK with it.
With the message as mu4e's plists tell one, or a string, why not."
  (require 'drover-command)
  (drover-command-run
   "mu find"
   (append (list mu4e-mu-binary "find")
           (and (bound-and-true-p mu4e-mu-home) (list (concat "--muhome=" (expand-file-name mu4e-mu-home))))
           (list (concat "msgid:" id) "--format=sexp" "--maxnum=1"))
   (lambda (result)
     (drover-with-reporting "mail draft"
       (let ((output (plist-get result :output)))
         (funcall callback
                  (cond
                   ((plist-get result :failure) (format "mu did not run: %s" (plist-get result :failure)))
                   ((or (null output) (string-blank-p output))
                    (format "no message of Message-ID %s is known to mu here" id))
                   (t (let ((message (ignore-errors (car (read-from-string output)))))
                        (if (and (plistp message) (plist-get message :path))
                            message
                          (format "mu told no message of Message-ID %s" id)))))))))))

(defun drover-drafts-mail--context (draft parent)
  "Return the mu4e context DRAFT goes from, or nil for the current one.
The context PARENT, the message replied to, came to; else the one of
the draft's From address."
  (when (bound-and-true-p mu4e-contexts)
    (if parent
        (mu4e-context-determine parent nil)
      (when-let* ((from (plist-get (plist-get draft :to) :from)))
        (seq-find (lambda (context)
                    (let ((address (alist-get 'user-mail-address (mu4e-context-vars context))))
                      (and (stringp address) (string-search (downcase address) (downcase from)))))
                  mu4e-contexts)))))

(defun drover-drafts-mail--add (header addresses)
  "Add ADDRESSES to HEADER of the message of this buffer."
  (when addresses
    (let ((old (message-fetch-field header)))
      (message-replace-header header (if (and old (not (string-blank-p old)))
                                         (concat old ", " addresses)
                                       addresses)
                              nil t))))

(defun drover-drafts-mail--buffer (draft parent)
  "Return a buffer composing DRAFT, a reply to PARENT when non-nil, unshown.
As `mu4e--draft' makes one, without showing it."
  (let* ((to (plist-get draft :to))
         (type (if parent 'reply 'new))
         (mu4e-compose-parent-message parent)
         (mu4e-compose-type type)
         (buffer nil))
    (run-hooks 'mu4e-compose-pre-hook)
    (mu4e--prepare-draft parent)
    (with-temp-buffer
      (setq buffer
            (if parent
                (progn
                  (insert (mu4e--decoded-message parent))
                  (setq message-reply-headers nil)
                  (with-current-buffer (mu4e--message-call #'message-reply nil t)
                    (message-goto-body)
                    (when drover-drafts-mail-cite
                      (insert (mu4e--compose-cite parent nil)))
                    (current-buffer)))
              (mu4e--message-call #'message-mail (plist-get to :to) (plist-get to :subject)
                                  (delq nil (list (and (plist-get to :cc) (cons "Cc" (plist-get to :cc)))
                                                  (and (plist-get to :bcc) (cons "Bcc" (plist-get to :bcc))))))))
      (with-current-buffer buffer
        (mu4e--prepare-draft-buffer type parent)))
    (with-current-buffer buffer
      (when parent
        (drover-drafts-mail--add "To" (plist-get to :to))
        (drover-drafts-mail--add "Cc" (plist-get to :cc))
        (drover-drafts-mail--add "Bcc" (plist-get to :bcc))
        (when (plist-get to :subject)
          (message-replace-header "Subject" (plist-get to :subject))))
      (when (plist-get to :from)
        (message-replace-header "From" (plist-get to :from)))
      (message-goto-body)
      (insert (plist-get draft :text) "\n")
      (when parent (insert "\n"))
      (drover-drafts-mail--attach (plist-get draft :files)))
    buffer))

(defun drover-drafts-mail--attach (files)
  "Attach FILES, as a draft carries them, at the end of this buffer's message.
As `mml-attach-file' attaches a file, its type told by its name, given
as an attachment, which goes once the message is sent."
  (when files
    (require 'mml)
    (goto-char (point-max))
    (unless (bolp) (insert "\n"))
    (let ((mml-attach-file-at-the-end nil))
      (dolist (file files)
        (mml-attach-file (plist-get file :path)
                         (or (mm-default-file-type (plist-get file :path)) "application/octet-stream")
                         nil "attachment")))))

(defun drover-drafts-mail--compose (draft parent)
  "Compose DRAFT, a reply to PARENT when non-nil, send it, and tell how it went.
From the context of `drover-drafts-mail--context', the user's own
restored after; without the functions of `message-sent-hook' left out."
  (let* ((before (mu4e-context-current))
         (context (drover-drafts-mail--context draft parent))
         (hook (default-value 'message-sent-hook))
         (buffer nil))
    (condition-case err
        (unwind-protect
            (progn
              (when context
                (mu4e-context-switch t (mu4e-context-name context)))
              (let ((mu4e-compose-context-policy nil))
                (setq buffer (drover-drafts-mail--buffer draft parent)))
              (with-current-buffer buffer
                (let ((id (message-fetch-field "Message-ID")))
                  (set-default 'message-sent-hook (seq-difference hook drover-drafts-mail-hooks-left-out))
                  (when (local-variable-p 'message-sent-hook)
                    (setq-local message-sent-hook (seq-difference message-sent-hook drover-drafts-mail-hooks-left-out)))
                  ;; message makes the Message-ID it generated anew as it sends: the one that went is read after.
                  (add-hook 'message-sent-hook (lambda () (setq id (message-fetch-field "Message-ID"))) nil t)
                  (message-send-and-exit)
                  (let ((id (string-trim (or id "") "[ \t<]+" "[ \t>]+")))
                    (list :link (and (not (string-empty-p id)) (concat "mu4e:msgid:" id))
                          :label (format "sent%s" (if context (format " from %s" (mu4e-context-name context)) "")))))))
          (set-default 'message-sent-hook hook)
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (set-buffer-modified-p nil))
            (kill-buffer buffer))
          (when (and context before (not (eq before (mu4e-context-current))))
            (mu4e-context-switch t (mu4e-context-name before))))
      (error (list :failure (drover-error-message err))))))

(provide 'drover-drafts-mail)
;;; drover-drafts-mail.el ends here
