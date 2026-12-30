;;; drover-drafts.el --- Drafts of messages agents write, the user edits and sends  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: tools, convenience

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

;; An agent never sends a message itself.  It writes a draft, a Slack
;; message or an email, through the tools drover-draft-create and
;; drover-draft-update of `drover-anvil', and drover keeps it for the
;; session's conversation, numbered #1, #2, ... in `drover-drafts-file'.
;; A draft may carry files of the session's host, posted with a Slack
;; message as its files or attached to an email; the user sees each
;; named, with its size, and may remove one.
;; The user reads it where the session shows, and edits it there at any
;; time: in place in an OpenCode buffer (see `drover-opencode'), in the
;; side list of the session's items and drafts, and in a buffer of its
;; own (`drover-drafts-edit', C-c ').
;;
;; The user's approval locks a draft against the agent's changes.  The
;; user sends it from Emacs at once (`drover-drafts-send-now', C-c
;; C-c), the session told how it went as a notice; or approves it alone
;; (`drover-drafts-approve', C-c C-a), or by a prompt of the session
;; such as send #3, wherever the user wrote it, and the agent sends it
;; with drover-draft-send, which refuses a draft not approved.  Either
;; way the text sent is the draft as it stands then, the user's edits
;; included, and its files hold what they held when attached, else it
;; does not go.  The user changes where a draft goes too
;; (`drover-drafts-edit-recipients', C-c C-t).
;;
;; A draft is sent by the host its kind goes from (`drover-drafts-hosts'):
;; a Slack message from the host whose Slack works, through that host's
;; Slack MCP (`drover-drafts-slack-command'), an email from the host of
;; the session, through mu4e (`drover-drafts-mail').  A draft of a
;; session of this host sent from another host goes there, its files
;; with it, through `drover-remote-drafts', which also lets another
;; host show, edit and send the drafts of this host's sessions.
;;
;; A plan of Terraform is a draft too (`drover-drafts-terraform'), made
;; by the tool drover-plan-create: numbered, shown, approved and gone as
;; a message is, applied rather than sent, by apply #3 rather than send
;; #3.  Nobody changes it, and it is applied once, however that ends.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'json)
(require 'drover-core)
(require 'drover-ui)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 51))
  (load "drover-core" nil t))

(declare-function drover-remote-drafts-list "drover-remote-drafts" (key))
(declare-function drover-remote-drafts-want "drover-remote-drafts" (key))
(declare-function drover-remote-drafts-act "drover-remote-drafts" (key number op arguments callback))
(declare-function drover-remote-drafts-deliver "drover-remote-drafts" (host draft callback))
(declare-function drover-remote-drafts-refusal "drover-remote-drafts" (key))
(declare-function drover-remote-drafts-host-refusal "drover-remote-drafts" (host))
(autoload 'drover-drafts-mail-send "drover-drafts-mail")
(autoload 'drover-drafts-terraform-apply "drover-drafts-terraform")
(autoload 'drover-drafts-terraform-forget "drover-drafts-terraform")
(autoload 'drover-drafts-terraform-resume "drover-drafts-terraform")
(autoload 'drover-drafts-terraform-expire "drover-drafts-terraform")
(autoload 'drover-drafts-terraform-view "drover-drafts-terraform")
(declare-function drover-command-run "drover-command" (name command callback &optional directory tail))

;;;; Options

(defcustom drover-drafts-hosts nil
  "The host each kind of draft is sent from, as (KIND . HOST).
KIND is `slack' or `email', HOST a host's name, as `drover-host' names
it.  A kind not named, or named with this host, is sent from this host.
A Slack message goes from the host whose Slack works: on a host
without it, name that host here."
  :type '(alist :key-type (choice (const slack) (const email)) :value-type string)
  :group 'drover)

(defcustom drover-drafts-senders
  '((slack . drover-drafts-slack-send) (email . drover-drafts-mail-send)
    (terraform . drover-drafts-terraform-apply))
  "The functions sending each kind of draft, as (KIND . FUNCTION).
FUNCTION is called with a draft, a plist, and a callback, which it
calls once, maybe later, with (:link LINK :label LABEL) once the
message went, LINK where it is, or (:failure MESSAGE), with :spent
non-nil when the draft can never go again.  Either may tell a :report,
the end of a log.  The draft's :files are the files to send with it,
each :path a file of this host."
  :type '(alist :key-type symbol :value-type function)
  :group 'drover)

(defcustom drover-drafts-slack-command nil
  "The command posting a Slack message, a list of strings, or nil.
Nil on a host without Slack.
Run with --channel CHANNEL, --thread-ts TS for a reply, --dm for a
direct message, --text-file FILE and --file PATH for each file to post
with the message, it prints a JSON object, with ok, error and
permalink, as `slack-mcp send' does: for example (\"uv\"
\"run\" \"--directory\" \"~/local/projects/slack-mcp\" \"slack-mcp\"
\"send\")."
  :type '(choice (const :tag "No Slack here" nil) (repeat string))
  :group 'drover)

(defcustom drover-drafts-shown-seconds 3600
  "Seconds a draft sent or discarded stays shown with the drafts still to send."
  :type 'number
  :group 'drover)

(defcustom drover-drafts-kept-days 30
  "Days a draft sent or discarded is kept, after which it goes."
  :type 'number
  :group 'drover)

(defcustom drover-drafts-status-icons
  '((draft . "\U000F03EB") (approved . "\U000F012C") (sending . "\U000F048A")
    (sent . "\U000F05E1") (failed . "\U000F0026") (discarded . "\U000F0156"))
  "The icons of the statuses of drafts, as (STATUS . ICON).
Nerd Font icons by default: nf-md-pencil, nf-md-check, nf-md-send,
nf-md-check_all, nf-md-alert and nf-md-close."
  :type '(alist :key-type symbol :value-type string)
  :group 'drover)

(defcustom drover-drafts-kind-icons
  '((slack . "\U000F04B1") (email . "\U000F01EE") (terraform . "\U000F1062"))
  "The icons of the kinds of drafts, as (KIND . ICON).
Nerd Font icons by default: nf-md-slack, nf-md-email and
nf-md-terraform."
  :type '(alist :key-type symbol :value-type string)
  :group 'drover)

(defcustom drover-drafts-file-icon "\U000F03E2"
  "The icon of a file a draft carries: nf-md-paperclip by default."
  :type 'string
  :group 'drover)

(defface drover-drafts-approved '((t :inherit success))
  "Face of a draft the user approved."
  :group 'drover)

(defface drover-drafts-draft '((t :inherit warning))
  "Face of a draft waiting for the user."
  :group 'drover)

(defface drover-drafts-sent '((t :inherit shadow))
  "Face of a draft sent or discarded."
  :group 'drover)

(defface drover-drafts-failed '((t :inherit error))
  "Face of a plan whose apply failed."
  :group 'drover)

(defconst drover-drafts-kinds '(slack email terraform)
  "The kinds of drafts.")

(defconst drover-drafts-message-kinds '(slack email)
  "The kinds of drafts that are messages, which another host may send.")

(defconst drover-drafts-statuses '(draft approved sending sent failed discarded)
  "The statuses of a draft.
Waiting, approved, being sent, sent, a plan whose apply failed, and
discarded.")

(defconst drover-drafts-text-limits '((slack . 10000) (email . 100000) (terraform . 200000))
  "Characters at most of the text of each kind of draft.")

(defconst drover-drafts-field-limit 2000
  "Characters at most of a field of where a draft goes.")

(defconst drover-drafts-files-count 16
  "Files at most a draft carries.")

(defconst drover-drafts-files-limits
  `((slack . ,(* 100 1024 1024)) (email . ,(* 25 1024 1024)))
  "Bytes at most of the files a draft of each kind carries, in all.
Slack takes a file of 100 MB, as slack-mcp's upload does; mail servers
refuse a message much past 25 MB.")

(defconst drover-drafts-files-travel-limit (* 8 1024 1024)
  "Bytes at most of the files of a draft sent from another host, in all.
They travel to that host in base64 in one request, as the files of a
prompt do (see `drover-remote-attachment-limit').")

(defconst drover-drafts--version 1
  "The version of the format of `drover-drafts-file'.")

(defconst drover-drafts-prompts-kept 64
  "Identifiers of prompts a list keeps at most, those that named its drafts last.
A prompt whose source tells its identifier, as OpenCode's service does,
counts once: told again, as a source catching up tells it, it is
known.")

(defvar drover-drafts-changed-hook nil
  "Abnormal hook run with a key of drafts and a number, once they changed.
The key is that of a list of drafts, as `drover-drafts--key' gives it;
the number names the draft that changed, or is nil when several did.")

(defvar drover-drafts-before-send-functions nil
  "Abnormal hook run with a key of drafts and a number, before a draft goes.
The key is that of a list of drafts, the number that of the draft.
Front ends holding edits of the draft not kept yet keep them now.")

;;;; The lists

;; A list is a plist: :key, the key of its conversation (see
;; `drover--conversation-key'); :title, its session's as last set;
;; :next, the number its next draft takes; :drafts, oldest first;
;; :prompts, the identifiers of the prompts that approved its drafts or
;; named them, newest first, so that none counts twice; :updated.  A
;; draft is a plist: :id, its number; :kind; :to, where it
;; goes, a plist of its kind (`drover-drafts--to-p'); :text; :files,
;; the files it carries, each a plist: :path, absolute on the host
;; keeping the draft, :name, :size, and :digest, the SHA-256 of what
;; was attached, which the file must still hold as it goes; :status;
;; :revision, counting its changes; :by, who changed it last, `agent'
;; or `user'; :seen, the revision its agent last read; :origin, the
;; digest of the text it was created with, which tells the call that
;; created it; :host, the host it is sent from, nil for this one;
;; :approved, when the user approved it; :approval, how, `user' or
;; `prompt'; :outcome, (:link LINK :label LABEL) once sent; :error, why
;; it did not go last; :created, :changed, when what it says, where it
;; goes or the files it carries changed last, or its approval was
;; withdrawn, which a prompt sent before does not approve; :updated,
;; :sent.  A plan has :plan, what applies it (see
;; `drover-drafts-terraform'), :report, the end of the log of its
;; apply, and :tell, non-nil when its session is to be told how it
;; went.
;;
;; The list of a session of another host is that host's to keep: this
;; host holds the one it told last, in memory, by the session's own key
;; (see `drover-remote-drafts').

(cl-defstruct (drover-drafts--table (:constructor drover-drafts--table-make)
                                    (:copier nil))
  "The lists of drafts of the sessions of this host."
  (stamp (drover-layout 'drover-drafts--table)
         :documentation "The layout it was made of, see `drover-layout'.")
  (lists (make-hash-table :test #'equal)
         :documentation "The lists, a plist each, by the key of their conversation.")
  (editing (make-hash-table :test #'equal)
           :documentation "Who edits a draft without having kept the edits, by (KEY . NUMBER).")
  (loaded nil :documentation "Non-nil once the file was read.")
  (unreadable nil :documentation "Non-nil when the file did not read, and is never written over."))

(drover-note-layout 'drover-drafts--table)

(defvar drover-drafts--table nil
  "The lists of drafts, a `drover-drafts--table', or nil before they are read.")

(defun drover-drafts--state ()
  "Return the table of lists, made anew when another version of drover made it."
  (unless (drover-layout-current-p drover-drafts--table 'drover-drafts--table)
    (when drover-drafts--table
      (drover-stale-layout "the lists of drafts"))
    (setq drover-drafts--table (drover-drafts--table-make)))
  drover-drafts--table)

(defun drover-drafts-file ()
  "Return the file keeping the lists of drafts, in `drover-state-directory'."
  (expand-file-name "drafts.eld" drover-state-directory))

(defun drover-drafts-plan-p (draft)
  "Return non-nil when DRAFT, a draft or a kind, is a plan, not a message."
  (eq (if (consp draft) (plist-get draft :kind) draft) 'terraform))

(defun drover-drafts-name (draft)
  "Return the name of DRAFT, such as Draft #3, or Plan #3 for a plan."
  (format "%s #%d" (if (drover-drafts-plan-p draft) "Plan" "Draft") (plist-get draft :id)))

(defun drover-drafts--name (draft)
  "Return the name of DRAFT within a sentence, such as draft #3."
  (downcase (drover-drafts-name draft)))

(defun drover-drafts-status-word (draft)
  "Return the status of DRAFT as the user reads it: a plan is applied, not sent."
  (pcase (plist-get draft :status)
    ((and 'sending (guard (drover-drafts-plan-p draft))) "being applied")
    ((and 'sent (guard (drover-drafts-plan-p draft))) "applied")
    (status (symbol-name status))))

(defun drover-drafts-plan-head (text)
  "Return the head of TEXT, a plan's: its lines before the first blank one.
What it changes, in short (see `drover-drafts-terraform')."
  (substring text 0 (string-match "\n[ \t]*\n" text)))

(defun drover-drafts--text-p (value &optional limit)
  "Return non-nil when VALUE is nil or a string of LIMIT characters at most."
  (or (null value) (and (stringp value) (<= (length value) (or limit drover-drafts-field-limit)))))

(defun drover-drafts--to-p (kind to)
  "Return non-nil when TO tells where a draft of KIND goes.
As the file keeps it."
  (and (plistp to)
       (pcase kind
         ('slack (and (stringp (plist-get to :channel))
                      (drover-drafts--text-p (plist-get to :channel))
                      (drover-drafts--text-p (plist-get to :thread) 64)
                      (drover-drafts--text-p (plist-get to :link))))
         ('email (and (seq-every-p (lambda (field) (drover-drafts--text-p (plist-get to field)))
                                   '(:to :cc :bcc :subject :reply :from))
                      (or (plist-get to :to) (plist-get to :reply))))
         ('terraform (cl-flet ((texts-p (value)
                                 (and (proper-list-p value) (length< value 201)
                                      (seq-every-p (lambda (each) (and (stringp each) (drover-drafts--text-p each))) value)))
                               (pairs-p (value)
                                 (and (proper-list-p value) (length< value 201)
                                      (seq-every-p (lambda (pair)
                                                     (and (consp pair) (stringp (car pair)) (stringp (cdr pair))
                                                          (drover-drafts--text-p (car pair)) (drover-drafts--text-p (cdr pair))))
                                                   value))))
                       (and (stringp (plist-get to :directory)) (drover-drafts--text-p (plist-get to :directory))
                            (stringp (plist-get to :program)) (drover-drafts--text-p (plist-get to :program))
                            (drover-drafts--text-p (plist-get to :host) 200)
                            (texts-p (plist-get to :arguments))
                            (pairs-p (plist-get to :environment))
                            (pairs-p (plist-get to :secrets))))))))

(defun drover-drafts--file-p (file)
  "Return non-nil when FILE is a file a draft carries, as the file keeps it."
  (and (plistp file)
       (stringp (plist-get file :path)) (drover-drafts--text-p (plist-get file :path) 4096)
       (stringp (plist-get file :name)) (drover-drafts--text-p (plist-get file :name) 255)
       (natnump (plist-get file :size))
       (drover-drafts--text-p (plist-get file :digest) 64)))

(defun drover-drafts--files-p (files)
  "Return non-nil when FILES are the files of a draft, as the file keeps them."
  (and (proper-list-p files)
       (not (length> files drover-drafts-files-count))
       (seq-every-p #'drover-drafts--file-p files)))

(defun drover-drafts--draft-p (draft)
  "Return non-nil when DRAFT is a draft, as the file keeps it."
  (and (plistp draft)
       (natnump (plist-get draft :id)) (> (plist-get draft :id) 0)
       (memq (plist-get draft :kind) drover-drafts-kinds)
       (drover-drafts--to-p (plist-get draft :kind) (plist-get draft :to))
       (stringp (plist-get draft :text))
       (drover-drafts--files-p (plist-get draft :files))
       (memq (plist-get draft :status) drover-drafts-statuses)
       (natnump (plist-get draft :revision))
       (memq (plist-get draft :by) '(agent user))
       (drover-drafts--text-p (plist-get draft :host) 200)
       (or (not (drover-drafts-plan-p draft))
           (let ((plan (plist-get draft :plan)))
             (and (plistp plan) (stringp (plist-get plan :run)) (stringp (plist-get plan :digest)))))
       (numberp (plist-get draft :created))
       (or (null (plist-get draft :changed)) (numberp (plist-get draft :changed)))))

(defun drover-drafts--changed-at (draft)
  "Return when what DRAFT says, where it goes or what it carries changed last.
Or its approval was withdrawn: a prompt sent before approves nothing of it."
  (or (plist-get draft :changed) (plist-get draft :created)))

(defun drover-drafts--list-in (entry)
  "Return the list ENTRY, as read from the file, its drafts checked, or nil.
A message left being sent as Emacs stopped is approved again, with an
error saying it may have gone.  A plan is still being applied, which
`drover-drafts-terraform-resume' follows."
  (when (and (plistp entry)
             (consp (plist-get entry :key)) (symbolp (car (plist-get entry :key)))
             (natnump (plist-get entry :next))
             (proper-list-p (plist-get entry :drafts))
             (numberp (plist-get entry :updated)))
    (plist-put (plist-put (copy-sequence entry) :drafts
                          (mapcar (lambda (draft)
                                    (if (and (eq (plist-get draft :status) 'sending)
                                             (not (drover-drafts-plan-p draft)))
                                        (plist-put (plist-put (copy-sequence draft) :status 'approved)
                                                   :error "Emacs stopped while it was being sent: look whether it went before sending it again")
                                      draft))
                                  (seq-filter #'drover-drafts--draft-p (plist-get entry :drafts))))
               :prompts (let ((prompts (plist-get entry :prompts)))
                          (and (proper-list-p prompts)
                               (seq-take (seq-filter (lambda (id) (and (stringp id) (drover-drafts--text-p id 200)))
                                                     prompts)
                                         drover-drafts-prompts-kept))))))

(defun drover-drafts-load ()
  "Read the lists of drafts, once, and return the table.
A file that does not read is told of, and never written over."
  (let ((table (drover-drafts--state)))
    (unless (drover-drafts--table-loaded table)
      (setf (drover-drafts--table-loaded table) t)
      (condition-case err
          (dolist (entry (drover-read-data (drover-drafts-file) drover-drafts--version :lists))
            (when-let* ((list (drover-drafts--list-in entry)))
              (puthash (plist-get list :key) list (drover-drafts--table-lists table))))
        (error (setf (drover-drafts--table-unreadable table) t)
               (drover-warn "The drafts were not read, and are not written over: %s"
                            (drover-error-message err))))
      (drover-drafts--sweep)
      (when (drover-drafts--open-plans)
        (run-at-time 1 nil #'drover-drafts-terraform-resume)))
    table))

(defun drover-drafts--open-plans ()
  "Return the plans not over, as (KEY . DRAFT), of the lists as loaded."
  (let ((plans nil))
    (maphash (lambda (key list)
               (dolist (draft (plist-get list :drafts))
                 (when (and (drover-drafts-plan-p draft) (drover-drafts-open-p draft))
                   (push (cons key draft) plans))))
             (drover-drafts--table-lists (drover-drafts--state)))
    plans))

(defun drover-drafts--save ()
  "Write the lists, or warn that they could not be.
Never over a file that did not read."
  (let ((table (drover-drafts--state)))
    (if (drover-drafts--table-unreadable table)
        (drover-warn "The file of drafts did not read: the drafts are not kept")
      (let ((lists nil))
        (maphash (lambda (_key list) (when (plist-get list :drafts) (push list lists)))
                 (drover-drafts--table-lists table))
        (condition-case err
            (drover-write-data (drover-drafts-file) "Drafts of messages of sessions" drover-drafts--version
                               :lists (sort lists :key (lambda (list) (plist-get list :updated)) :reverse t))
          (error (drover-warn "The drafts were not kept: %s" (drover-error-message err))))))))

(defun drover-drafts--sweep ()
  "Let go the drafts sent or discarded `drover-drafts-kept-days' ago.
Of a plan over for a day, its head alone is kept (see
`drover-drafts-plan-head')."
  (let ((before (- (float-time) (* 86400 drover-drafts-kept-days)))
        (yesterday (- (float-time) 86400))
        (changed nil))
    (maphash (lambda (key list)
               (let ((kept (mapcar
                            (lambda (draft)
                              (if (and (drover-drafts-plan-p draft) (not (drover-drafts-open-p draft))
                                       (< (plist-get draft :updated) yesterday))
                                  (plist-put (copy-sequence draft) :text
                                             (drover-drafts-plan-head (plist-get draft :text)))
                                draft))
                            (seq-remove (lambda (draft)
                                          (and (not (drover-drafts-open-p draft))
                                               (< (plist-get draft :updated) before)))
                                        (plist-get list :drafts)))))
                 (unless (equal kept (plist-get list :drafts))
                   (setq changed t)
                   (if kept
                       (puthash key (plist-put list :drafts kept) (drover-drafts--table-lists drover-drafts--table))
                     (remhash key (drover-drafts--table-lists drover-drafts--table))))))
             (drover-drafts--table-lists drover-drafts--table))
    (when changed
      (drover-drafts--save))))

(defun drover-drafts--conversation-deleted (key)
  "Let the drafts of the conversation KEY go, deleted for good."
  (when (and (drover-drafts--table-loaded (drover-drafts--state))
             (gethash key (drover-drafts--table-lists drover-drafts--table)))
    (dolist (draft (plist-get (gethash key (drover-drafts--table-lists drover-drafts--table)) :drafts))
      (when (and (drover-drafts-plan-p draft) (memq (plist-get draft :status) '(draft approved)))
        (drover-with-reporting "plan"
          (drover-drafts-terraform-forget draft))))
    (remhash key (drover-drafts--table-lists drover-drafts--table))
    (drover-drafts--save)
    (drover-run-hook-reporting 'drover-drafts-changed-hook key nil)))

(add-hook 'drover-conversation-deleted-functions #'drover-drafts--conversation-deleted)

(defun drover-drafts--key (session)
  "Return the key SESSION's drafts are kept by.
Its conversation's on this host; the session's own key, which names its
host, for a session of another host, which keeps them."
  (if (drover-session-host session)
      (drover-session-key session)
    (drover--conversation-key session)))

(defun drover-drafts--there-p (key)
  "Return non-nil when KEY is that of the drafts of another host's session."
  (consp (cdr-safe key)))

(defun drover-drafts--list (key)
  "Return the list of drafts of KEY, or nil.
That of a session of another host is the one its host told last."
  (if (drover-drafts--there-p key)
      (and (featurep 'drover-remote-drafts) (drover-remote-drafts-list key))
    (gethash key (drover-drafts--table-lists (drover-drafts-load)))))

(defun drover-drafts-list-of (session)
  "Return the list of drafts of SESSION, a plist, or nil when it has none."
  (and session (drover-drafts--list (drover-drafts--key session))))

(defun drover-drafts-get (key number)
  "Return the draft NUMBER of the list of KEY, or nil."
  (seq-find (lambda (draft) (eql (plist-get draft :id) number))
            (plist-get (drover-drafts--list key) :drafts)))

(defun drover-drafts-open-p (draft)
  "Return non-nil when DRAFT is still to send: neither gone nor discarded."
  (memq (plist-get draft :status) '(draft approved sending)))

(defun drover-drafts-shown (list)
  "Return the drafts of LIST to show: those to send, and those that went lately.
See `drover-drafts-shown-seconds'."
  (let ((after (- (float-time) drover-drafts-shown-seconds)))
    (seq-filter (lambda (draft)
                  (or (drover-drafts-open-p draft)
                      (> (or (plist-get draft :updated) 0) after)))
                (plist-get list :drafts))))

(defun drover-drafts--session (key)
  "Return a session of this host whose drafts are kept by KEY, or nil.
The live one first, as a notice needs one."
  (unless (drover-drafts--there-p key)
    (or (seq-find (lambda (session) (equal (drover--conversation-key session) key))
                  (drover-sessions))
        (drover-index-session key))))

(defun drover-drafts--changed (key &optional number)
  "Keep the lists, and tell that the list of KEY changed, of the draft NUMBER."
  (drover-drafts--save)
  (drover-run-hook-reporting 'drover-drafts-changed-hook key number))

(defun drover-drafts--put (key number &rest properties)
  "Set PROPERTIES of the draft NUMBER of the list of KEY, and return it.
The draft is noted updated; the list is not kept here."
  (let* ((list (gethash key (drover-drafts--table-lists (drover-drafts-load))))
         (draft (or (seq-find (lambda (draft) (eql (plist-get draft :id) number)) (plist-get list :drafts))
                    (error "No draft #%s" number)))
         (now (float-time)))
    (while properties
      (setq draft (plist-put draft (pop properties) (pop properties))))
    (setq draft (plist-put draft :updated now))
    (plist-put list :drafts (mapcar (lambda (each) (if (eql (plist-get each :id) number) draft each))
                                    (plist-get list :drafts)))
    (plist-put list :updated now)
    draft))

;;;; Where a draft goes

(defconst drover-drafts--slack-link-regexp
  "\\`https://[a-z0-9.-]+\\.slack\\.com/\\(?:archives/\\([A-Z0-9]+\\)\\(?:/p\\([0-9]\\{10\\}\\)\\([0-9]\\{6\\}\\)\\)?\\|team/\\([UW][A-Z0-9]+\\)\\)\\(?:[/?#].*\\)?\\'"
  "What a link to a Slack message, channel or person looks like.")

(defun drover-drafts-slack-link (link)
  "Return where the Slack LINK says to post, as (:channel C :thread TS), or nil.
A message's permalink is a reply in its thread, the thread_ts of the
link when it has one, else under the message itself; a channel's or a
direct message's link is a new message there, a person's a direct
message to them."
  (when (and (stringp link) (string-match drover-drafts--slack-link-regexp link))
    (let ((channel (match-string 1 link))
          (seconds (match-string 2 link))
          (micro (match-string 3 link))
          (person (match-string 4 link)))
      (if person
          (list :channel person)
        (list :channel channel
              :thread (and seconds
                           (if (string-match "[?&]thread_ts=\\([0-9]+\\.[0-9]+\\)" link)
                               (match-string 1 link)
                             (concat seconds "." micro))))))))

(defun drover-drafts--dm-p (channel)
  "Return non-nil when CHANNEL, as a draft names it, is a direct message.
CHANNEL is where a Slack draft goes: a conversation of one or more
people, D…, or people named by their identifiers, U… or W…, several
joined by commas."
  (and (stringp channel)
       (or (string-match-p "\\`D[A-Z0-9]+\\'" channel)
           (string-match-p "\\`[UW][A-Z0-9]+\\(?:,[UW][A-Z0-9]+\\)*\\'" channel))))

(defun drover-drafts-to-text (draft)
  "Return where DRAFT goes, as a line for the user."
  (let ((to (plist-get draft :to)))
    (pcase (plist-get draft :kind)
      ('slack (concat (or (plist-get to :link) (plist-get to :channel))
                      (and (plist-get to :thread) (not (plist-get to :link)) " (thread)")))
      ('email (string-join
               (delq nil (list (and (plist-get to :reply) "reply to all")
                               (and (plist-get to :to) (concat "to " (plist-get to :to)))
                               (and (plist-get to :cc) (concat "cc " (plist-get to :cc)))
                               (and (plist-get to :bcc) (concat "bcc " (plist-get to :bcc)))
                               (and (plist-get to :subject) (format "“%s”" (plist-get to :subject)))))
               ", "))
      ('terraform (string-join
                   (append (list (if (plist-get to :host)
                                     (concat (plist-get to :host) ":" (plist-get to :directory))
                                   (abbreviate-file-name (plist-get to :directory))))
                           (plist-get to :arguments))
                   " ")))))

(defun drover-drafts-kind-label (kind)
  "Return the name of KIND of draft, for the user."
  (pcase kind ('slack "Slack") ('email "email") ('terraform "Terraform") (_ (format "%s" kind))))

(defun drover-drafts-check-to (kind given)
  "Return where a draft of KIND goes, as GIVEN tells, or signal why not.
The value is a plist.  GIVEN has, for Slack, :link, a link to the
message to reply to or to the channel, direct message or person, or
:channel with :thread; for
an email, :to, :cc, :bcc, :subject, :reply, the Message-ID of the
message to reply to all, and :from."
  (cl-flet ((field (name &optional limit)
              (let ((value (plist-get given name)))
                (cond ((null value) nil)
                      ((not (stringp value)) (error "%s must be text" (substring (symbol-name name) 1)))
                      ((string-blank-p value) nil)
                      ((length> value (or limit drover-drafts-field-limit))
                       (error "%s is too long" (substring (symbol-name name) 1)))
                      (t (string-trim value))))))
    (pcase kind
      ('slack
       (let* ((link (field :link))
              (from-link (and link (or (drover-drafts-slack-link link)
                                       (error "The link is no link to a Slack message, channel or person: %s"
                                              (drover-bound-line link 200)))))
              (channel (or (field :channel 200) (plist-get from-link :channel)))
              (thread (or (field :thread 64) (plist-get from-link :thread))))
         (unless channel
           (error "Name where it goes: link, or channel"))
         (when (and thread (not (string-match-p "\\`[0-9]+\\.[0-9]+\\'" thread)))
           (error "The thread_ts must be a Slack ts, such as 1795137473.306199"))
         (list :channel channel :thread thread :link link :dm (and (drover-drafts--dm-p channel) t))))
      ('email
       (let ((to (list :to (field :to) :cc (field :cc) :bcc (field :bcc) :subject (field :subject 1000)
                       :reply (let ((reply (field :reply 1000)))
                                (and reply (string-trim reply "[ \t\n<]+" "[ \t\n>]+")))
                       :from (field :from 200))))
         (unless (or (plist-get to :to) (plist-get to :reply))
           (error "Name where it goes: to, or reply_to, the Message-ID of the message to reply to"))
         (unless (or (plist-get to :subject) (plist-get to :reply))
           (error "A new email needs a subject"))
         to))
      (_ (error "The kind must be slack or email")))))

(defun drover-drafts-check-text (kind text)
  "Return TEXT, the text of a draft of KIND, or signal why it cannot be one."
  (unless (and (stringp text) (not (string-blank-p text)))
    (error "A draft needs a text"))
  (let ((limit (alist-get kind drover-drafts-text-limits 10000)))
    (when (length> text limit)
      (error "The text holds %d characters, %d at most" (length text) limit)))
  (substring-no-properties (string-trim-right text)))

(defun drover-drafts--sending-host (kind)
  "Return the host drafts of KIND are sent from, nil for this host."
  (let ((host (alist-get kind drover-drafts-hosts)))
    (and (stringp host) (not (string-blank-p host)) (not (drover-host-local-p host))
         (downcase host))))

;;;; The files a draft carries

(defun drover-drafts--digest (path)
  "Return the SHA-256 of the file PATH, as its bytes are now."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path)
    (secure-hash 'sha256 (current-buffer))))

(defun drover-drafts-size-text (bytes)
  "Return BYTES as a size the user reads, such as 1.2 KiB."
  (file-size-human-readable bytes 'iec " "))

(defun drover-drafts-check-files (kind paths &optional directory host)
  "Return the files PATHS name, for a draft of KIND, or signal why not.
PATHS is a list of file names of this host, absolute, of ~, or relative
to DIRECTORY, the session's; MSYS's /c/... reads as c:/... on Windows.
Each must be a regular file this host reads; one named twice counts
once.  The files must hold `drover-drafts-files-limits' bytes at most in
all, and `drover-drafts-files-travel-limit' when HOST, the host the
draft goes from, is another.  The value is a list of plists, as the
draft keeps them, of the bytes the files hold now."
  (unless (and (proper-list-p paths) (seq-every-p #'stringp paths))
    (error "Files must be the paths of files, as a list of text"))
  (let* ((paths (seq-uniq (mapcar (lambda (path)
                                    (when (or (string-blank-p path) (length> path 4096))
                                      (error "A file must be named by its path"))
                                    (expand-file-name (drover--native-file-name (string-trim path))
                                                      (or directory default-directory)))
                                  paths)))
         (limit (if host
                    (min drover-drafts-files-travel-limit (alist-get kind drover-drafts-files-limits))
                  (alist-get kind drover-drafts-files-limits)))
         (files (mapcar (lambda (path)
                          (cond ((not (file-exists-p path)) (error "No such file: %s" path))
                                ((file-directory-p path) (error "%s is a directory: name its files" path))
                                ((not (file-regular-p path)) (error "%s is no regular file" path))
                                ((not (file-readable-p path)) (error "%s cannot be read" path)))
                          (list :path path :name (file-name-nondirectory path)
                                :size (file-attribute-size (file-attributes path))))
                        paths))
         (size (apply #'+ (mapcar (lambda (file) (plist-get file :size)) files))))
    (when (length> files drover-drafts-files-count)
      (error "A draft carries %d files at most" drover-drafts-files-count))
    (when (> size limit)
      (error "The files hold %s, %s at most%s" (drover-drafts-size-text size)
             (drover-drafts-size-text limit)
             (if host (format ", as the draft goes from %s, where they travel" host)
               (format " for %s" (if (eq kind 'email) "an email" "a Slack message")))))
    (mapcar (lambda (file) (plist-put file :digest (drover-drafts--digest (plist-get file :path))))
            files)))

(defun drover-drafts-file-label (file)
  "Return FILE, one a draft carries, as the user reads it: its name and size."
  (format "%s (%s)" (plist-get file :name) (drover-drafts-size-text (plist-get file :size))))

(defun drover-drafts-file-lines (draft)
  "Return the lines naming the files DRAFT carries, or nil when it carries none.
Each line holds the file's icon, name and size, and the folder it is in,
and carries the property `drover-drafts-file', its path, which tells the
file at point (see `drover-drafts-file-at-point')."
  (mapcar (lambda (file)
            (propertize (concat drover-drafts-file-icon " " (drover-drafts-file-label file)
                                " in " (abbreviate-file-name (file-name-directory (plist-get file :path))))
                        'drover-drafts-file (plist-get file :path)))
          (plist-get draft :files)))

(defun drover-drafts-file-at-point ()
  "Return the path of the file of a draft on the line at point, or nil."
  (let ((start (line-beginning-position)))
    (or (get-text-property (point) 'drover-drafts-file)
        (when-let* ((found (text-property-not-all start (line-end-position) 'drover-drafts-file nil)))
          (get-text-property found 'drover-drafts-file)))))

(defun drover-drafts--files-changed (draft)
  "Return why the files DRAFT carries cannot go as attached, or nil.
A file gone, or holding other bytes than those attached: the user
approved what was attached.  Files with no digest, which another host
sent to go from here, are taken as they are."
  (seq-some (lambda (file)
              (let ((path (plist-get file :path)))
                (cond ((not (plist-get file :digest)) nil)
                      ((not (file-readable-p path))
                       (format "%s is gone, or cannot be read" path))
                      ((not (equal (drover-drafts--digest path) (plist-get file :digest)))
                       (format "%s changed since it was attached: remove it from the draft, or have its agent attach it again" path)))))
            (plist-get draft :files)))

;;;; Changing drafts

(defun drover-drafts--editors (key number)
  "Return who edits the draft NUMBER of KEY without having kept the edits."
  (let* ((table (drover-drafts--table-editing (drover-drafts--state)))
         (cell (cons key number))
         (live (seq-filter (lambda (entry)
                             (let ((token (car entry)))
                               (cond ((bufferp token) (buffer-live-p token))
                                     ((bufferp (car-safe token)) (buffer-live-p (car token)))
                                     ;; Another host's, which tells as it stops; a while at most.
                                     (t (< (- (float-time) (cdr entry)) 1800)))))
                           (gethash cell table))))
    (if live (puthash cell live table) (remhash cell table))
    live))

(defun drover-drafts-editing (key number token on)
  "Note that TOKEN edits the draft NUMBER of KEY, the edits not kept, when ON.
TOKEN names who: a buffer, a cons whose car is a buffer, or a string
naming another host's view.  While anyone does, the agent's changes are
refused.  With ON nil, TOKEN no longer does."
  (let* ((table (drover-drafts--table-editing (drover-drafts--state)))
         (cell (cons key number))
         (others (seq-remove (lambda (entry) (equal (car entry) token)) (gethash cell table))))
    (if (or on others)
        (puthash cell (if on (cons (cons token (float-time)) others) others) table)
      (remhash cell table))))

(defun drover-drafts-create (session kind to text &optional files plan origin)
  "Make a draft of KIND going TO, of TEXT, for SESSION, and return it.
SESSION is the agent's.  TO is as `drover-drafts-check-to' returns it, TEXT as
`drover-drafts-check-text' does, FILES, the files it carries, as
`drover-drafts-check-files' does.  PLAN is what applies a plan, and
ORIGIN what tells the call that made it, by default of TEXT (see
`drover-drafts-origin')."
  (let* ((key (drover-drafts--key session))
         (table (drover-drafts--table-lists (drover-drafts-load)))
         (list (or (gethash key table) (list :key key :next 1 :drafts nil :updated 0)))
         (number (plist-get list :next))
         (now (float-time))
         (draft (list :id number :kind kind :to to :text text :files files :status 'draft
                      :revision 1 :by 'agent :seen 1 :origin (or origin (drover-drafts-origin text))
                      :host (and (memq kind drover-drafts-message-kinds) (drover-drafts--sending-host kind))
                      :created now :changed now :updated now)))
    (when plan
      (setq draft (plist-put draft :plan plan)))
    (setq list (plist-put list :next (1+ number)))
    (setq list (plist-put list :title (drover-bound-line (format "%s" (drover-session-display-title session)) 200)))
    (setq list (plist-put list :drafts (append (plist-get list :drafts) (list draft))))
    (setq list (plist-put list :updated now))
    (puthash key list table)
    (drover-drafts--changed key number)
    draft))

(defun drover-drafts-origin (text)
  "Return the digest of TEXT, which a draft created of it keeps as :origin."
  (secure-hash 'sha1 (encode-coding-string (string-trim-right text) 'utf-8)))

(defun drover-drafts--refusal (draft &optional sending)
  "Return why the agent cannot change DRAFT, or send it when SENDING, else nil."
  (let ((number (plist-get draft :id))
        (name (drover-drafts-name draft)))
    (pcase (plist-get draft :status)
      ('sent (format "%s was %s%s" name (drover-drafts-status-word draft)
                     (if-let* ((link (plist-get (plist-get draft :outcome) :link))) (concat ": " link) "")))
      ('failed (format "The apply of %s failed, and a plan is applied once: make another with drover-plan-create" (drover-drafts--name draft)))
      ('discarded (format "%s was discarded" name))
      ('sending (format "%s is %s" name (if (drover-drafts-plan-p draft) "being applied" "being sent")))
      ('approved (unless sending
                   (format "The user approved draft #%d, which locks it: it goes as it stands.  Ask the user to withdraw the approval (C-c C-a on it) to change it, or write another draft" number))))))

(defun drover-drafts--changeable (key number)
  "Return the draft NUMBER of KEY, a message, or signal why it cannot change."
  (let ((draft (or (drover-drafts-get key number) (error "No draft #%s" number))))
    (when (drover-drafts-plan-p draft)
      (error "Plan #%d is applied as Terraform made it: make another with drover-plan-create and discard this one" number))
    draft))

(define-error 'drover-drafts-changed-by-user "The user changed the draft since its agent read it")

(defun drover-drafts-revise (key number to text &optional files)
  "Have the agent change the draft NUMBER of KEY: where it goes, TO, its TEXT.
Either may be nil, kept as it is.  FILES, as `drover-drafts-check-files'
returns them, replace those it carries; nil keeps them, `none' removes
them.  Signal why not: a draft approved,
sent or discarded is locked; one the user edits now, or edited since
the agent last read it, is not the agent's to change: the latter
signals `drover-drafts-changed-by-user' with its number, text and
files, which the agent reads as it is refused.  Return the draft."
  (let ((draft (drover-drafts--changeable key number)))
    (when-let* ((why (drover-drafts--refusal draft)))
      (error "%s" why))
    (when (drover-drafts--editors key number)
      (error "The user is editing draft #%d now: read it again with drover-draft-get in a while, or ask the user" number))
    (when (< (plist-get draft :seen) (plist-get draft :revision))
      (drover-drafts--put key number :seen (plist-get draft :revision))
      (drover-drafts--save)
      (signal 'drover-drafts-changed-by-user (list number (plist-get draft :text) (plist-get draft :files))))
    (let ((revision (1+ (plist-get draft :revision))))
      (prog1 (drover-drafts--put key number
                                 :to (or to (plist-get draft :to)) :text (or text (plist-get draft :text))
                                 :files (cond ((eq files 'none) nil) (files) (t (plist-get draft :files)))
                                 :revision revision :seen revision :by 'agent :error nil :changed (float-time))
        (drover-drafts--changed key number)))))

(defun drover-drafts-seen (key numbers)
  "Note that the agent read the drafts NUMBERS of KEY as they are now."
  (dolist (number numbers)
    (when-let* ((draft (drover-drafts-get key number))
                ((< (plist-get draft :seen) (plist-get draft :revision))))
      (drover-drafts--put key number :seen (plist-get draft :revision))))
  (drover-drafts--save))

(defun drover-drafts--tell (key format-string &rest arguments)
  "Tell the session of KEY the notice FORMAT-STRING makes of ARGUMENTS."
  (when-let* ((session (drover-drafts--session key)))
    (drover-with-reporting "draft notice"
      (drover-notice session (apply #'format format-string arguments)))))

(defun drover-drafts-edit-text (key number text)
  "Keep TEXT as the text of the draft NUMBER of KEY, the user's.
The user edits a draft until it went; one approved stays approved.
The agent is told once that the user changed what it wrote."
  (let ((draft (drover-drafts--changeable key number)))
    (unless (memq (plist-get draft :status) '(draft approved))
      (error "Draft #%d was %s: it is not changed" number (plist-get draft :status)))
    (setq text (substring-no-properties (string-trim-right text)))
    (unless (equal text (plist-get draft :text))
      (when (string-blank-p text)
        (error "A draft needs a text: discard it instead"))
      (drover-drafts-check-text (plist-get draft :kind) text)
      (let ((first (eq (plist-get draft :by) 'agent)))
        (drover-drafts--put key number :text text :revision (1+ (plist-get draft :revision)) :by 'user
                            :changed (float-time))
        (drover-drafts--changed key number)
        (when first
          (drover-drafts--tell key "The user edited draft #%d. Read it with drover-draft-get before you change or send it." number))))
    (drover-drafts-get key number)))

(defun drover-drafts-remove-file (key number path)
  "Have the draft NUMBER of KEY carry no longer the file PATH, the user's change.
The user changes a draft until it went; one approved stays approved,
the file left out.  The agent is told."
  (let ((draft (drover-drafts--changeable key number)))
    (unless (memq (plist-get draft :status) '(draft approved))
      (error "Draft #%d was %s: it is not changed" number (plist-get draft :status)))
    (let ((file (or (seq-find (lambda (file) (equal (plist-get file :path) path)) (plist-get draft :files))
                    (error "Draft #%d carries no file %s" number path))))
      (drover-drafts--put key number :files (remove file (plist-get draft :files))
                          :revision (1+ (plist-get draft :revision)) :by 'user :changed (float-time))
      (drover-drafts--changed key number)
      (drover-drafts--tell key "The user removed the file %s from draft #%d. Read it with drover-draft-get before you change or send it."
                           path number))
    (drover-drafts-get key number)))

(defun drover-drafts-edit-to (key number given)
  "Have the draft NUMBER of KEY go where GIVEN says, the user's change.
GIVEN is as `drover-drafts-check-to' reads it: for a Slack message, its
:link, or its :channel and :thread; for an email, its :to, :cc, :bcc
and :subject, the message it replies to and the address it goes from
staying.  The user changes a draft until it went; one approved stays
approved.  The agent is told."
  (let ((draft (drover-drafts--changeable key number)))
    (unless (memq (plist-get draft :status) '(draft approved))
      (error "Draft #%d was %s: it is not changed" number (plist-get draft :status)))
    (let* ((kind (plist-get draft :kind))
           (old (plist-get draft :to))
           (to (drover-drafts-check-to
                kind (pcase kind
                       ('email (list :to (plist-get given :to) :cc (plist-get given :cc)
                                     :bcc (plist-get given :bcc) :subject (plist-get given :subject)
                                     :reply (plist-get old :reply) :from (plist-get old :from)))
                       (_ (list :link (plist-get given :link) :channel (plist-get given :channel)
                                :thread (plist-get given :thread)))))))
      (unless (equal to old)
        (drover-drafts--put key number :to to :revision (1+ (plist-get draft :revision)) :by 'user
                            :changed (float-time))
        (drover-drafts--changed key number)
        (drover-drafts--tell key "The user changed where draft #%d goes: %s. Read it with drover-draft-get before you change or send it."
                             number (drover-drafts-to-text (drover-drafts-get key number))))
      (drover-drafts-get key number))))

(defun drover-drafts-approve (key number on &optional how)
  "Approve the draft NUMBER of KEY when ON, else withdraw the approval.
HOW tells how the user approved it: `user', in Emacs, by default, or
`prompt', by a prompt of the session.  The agent is told of an approval
given or withdrawn in Emacs."
  (let ((draft (or (drover-drafts-get key number) (error "No draft #%s" number))))
    (unless (memq (plist-get draft :status) '(draft approved))
      (error "%s was %s" (drover-drafts-name draft) (drover-drafts-status-word draft)))
    (unless (eq (eq (plist-get draft :status) 'approved) (and on t))
      (apply #'drover-drafts--put key number :status (if on 'approved 'draft)
             :approved (and on (float-time)) :approval (and on (or how 'user))
             ;; Withdrawn: a prompt sent before approves it no more.
             (and (not on) (list :changed (float-time))))
      (drover-drafts--changed key number)
      (unless (eq how 'prompt)
        (if on
            (drover-drafts--tell key "The user approved %s. %s it with drover-draft-send when your work calls for it."
                                 (drover-drafts--name draft) (if (drover-drafts-plan-p draft) "Apply" "Send"))
          (drover-drafts--tell key "The user withdrew the approval of %s." (drover-drafts--name draft)))))
    (drover-drafts-get key number)))

(defun drover-drafts-discard (key number by &optional why)
  "Discard the draft NUMBER of KEY, BY the `agent', the `user' or `drover'.
The agent is told when the user discards it, or drover, saying WHY.
What a plan is applied from is deleted."
  (let ((draft (or (drover-drafts-get key number) (error "No draft #%s" number))))
    (unless (memq (plist-get draft :status) '(draft approved))
      (error "%s was %s" (drover-drafts-name draft) (drover-drafts-status-word draft)))
    (drover-drafts--put key number :status 'discarded :error why)
    (drover-drafts--changed key number)
    (when (drover-drafts-plan-p draft)
      (drover-drafts-terraform-forget draft))
    (pcase by
      ('user (drover-drafts--tell key "The user discarded %s." (drover-drafts--name draft)))
      ('drover (drover-drafts--tell key "Drover discarded %s: %s." (drover-drafts--name draft) why)))
    (drover-drafts-get key number)))

;;;; Approval by a prompt

;; The user approves drafts by a prompt to the session whose first line
;; begins so: send #3, post #3 and #4, send, send it, go ahead.  A
;; prompt naming no draft approves the one draft waiting, and nothing
;; when several wait.  A prompt counts wherever the user wrote it:
;; drover hears of each through `drover-user-prompt-functions' (see
;; `drover-note-user-prompt'), from drover's prompt and the front ends'
;; buffers, the prompt or the mirror of another host or of the phone,
;; and OpenCode's other clients, which its service tells of.  Those
;; typed in Claude Code's terminal reach drover through its hook
;; (etc/drover-notice-hook.mjs), which writes them down, and drover
;; reads them before acting on a draft, as it reads those a backend
;; tells it missed (`drover-drafts-catch-up').
;;
;; Each prompt counts once: by its identifier, where its source tells
;; one; else as drover notes it (`drover-drafts--known'), which leaves
;; out too what drover itself submitted for an agent or a schedule.
;; And it counts for the drafts as the user saw them: one changed after
;; the prompt was sent, or created after, is not what the user approved.
;; A prompt approving drafts may say more on its first line, as in
;; send #3, and tell me once it went, unless what it says asks for a
;; change of the draft or sets a condition, as in send #3, but shorter:
;; that approves nothing, which the user is told.
;;
;; A plan is approved by apply, as in apply #3 or apply it, and by no
;; other word: go ahead answers many a question, and send names a
;; message.  Nor does apply approve a message.

(defconst drover-drafts--approval-regexp
  (concat "\\`[ \t]*\\(?:\\(\\(?:\\(?:send\\|post\\)\\(?:[ \t]+\\(?:it\\|them\\|both\\)\\)?"
          "\\|apply\\(?:[ \t]+\\(?:it\\|them\\|both\\|\\(?:the[ \t]+\\)?plans?\\)\\)?\\)\\(?:[ \t]+now\\)?"
          "\\(?:[ \t]+\\(#[0-9]+\\(?:[ \t]*\\(?:,\\|&\\|and\\)?[ \t]*#[0-9]+\\)*\\)\\(?:[ \t]+now\\)?\\)?\\)"
          "\\|go[ \t]+ahead\\)")
  "What begins the first line of a prompt approving drafts, ignoring case.
Group 1 is a send, or the apply of a plan, group 2 the numbers of the
drafts it names.")

(defconst drover-drafts--approval-more-regexp
  "\\`[ \t]*\\(?:[,;:.!]+\\|-+\\|—\\|\\(?:and\\|then\\)[ \t]\\)"
  "What parts a send from what the first line of its prompt says after it.")

(defcustom drover-drafts-approval-blocked-words
  '("but" "except" "unless" "instead" "however" "only" "if" "first" "before" "wait" "hold"
    "not" "no" "never" "without" "don't" "dont" "change" "edit" "fix" "correct" "rewrite"
    "reword" "rephrase" "shorten" "shorter" "longer" "add" "remove" "drop" "replace" "update"
    "include" "attach" "cc" "bcc")
  "Words that keep a send followed by more from approving drafts.
Said after send #3 on the first line of a prompt, as in send #3, but
shorter, one asks for a change of the draft or sets a condition on
sending it, which the agent cannot do to a draft approved: the user
approves it again once it is as wanted.  Matched as whole words,
ignoring case."
  :type '(repeat string)
  :group 'drover)

(defun drover-drafts--approval (text)
  "Return how the first line of TEXT, a prompt, reads as an approval, or nil.
Nil when it begins with none; else (VERDICT VERB . NAMED): VERDICT is
`approves' or `nearly', VERB `send', `apply' or `go', NAMED the
numbers of the drafts it names, or `one' for none, which approves the
one draft waiting.  A send, an apply, or go
ahead, alone on the line approves.  A send followed by more, after a
comma, a stop, a dash, and or then, approves too, as in send #3, and
tell me once it went, unless the rest holds one of
`drover-drafts-approval-blocked-words'; so does nothing else saying
more, such as send #3 to Ann."
  (when (stringp text)
    (let ((line (car (split-string text "\n")))
          (case-fold-search t))
      (when (string-match drover-drafts--approval-regexp line)
        (let* ((send (match-beginning 1))
               (numbers (match-string 2 line))
               (rest (substring line (match-end 0)))
               (named (if numbers (drover-drafts--numbers numbers) 'one)))
          (cons (cond ((string-match-p "\\`[ \t]*[.!]?[ \t]*\\'" rest) 'approves)
                      ((and send (string-match drover-drafts--approval-more-regexp rest)
                            (not (drover-drafts--blocked-p (substring rest (match-end 0)))))
                       'approves)
                      (t 'nearly))
                (cons (cond ((not send) 'go)
                            ((eq (upcase (aref line send)) ?A) 'apply)
                            (t 'send))
                      named)))))))

(defun drover-drafts--blocked-p (rest)
  "Return non-nil when REST holds a word of `drover-drafts-approval-blocked-words'."
  (let ((case-fold-search t))
    (string-match-p (concat "\\(?:\\`\\|[^[:alnum:]']\\)"
                            (regexp-opt drover-drafts-approval-blocked-words t)
                            "\\(?:\\'\\|[^[:alnum:]']\\)")
                    rest)))

(defun drover-drafts--numbers (words)
  "Return the numbers WORDS name, such as #3, #5 & #6."
  (mapcar (lambda (match) (string-to-number (substring match 1)))
          (seq-filter (lambda (word) (string-prefix-p "#" word))
                      (split-string words "[ \t,&]+\\|and" t))))

(defun drover-drafts-prompt-approves (text)
  "Return what TEXT, a prompt, approves: a list of draft numbers, `one', or nil.
`one' for a prompt naming no draft, which approves the one waiting.
See `drover-drafts--approval'."
  (let ((approval (drover-drafts--approval text)))
    (and (eq (car approval) 'approves) (cddr approval))))

(defun drover-drafts-prompt-nearly (text)
  "Return the drafts TEXT, a prompt, names to send without approving them, or nil.
Its first line begins with a send naming them, such as send #3, then
asks for more than sending them, as in send #3, but shorter, or send #3
to Ann: such a line approves nothing."
  (let ((approval (drover-drafts--approval text)))
    (and (eq (car approval) 'nearly) (listp (cddr approval)) (cddr approval))))

(defun drover-drafts--verb-names-p (verb draft)
  "Return non-nil when VERB, of an approval, approves drafts as DRAFT is.
See `drover-drafts--approval'."
  (if (drover-drafts-plan-p draft) (eq verb 'apply) (not (eq verb 'apply))))

(defconst drover-drafts-known-keep 300
  "Seconds drover remembers a prompt it noted without an identifier.")

(defvar drover-drafts--known nil
  "The prompts naming drafts drover noted lately, as (KEY LINE TIME), newest first.
Those drover submitted for an agent or a schedule, which approve
nothing, and those of the user's taken already: told again, as Claude
Code's hook writes down what drover typed in its terminal, they count
no more.  LINE is a prompt's first line.")

(defun drover-drafts--note-known (key line time)
  "Note LINE, the first line of a prompt to the conversation KEY at TIME."
  (let ((now (float-time)))
    (setq drover-drafts--known
          (cons (list key line time)
                (seq-filter (lambda (entry) (< (- now (nth 2 entry)) drover-drafts-known-keep))
                            drover-drafts--known)))))

(defun drover-drafts--known-p (key line time)
  "Return non-nil when drover noted LINE to the conversation KEY near TIME."
  (seq-find (lambda (entry)
              (and (equal (car entry) key) (equal (nth 1 entry) line)
                   (< (abs (- (nth 2 entry) time)) 120)))
            drover-drafts--known))

(defun drover-drafts--note-submitted (session text)
  "Note TEXT, a prompt drover submits to SESSION for an agent or a schedule.
It approves nothing.  For `drover-submitted-text-functions'."
  (when (drover-drafts-prompt-approves text)
    (drover-drafts--note-known (drover--conversation-key session) (car (split-string text "\n"))
                               (float-time))))

(add-hook 'drover-submitted-text-functions #'drover-drafts--note-submitted)

(defun drover-drafts-take-prompt (key text time &optional id)
  "Approve the drafts of KEY that TEXT, a prompt the user sent at TIME, approves.
Those that waited then, as they stood: one created or changed since is
not what the user approved.  ID names the prompt where its source tells
one: known already, it counts no more.  A prompt naming drafts to send
and saying more approves nothing, nor does a plan to send or a message
to apply, which the user is told.  Return (:approved NUMBERS :nearly
NUMBERS), with :plans, those of them that are plans, if any; or nil
when it names no draft."
  (when-let* ((list (drover-drafts--list key))
              ((not (drover-drafts--there-p key)))
              ((not (and id (member id (plist-get list :prompts)))))
              (approves (or (drover-drafts-prompt-approves text) (drover-drafts-prompt-nearly text))))
    (let* ((verb (cadr (drover-drafts--approval text)))
           (nearly (and (not (drover-drafts-prompt-approves text)) approves))
           (waiting (seq-filter (lambda (draft)
                                  (and (eq (plist-get draft :status) 'draft)
                                       (<= (plist-get draft :created) time)))
                                (plist-get list :drafts)))
           (named (lambda (numbers)
                    (seq-keep (lambda (number)
                                (seq-find (lambda (draft) (eql (plist-get draft :id) number)) waiting))
                              numbers)))
           (meant (cond (nearly nil)
                        ((not (eq approves 'one)) (funcall named approves))
                        ;; Of drafts of both kinds, go ahead names none.
                        (t (let ((ones (if (eq verb 'go) waiting
                                         (seq-filter (lambda (draft) (drover-drafts--verb-names-p verb draft))
                                                     waiting))))
                             (and (length= ones 1)
                                  (drover-drafts--verb-names-p verb (car ones))
                                  ones)))))
           (approved (seq-filter (lambda (draft)
                                   (and (drover-drafts--verb-names-p verb draft)
                                        (<= (drover-drafts--changed-at draft) time)))
                                 meant))
           (nearly (append (funcall named nearly)
                           (seq-remove (lambda (draft) (drover-drafts--verb-names-p verb draft)) meant)))
           (plans (seq-filter #'drover-drafts-plan-p (append approved nearly)))
           (numbers (lambda (drafts) (mapcar (lambda (draft) (plist-get draft :id)) drafts))))
      (if id
          (puthash key (plist-put list :prompts (seq-take (cons id (plist-get list :prompts))
                                                          drover-drafts-prompts-kept))
                   (drover-drafts--table-lists (drover-drafts-load)))
        (drover-drafts--note-known key (car (split-string text "\n")) time))
      (dolist (draft approved)
        (drover-drafts-approve key (plist-get draft :id) t 'prompt))
      (when (and id (not approved))
        (drover-drafts--save))
      (when (or approved nearly)
        (let ((done (append (list :approved (funcall numbers approved) :nearly (funcall numbers nearly))
                            (and plans (list :plans (funcall numbers plans))))))
          (dolist (line (drover-drafts-nearly-lines done))
            (drover-message "%s" line))
          done)))))

(defun drover-drafts-prompt-groups (done which)
  "Return the drafts DONE tells under WHICH, as (NOUN . NUMBERS), by kind.
DONE is as `drover-drafts-take-prompt' returns it, WHICH :approved or
:nearly, NOUN \"Draft\" or \"Plan\"."
  (let ((numbers (plist-get done which))
        (plans (plist-get done :plans)))
    (seq-filter #'cdr
                (list (cons "Draft" (seq-remove (lambda (number) (memql number plans)) numbers))
                      (cons "Plan" (seq-filter (lambda (number) (memql number plans)) numbers))))))

(defun drover-drafts-nearly-lines (done &optional title)
  "Return the lines telling the user of the drafts DONE says were not approved.
DONE is as `drover-drafts-take-prompt' returns it, TITLE that of their
session when it is of another host."
  (mapcar (pcase-lambda (`(,noun . ,numbers))
            (let ((named (mapconcat (lambda (number) (format "#%d" number)) numbers " and "))
                  (many (cdr numbers))
                  (of (if title (concat " of " title) "")))
              (if (equal noun "Plan")
                  (format "Plan%s %s%s not approved: put apply %s alone on the first line of your prompt"
                          (if many "s" "") named of named)
                (format "Draft%s %s%s not approved: its first line asks for more than sending %s; put send %s alone on it"
                        (if many "s" "") named of (if many "them" "it") named))))
          (drover-drafts-prompt-groups done :nearly)))

(defun drover-drafts--user-prompt (key text time id)
  "Approve the drafts of KEY that TEXT, a prompt the user sent at TIME, approves.
ID names the prompt, or is nil.  For `drover-user-prompt-functions'.
See `drover-drafts-take-prompt'."
  (unless (drover-drafts--there-p key)
    (drover-drafts-take-prompt key text time id)))

(add-hook 'drover-user-prompt-functions #'drover-drafts--user-prompt)

(defun drover-drafts-prompts-directory ()
  "Return where Claude Code's hook writes the prompts approving drafts.
Beside the notices it reads (see `drover-claude-code-notices-directory')."
  (expand-file-name "claude-code-notices/prompts/" drover-state-directory))

(defun drover-drafts--take-prompts (key session)
  "Tell the prompts typed in SESSION's terminal, which approve drafts of KEY.
Those Claude Code's hook wrote down for its conversation, taken away
first, so that none counts twice; those drover typed there, for an
agent or for the user, which it knows already, are left out."
  (when-let* ((engine (drover-session-engine-key session))
              ((eq (car engine) 'claude-code))
              ((stringp (cdr engine)))
              ((string-match-p "\\`[A-Za-z0-9][A-Za-z0-9_-]\\{0,127\\}\\'" (cdr engine)))
              (file (expand-file-name (concat (cdr engine) ".jsonl") (drover-drafts-prompts-directory)))
              ((file-exists-p file)))
    (let ((taken (concat file ".taken")))
      (when (ignore-errors (rename-file file taken t) t)
        (unwind-protect
            (dolist (line (with-temp-buffer
                            (insert-file-contents taken nil 0 65536)
                            (split-string (buffer-string) "\n" t)))
              (when-let* ((entry (ignore-errors (json-parse-string line :object-type 'plist)))
                          (text (plist-get entry :prompt))
                          ((stringp text))
                          (time (plist-get entry :at))
                          ((numberp time))
                          ((not (drover-drafts--known-p key (car (split-string text "\n")) time))))
                (drover-note-user-prompt key text time)))
          (ignore-errors (delete-file taken)))))))

(defun drover-drafts-take-prompts (session)
  "Tell the prompts typed in SESSION's terminal that drover was not told of.
Those of Claude Code, written down by its hook, which may approve
drafts (see `drover-drafts--take-prompts')."
  (drover-drafts--take-prompts (drover-drafts--key session) session))

(defcustom drover-drafts-catch-up-seconds 10
  "Seconds drover waits at most for a backend to tell the prompts it missed.
Before an agent's drover-draft-send decides, for a draft not approved
\(see `drover-drafts-catch-up')."
  :type 'number
  :group 'drover)

(defun drover-drafts--waiting-since (key)
  "Return when the oldest draft of KEY waiting for the user was created, or nil."
  (let ((times (mapcar (lambda (draft) (plist-get draft :created))
                       (seq-filter (lambda (draft) (eq (plist-get draft :status) 'draft))
                                   (plist-get (drover-drafts--list key) :drafts)))))
    (and times (apply #'min times))))

(defun drover-drafts-catch-up (session callback)
  "Tell the prompts of the user's SESSION took that drover was not told of.
Then call CALLBACK with no argument, once.  Those Claude Code's hook
wrote down, and those the backend of SESSION reads (:user-prompts in
`drover-register-backend'), sent since the oldest draft waiting was
created: drover may have missed one, not following the backend then.
CALLBACK is called past `drover-drafts-catch-up-seconds' all the same."
  (let* ((key (drover-drafts--key session))
         (since (drover-drafts--waiting-since key))
         (called nil)
         (timer nil))
    (cl-flet ((done ()
                (unless called
                  (setq called t)
                  (when (timerp timer)
                    (cancel-timer timer))
                  (drover-with-reporting "drafts caught up"
                    (funcall callback)))))
      (drover-drafts--take-prompts key session)
      (if (not (and since (not (drover-drafts--there-p key))
                    (drover-supports-p session :user-prompts)))
          (done)
        (setq timer (run-at-time drover-drafts-catch-up-seconds nil #'done))
        (condition-case err
            (drover-backend-call
             session :user-prompts since
             (lambda (prompts)
               (drover-with-reporting "drafts caught up"
                 (dolist (prompt prompts)
                   (drover-note-user-prompt key (plist-get prompt :text) (plist-get prompt :time)
                                            (plist-get prompt :id))))
               (done)))
          (error (drover-warn "Could not read the prompts of %s: %s" (drover-session-display-title session)
                              (drover-error-message err))
                 (done)))))))

(defun drover-drafts-catch-up-waiting (backend)
  "Tell the prompts drover missed, of BACKEND's sessions whose drafts wait.
As `drover-drafts-catch-up' does, for each session of BACKEND, a name,
whose drafts wait for the user: once BACKEND tells drover again, after
it could not."
  (maphash (lambda (key list)
             (when-let* (((seq-some (lambda (draft) (eq (plist-get draft :status) 'draft))
                                    (plist-get list :drafts)))
                         (session (drover-drafts--session key))
                         ((eq (drover-session-backend session) backend)))
               (drover-drafts-catch-up session #'ignore)))
           (drover-drafts--table-lists (drover-drafts-load))))

;;;; Sending

(defun drover-drafts--outcome-text (draft)
  "Return how DRAFT went, a line: its link, else its label."
  (let ((outcome (plist-get draft :outcome)))
    (or (plist-get outcome :link) (plist-get outcome :label) (drover-drafts-status-word draft))))

(defun drover-drafts-send (key number by callback)
  "Send the draft NUMBER of KEY, BY the `agent' or the `user'.
Then call CALLBACK.  It gets the draft once it went, or (:failure
MESSAGE).  A plan may take long to apply: CALLBACK gets it once its
apply starts, its status `sending'; `drover-drafts-changed-hook' tells
the rest.  The agent sends a draft the user approved alone, the prompts
drover may have missed read first (see `drover-drafts-catch-up'); the
user's sending approves it.
The text goes as it stands, the edits the front ends hold kept first
\(see `drover-drafts-before-send-functions').  The session is told how a
draft the user sent went.  A draft goes from the host its kind goes
from (see `drover-drafts-hosts')."
  (let ((draft (drover-drafts-get key number))
        (session (drover-drafts--session key)))
    (if (and (eq by 'agent) session (eq (plist-get draft :status) 'draft))
        (drover-drafts-catch-up session (lambda () (drover-drafts--send key number by callback)))
      (drover-drafts--send key number by callback))))

(defun drover-drafts--send (key number by callback)
  "Send the draft NUMBER of KEY, BY the `agent' or the `user', then call CALLBACK.
See `drover-drafts-send'."
  (let ((draft (drover-drafts-get key number)))
    (cond
     ((null draft) (funcall callback (list :failure (format "No draft #%s" number))))
     ((drover-drafts--refusal draft t)
      (funcall callback (list :failure (drover-drafts--refusal draft t))))
     ((and (eq by 'agent) (not (eq (plist-get draft :status) 'approved)))
      (funcall callback (list :failure (format "The user has not approved %s.  The user approves it in Emacs or on the phone, or by a prompt whose first line begins with %s #%d and asks no change of it: ask, then end your turn"
                                               (drover-drafts--name draft) (if (drover-drafts-plan-p draft) "apply" "send") number))))
     (t
      (drover-run-hook-reporting 'drover-drafts-before-send-functions key number)
      (setq draft (drover-drafts--put key number :status 'sending :error nil
                                      :approved (or (plist-get (drover-drafts-get key number) :approved) (float-time))
                                      :approval (or (plist-get (drover-drafts-get key number) :approval) 'user)))
      (when (drover-drafts-plan-p draft)
        (setq draft (drover-drafts--put key number :tell (eq by 'user))))
      (drover-drafts--changed key number)
      (let ((settled nil)
            (callback (if (drover-drafts-plan-p draft)
                          (progn (funcall callback draft) #'ignore)
                        callback)))
        (cl-flet ((settle (outcome)
                    (unless settled
                      (setq settled t)
                      (drover-with-reporting "draft sent"
                        (funcall callback (drover-drafts-settle key number outcome (eq by 'user)))))))
          (drover-drafts-deliver draft #'settle)))))))

(defun drover-drafts-settle (key number outcome tell)
  "Note how the draft NUMBER of KEY went, as OUTCOME tells.
OUTCOME is what the functions of `drover-drafts-senders' call back
with.  With TELL non-nil, or :tell of the draft, its session is told,
and so is the user.  Return the draft, or (:failure MESSAGE).  A draft
that did not go stays approved, to send again, unless it is spent."
  (let* ((draft (drover-drafts-get key number))
         (plan (drover-drafts-plan-p draft))
         (tell (or tell (plist-get draft :tell)))
         (name (drover-drafts-name draft))
         (report (and plan (list :report (plist-get outcome :report)))))
    (if-let* ((why (plist-get outcome :failure)))
        (let ((line (format "%s did not %s: %s" name (if plan "apply" "go") (drover-bound-line why 300))))
          (apply #'drover-drafts--put key number :status (if (plist-get outcome :spent) 'failed 'approved)
                 :error (drover-bound-line why 500) report)
          (drover-drafts--changed key number)
          (when tell
            (drover-drafts--tell key "%s" line)
            (drover-warn "%s" line))
          (list :failure why))
      (let* ((sent (apply #'drover-drafts--put key number :status 'sent :sent (float-time) :error nil
                          :outcome (list :link (plist-get outcome :link) :label (plist-get outcome :label))
                          report))
             (how (drover-drafts--outcome-text sent)))
        (drover-drafts--changed key number)
        (when tell
          (if plan
              (drover-drafts--tell key "%s was applied: %s" name how)
            (drover-drafts--tell key "The user sent draft #%d: %s" number how))
          (drover-message "%s %s: %s" name (drover-drafts-status-word sent) how))
        sent))))

(defun drover-drafts-deliver (draft callback)
  "Have DRAFT go, from the host its kind goes from, then call CALLBACK.
CALLBACK gets how it went, as the functions of `drover-drafts-senders'
call theirs.  Files changed since they were attached go nowhere (see
`drover-drafts--files-changed')."
  (let ((host (plist-get draft :host))
        (changed (drover-drafts--files-changed draft)))
    (cond
     (changed (funcall callback (list :failure changed)))
     ((and host (not (drover-host-local-p host)))
      (if (and (featurep 'drover-remote) (require 'drover-remote-drafts nil t))
          (drover-remote-drafts-deliver host draft callback)
        (funcall callback (list :failure (format "it goes from %s, and drover-remote-mode is off here" host)))))
     (t (drover-drafts-deliver-here draft callback)))))

(defun drover-drafts-deliver-here (draft callback)
  "Have DRAFT go from this host, through the sender of its kind.
Then call CALLBACK with how it went.  See `drover-drafts-senders'."
  (let ((sender (alist-get (plist-get draft :kind) drover-drafts-senders
                           ;; An alist the user set before plans were names no sender of them.
                           (and (drover-drafts-plan-p draft) #'drover-drafts-terraform-apply)))
        (called nil))
    (cl-flet ((answer (outcome)
                (unless called
                  (setq called t)
                  (drover-with-reporting "draft sender"
                    (funcall callback (if (and (listp outcome) (or (plist-get outcome :failure)
                                                                   (plist-get outcome :link)
                                                                   (plist-get outcome :label)))
                                          outcome
                                        (list :failure "its sender told nothing")))))))
      (if (not (functionp sender))
          (answer (list :failure (format "%s has no sender of %s drafts" drover-host
                                         (drover-drafts-kind-label (plist-get draft :kind)))))
        (condition-case err
            (drover-quietly
              (funcall sender draft #'answer))
          (error (answer (list :failure (drover-error-message err)))))))))

(defun drover-drafts-slack-send (draft callback)
  "Post DRAFT, a Slack message, then call CALLBACK with how it went.
Through `drover-drafts-slack-command'.  The text goes in a file of
`drover-state-directory', read by the command and deleted once it
ran; the files DRAFT carries go with it, the text their message."
  (if (null drover-drafts-slack-command)
      (funcall callback (list :failure (format "%s has no Slack: drover-drafts-slack-command is not set, and drover-drafts-hosts names no host for Slack" drover-host)))
    (require 'drover-command)
    (let* ((to (plist-get draft :to))
           (directory (expand-file-name "drafts/" drover-state-directory))
           (file (progn (make-directory directory t)
                        (make-temp-file (expand-file-name "slack-" directory) nil ".txt"))))
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region (plist-get draft :text) nil file nil 'silent))
      (drover-command-run
       "slack send"
       (append (mapcar (lambda (part) (if (string-prefix-p "~" part) (expand-file-name part) part))
                       drover-drafts-slack-command)
               (list "--channel" (plist-get to :channel))
               (and (plist-get to :thread) (list "--thread-ts" (plist-get to :thread)))
               (and (plist-get to :dm) (list "--dm"))
               (list "--text-file" file)
               (mapcan (lambda (attached) (list "--file" (plist-get attached :path)))
                       (plist-get draft :files)))
       (lambda (result)
         (ignore-errors (delete-file file))
         (funcall callback (drover-drafts--slack-outcome result)))))))

(defun drover-drafts--slack-outcome (result)
  "Return how a Slack message went, as RESULT of `drover-command-run' tells it."
  (if-let* ((failure (plist-get result :failure)))
      (list :failure failure)
    (let* ((output (plist-get result :output))
           (line (car (last (split-string (or output "") "\n" t))))
           (answer (and line (ignore-errors (json-parse-string line :object-type 'plist
                                                               :false-object nil :null-object nil)))))
      (cond
       ((and answer (plist-get answer :ok))
        (let ((files (length (plist-get answer :files))))
          (list :link (plist-get answer :permalink)
                :label (concat "posted"
                               (if-let* ((name (plist-get answer :channel_name))) (concat " to " name) "")
                               (if-let* ((ts (plist-get answer :ts))) (concat ", ts " ts) "")
                               (if (> files 0) (format ", %d file%s" files (if (= files 1) "" "s")) "")))))
       (answer (list :failure (format "%s" (or (plist-get answer :error) "Slack refused it"))))
       (t (list :failure (format "the Slack command told nothing (exit %s)%s" (plist-get result :exit)
                                 (if-let* ((errors (plist-get result :errors))
                                           ((not (string-blank-p errors))))
                                     (concat ": " (drover-bound-line (string-trim errors) 300))
                                   ""))))))))

;;;; Acting on a draft, wherever its session is

(defun drover-drafts-act (key number op arguments callback)
  "Do OP to the draft NUMBER of KEY, with ARGUMENTS, for the user.
Then call CALLBACK.  OP is \"edit\" (:text), \"edit-to\" (:to, where it
goes, as `drover-drafts-edit-to' takes it), \"remove-file\" (:file, its
path), \"approve\", \"unapprove\", \"discard\", \"send\" or
\"editing\" (:token, :on).  The drafts of a session of another host are
acted on there.  CALLBACK gets the draft, or (:failure MESSAGE)."
  (if (drover-drafts--there-p key)
      (if (require 'drover-remote-drafts nil t)
          (drover-remote-drafts-act key number op arguments callback)
        (funcall callback (list :failure "drover-remote-drafts is not loaded")))
    (condition-case err
        (pcase op
          ("edit" (funcall callback (drover-drafts-edit-text key number (plist-get arguments :text))))
          ("edit-to" (funcall callback (drover-drafts-edit-to key number (plist-get arguments :to))))
          ("remove-file" (funcall callback (drover-drafts-remove-file key number (plist-get arguments :file))))
          ("approve" (funcall callback (drover-drafts-approve key number t)))
          ("unapprove" (funcall callback (drover-drafts-approve key number nil)))
          ("discard" (funcall callback (drover-drafts-discard key number 'user)))
          ("send" (drover-drafts-send key number 'user callback))
          ("editing" (drover-drafts-editing key number (plist-get arguments :token) (plist-get arguments :on))
           (funcall callback (drover-drafts-get key number)))
          (_ (funcall callback (list :failure (format "Unknown action %s" op)))))
      (error (funcall callback (list :failure (drover-error-message err)))))))

(defun drover-drafts--report (what)
  "Return a callback telling the user how WHAT, an action on a draft, went."
  (lambda (result)
    (drover-with-reporting "draft"
      (when-let* ((why (and (listp result) (plist-get result :failure))))
        (drover-warn "%s: %s" what why)))))

;;;; Where the user is

(defvar-local drover-drafts-at-point-function nil
  "Function returning the draft at point as (SESSION . NUMBER), or nil.
Set by the buffers showing drafts.")

(defun drover-drafts-at-point ()
  "Return the draft at point, as (SESSION . NUMBER), or nil."
  (and drover-drafts-at-point-function (funcall drover-drafts-at-point-function)))

(defun drover-drafts--read (&optional open)
  "Return the draft the user acts on, as (KEY NUMBER SESSION), or signal.
The draft at point, else one of the session shown, asked when several;
OPEN, a draft still to send."
  (if-let* ((at (drover-drafts-at-point)))
      (list (drover-drafts--key (car at)) (cdr at) (car at))
    (let* ((session (or (drover-shown-session (current-buffer)) (user-error "No draft here")))
           (key (drover-drafts--key session))
           (drafts (seq-filter (lambda (draft) (or (not open) (drover-drafts-open-p draft)))
                               (plist-get (drover-drafts--list key) :drafts))))
      (pcase drafts
        ('nil (user-error "%s has no draft%s" (drover-session-display-title session) (if open " to send" "")))
        (`(,draft) (list key (plist-get draft :id) session))
        (_ (let* ((choices (mapcar (lambda (draft)
                                     (cons (format "#%d %s: %s" (plist-get draft :id)
                                                   (drover-drafts-to-text draft)
                                                   (drover-bound-line (plist-get draft :text) 60))
                                           (plist-get draft :id)))
                                   drafts))
                  (choice (completing-read "Draft: " choices nil t)))
             (list key (alist-get choice choices nil nil #'equal) session)))))))

;;;; Commands

(defun drover-drafts-send-now ()
  "Send the draft at point now, as it stands, and tell its session how it went.
A plan is applied, after asking."
  (interactive)
  (pcase-let* ((`(,key ,number ,_) (drover-drafts--read t))
               (draft (drover-drafts-get key number)))
    (when (or (not (drover-drafts-plan-p draft))
              (y-or-n-p (format "%s  Apply plan #%d in %s? " (drover-bound-line (plist-get draft :text) 200)
                                number (drover-drafts-to-text draft))))
      (drover-drafts-act key number "send" nil (drover-drafts--report (drover-drafts-name draft))))))

(defun drover-drafts-approve-toggle ()
  "Approve the draft at point, or withdraw its approval.
Approved, it is locked, for its agent to send."
  (interactive)
  (pcase-let* ((`(,key ,number ,_) (drover-drafts--read t))
               (draft (drover-drafts-get key number)))
    (drover-drafts-act key number (if (eq (plist-get draft :status) 'approved) "unapprove" "approve") nil
                       (drover-drafts--report (drover-drafts-name draft)))))

(defun drover-drafts-discard-at-point ()
  "Discard the draft at point, after asking."
  (interactive)
  (pcase-let* ((`(,key ,number ,_) (drover-drafts--read t))
               (draft (drover-drafts-get key number)))
    (when (yes-or-no-p (format "Discard %s? " (drover-drafts--name draft)))
      (drover-drafts-act key number "discard" nil (drover-drafts--report (drover-drafts-name draft))))))

(defun drover-drafts-remove-file-at-point ()
  "Remove a file from the draft at point: the file of this line, or one asked for.
The draft then goes without it.  Its agent is told."
  (interactive)
  (pcase-let* ((`(,key ,number ,_) (drover-drafts--read t))
               (draft (or (drover-drafts-get key number) (user-error "No draft #%s" number)))
               (files (or (plist-get draft :files) (user-error "Draft #%d carries no file" number)))
               (here (drover-drafts-file-at-point))
               (path (if (seq-find (lambda (file) (equal (plist-get file :path) here)) files)
                         here
                       (let ((choices (mapcar (lambda (file)
                                                (cons (format "%s, %s" (drover-drafts-file-label file)
                                                              (plist-get file :path))
                                                      (plist-get file :path)))
                                              files)))
                         (alist-get (completing-read (format "Remove from draft #%d: " number) choices nil t)
                                    choices nil nil #'equal)))))
    (drover-drafts-act key number "remove-file" (list :file path)
                       (drover-drafts--report (format "Draft #%d" number)))))

(defun drover-drafts-read-to (draft)
  "Read where DRAFT goes, as the user changes it: a plist for \"edit-to\".
For an email, its recipients and subject, the current ones offered; a
reply goes to all who got the message it answers, those read here
added.  For a Slack message, a link to a message, a channel or a
person, or a channel and a thread."
  (let ((to (plist-get draft :to)))
    (pcase (plist-get draft :kind)
      ('email
       (let ((reply (plist-get to :reply)))
         (list :to (read-string (if reply "Also to: " "To: ") (plist-get to :to))
               :cc (read-string (if reply "Also cc: " "Cc: ") (plist-get to :cc))
               :bcc (read-string "Bcc: " (plist-get to :bcc))
               :subject (read-string (if reply "Subject (empty keeps the reply's): " "Subject: ")
                                     (plist-get to :subject)))))
      (_
       (let ((where (string-trim (read-string "Slack link, or channel: "
                                              (or (plist-get to :link) (plist-get to :channel))))))
         (if (string-match-p "\\`https?://" where)
             (list :link where)
           (list :channel where
                 :thread (read-string "Thread ts (empty for a new message): " (plist-get to :thread)))))))))

(defun drover-drafts-edit-recipients ()
  "Change where the draft at point goes: recipients and subject, or channel.
Its agent is told."
  (interactive)
  (pcase-let* ((`(,key ,number ,_) (drover-drafts--read t))
               (draft (or (drover-drafts-get key number) (user-error "No draft #%s" number))))
    (when (drover-drafts-plan-p draft)
      (user-error "Plan #%d is applied where it was made" number))
    (unless (memq (plist-get draft :status) '(draft approved))
      (user-error "Draft #%d was %s" number (plist-get draft :status)))
    (drover-drafts-act key number "edit-to" (list :to (drover-drafts-read-to draft))
                       (drover-drafts--report (format "Draft #%d" number)))))

;;;; The buffer editing a draft

(defvar-local drover-drafts--edited nil
  "The draft this buffer edits, as (KEY NUMBER SESSION).")

(defvar-local drover-drafts--edited-revision nil
  "The revision of the draft this buffer last showed or kept.")

(defvar-keymap drover-drafts-edit-mode-map
  :doc "Keys of the buffer editing a draft."
  "C-x C-s" #'drover-drafts-edit-save
  "C-c '" #'drover-drafts-edit-finish
  "C-c C-c" #'drover-drafts-edit-send
  "C-c C-a" #'drover-drafts-edit-approve
  "C-c C-d" #'drover-drafts-remove-file-at-point
  "C-c C-t" #'drover-drafts-edit-recipients
  "C-c C-k" #'drover-drafts-edit-abort)

(define-derived-mode drover-drafts-edit-mode text-mode "Draft"
  "Mode of the buffer editing a draft of a message.
\\<drover-drafts-edit-mode-map>
\\[drover-drafts-edit-save] keeps the text.
\\[drover-drafts-edit-finish] keeps it and closes the buffer.
\\[drover-drafts-edit-send] keeps it and sends the draft.
\\[drover-drafts-edit-approve] keeps it, and approves the draft or withdraws it.
\\[drover-drafts-remove-file-at-point] removes a file the draft carries, which the header line names.
\\[drover-drafts-edit-recipients] changes where it goes, which the header line tells.
\\[drover-drafts-edit-abort] closes the buffer, dropping what was not kept.
While the buffer holds edits not kept, the agent cannot change the
draft."
  (setq-local header-line-format '(:eval (drover-drafts--edit-header)))
  (add-hook 'after-change-functions #'drover-drafts--edit-changed nil t)
  (add-hook 'kill-buffer-hook #'drover-drafts--edit-killed nil t)
  (setq-local drover-drafts-at-point-function
              (lambda () (and drover-drafts--edited (cons (nth 2 drover-drafts--edited) (nth 1 drover-drafts--edited))))))

(defun drover-drafts--edit-header ()
  "Return the header line of the buffer editing a draft."
  (pcase-let ((`(,key ,number ,_) drover-drafts--edited))
    (if-let* ((draft (drover-drafts-get key number)))
        (string-replace
         "%" "%%"
         (format " Draft #%d · %s %s · %s%s%s   %s"
                 number (drover-drafts-kind-label (plist-get draft :kind)) (drover-drafts-to-text draft)
                 (plist-get draft :status) (if (buffer-modified-p) " · edited" "")
                 (if-let* ((files (plist-get draft :files)))
                     (concat " · " drover-drafts-file-icon " "
                             (mapconcat #'drover-drafts-file-label files ", "))
                   "")
                 (substitute-command-keys
                  (concat "\\<drover-drafts-edit-mode-map>\\[drover-drafts-edit-send] send · \\[drover-drafts-edit-approve] approve · "
                          (if (plist-get draft :files) "\\[drover-drafts-remove-file-at-point] remove a file · " "")
                          "\\[drover-drafts-edit-recipients] recipients · \\[drover-drafts-edit-finish] keep · \\[drover-drafts-edit-abort] close"))))
      (format " Draft #%s is gone" number))))

(defun drover-drafts--edit-buffer (key number)
  "Return the buffer editing the draft NUMBER of KEY, or nil."
  (seq-find (lambda (buffer)
              (equal (seq-take (buffer-local-value 'drover-drafts--edited buffer) 2) (list key number)))
            (seq-filter (lambda (buffer) (eq (buffer-local-value 'major-mode buffer) 'drover-drafts-edit-mode))
                        (buffer-list))))

(defun drover-drafts-edit ()
  "Edit the draft at point in a buffer of its own, as `org-edit-special' does.
See `drover-drafts-edit-mode' for its keys.  A plan shows there, to read
whole (see `drover-drafts-terraform-view')."
  (interactive)
  (pcase-let* ((`(,key ,number ,session) (drover-drafts--read))
               (draft (or (drover-drafts-get key number) (user-error "No draft #%s" number))))
    (if (drover-drafts-plan-p draft)
        (drover-drafts-terraform-view key number session)
      (unless (memq (plist-get draft :status) '(draft approved))
        (user-error "Draft #%d was %s" number (plist-get draft :status)))
      (pop-to-buffer
       (or (drover-drafts--edit-buffer key number)
           (with-current-buffer (generate-new-buffer (format "*draft #%d: %s*" number
                                                             (drover-bound-line (drover-session-display-title session) 40)))
             (drover-drafts-edit-mode)
             (setq drover-drafts--edited (list key number session))
             (drover-drafts--edit-show draft)
             (current-buffer)))))))

(defun drover-drafts--edit-show (draft)
  "Show the text of DRAFT in this buffer, editing it, as unmodified."
  (let ((inhibit-modification-hooks t))
    (erase-buffer)
    (insert (plist-get draft :text))
    (goto-char (point-min)))
  (setq drover-drafts--edited-revision (plist-get draft :revision))
  (set-buffer-modified-p nil))

(defun drover-drafts--edit-changed (&rest _)
  "Note that the user edits the draft of this buffer.
For `after-change-functions'."
  (pcase-let ((`(,key ,number ,_) drover-drafts--edited))
    (when (buffer-modified-p)
      (drover-drafts-act key number "editing" (list :token (current-buffer) :on t) #'ignore))))

(defun drover-drafts--edit-killed ()
  "Note that the buffer of a draft no longer edits it."
  (pcase-let ((`(,key ,number ,_) drover-drafts--edited))
    (when key
      (drover-drafts-act key number "editing" (list :token (current-buffer) :on nil) #'ignore))))

(defun drover-drafts--edit-keep (then)
  "Keep the text of this buffer as its draft's, then call THEN with the draft."
  (pcase-let ((`(,key ,number ,_) drover-drafts--edited)
              (buffer (current-buffer))
              (text (buffer-substring-no-properties (point-min) (point-max))))
    (drover-drafts-act key number "edit" (list :text text)
                       (lambda (result)
                         (if-let* ((why (plist-get result :failure)))
                             (drover-warn "Draft #%d not kept: %s" number why)
                           (when (buffer-live-p buffer)
                             (with-current-buffer buffer
                               (setq drover-drafts--edited-revision (plist-get result :revision))
                               (set-buffer-modified-p nil)
                               (drover-drafts-act key number "editing" (list :token buffer :on nil) #'ignore)))
                           (funcall then result))))))

(defun drover-drafts-edit-save ()
  "Keep the text of this buffer as its draft's."
  (interactive nil drover-drafts-edit-mode)
  (drover-drafts--edit-keep (lambda (draft) (message "Draft #%d kept" (plist-get draft :id)))))

(defun drover-drafts-edit-finish ()
  "Keep the text of this buffer as its draft's, and close the buffer."
  (interactive nil drover-drafts-edit-mode)
  (let ((buffer (current-buffer)))
    (drover-drafts--edit-keep (lambda (_draft)
                                (when (buffer-live-p buffer)
                                  (quit-windows-on buffer t))))))

(defun drover-drafts-edit-send ()
  "Keep the text of this buffer as its draft's, send it and close the buffer."
  (interactive nil drover-drafts-edit-mode)
  (pcase-let ((`(,key ,number ,_) drover-drafts--edited)
              (buffer (current-buffer)))
    (drover-drafts--edit-keep
     (lambda (_draft)
       (when (buffer-live-p buffer)
         (quit-windows-on buffer t))
       (drover-drafts-act key number "send" nil (drover-drafts--report (format "Draft #%d" number)))))))

(defun drover-drafts-edit-approve ()
  "Keep the text of this buffer as its draft's, and approve the draft.
Or withdraw its approval, when it was."
  (interactive nil drover-drafts-edit-mode)
  (pcase-let ((`(,key ,number ,_) drover-drafts--edited))
    (drover-drafts--edit-keep
     (lambda (draft)
       (drover-drafts-act key number (if (eq (plist-get draft :status) 'approved) "unapprove" "approve") nil
                          (drover-drafts--report (format "Draft #%d" number)))))))

(defun drover-drafts-edit-abort ()
  "Close this buffer, dropping the edits not kept."
  (interactive nil drover-drafts-edit-mode)
  (set-buffer-modified-p nil)
  (quit-windows-on (current-buffer) t))

(defun drover-drafts--edit-follow (key number)
  "Show the draft NUMBER of KEY anew in the buffer editing it.
Unless that buffer holds edits not kept.  On `drover-drafts-changed-hook'."
  (dolist (buffer (if number
                      (delq nil (list (drover-drafts--edit-buffer key number)))
                    (seq-filter (lambda (buffer)
                                  (equal (car (buffer-local-value 'drover-drafts--edited buffer)) key))
                                (buffer-list))))
    (with-current-buffer buffer
      (when-let* ((draft (drover-drafts-get key (nth 1 drover-drafts--edited))))
        (cond ((not (memq (plist-get draft :status) '(draft approved)))
               (set-buffer-modified-p nil)
               (setq buffer-read-only t))
              ((and (not (buffer-modified-p))
                    (not (eql (plist-get draft :revision) drover-drafts--edited-revision)))
               (drover-drafts--edit-show draft))))
      (force-mode-line-update))))

(add-hook 'drover-drafts-changed-hook #'drover-drafts--edit-follow)

(defun drover-drafts--edit-before-send (key number)
  "Keep the edits of the buffer editing the draft NUMBER of KEY, before it goes.
On `drover-drafts-before-send-functions'."
  (when-let* ((buffer (drover-drafts--edit-buffer key number))
              ((buffer-modified-p buffer)))
    (with-current-buffer buffer
      (drover-drafts-edit-text key number (buffer-substring-no-properties (point-min) (point-max)))
      (set-buffer-modified-p nil)
      (drover-drafts-editing key number buffer nil))))

(add-hook 'drover-drafts-before-send-functions #'drover-drafts--edit-before-send)

;;;; Restoring

(defun drover-drafts-restore ()
  "Read the drafts, as drover starts with a file of them.
See `drover--kept-modules': so loaded, the prompts approving drafts
are read from then on."
  (drover-drafts-load))

;;;; In the side list

(defun drover-drafts-status-glyph (status)
  "Return the icon of STATUS, of a draft, in its face."
  (propertize (or (alist-get status drover-drafts-status-icons) (symbol-name status))
              'face (pcase status
                      ('approved 'drover-drafts-approved)
                      ('failed 'drover-drafts-failed)
                      ((or 'sent 'discarded) 'drover-drafts-sent)
                      (_ 'drover-drafts-draft))))

(defun drover-drafts-line (draft)
  "Return the line of DRAFT in a list.
Its status, its kind, its number, how many files it carries, and its
text."
  (concat (drover-drafts-status-glyph (plist-get draft :status)) " "
          (or (alist-get (plist-get draft :kind) drover-drafts-kind-icons)
              (drover-drafts-kind-label (plist-get draft :kind)))
          " "
          (propertize (format "#%d" (plist-get draft :id)) 'face 'drover-dim)
          " "
          (if-let* ((files (plist-get draft :files)))
              (concat drover-drafts-file-icon (number-to-string (length files)) " ")
            "")
          (let ((text (plist-get draft :text)))
            (drover-bound-line (replace-regexp-in-string "\n+" " " (string-limit text 1000)) 200))))

(defun drover-drafts-details (draft)
  "Return the details of DRAFT, as (LABEL . TEXT) pairs, for a list to lay out.
The files it carries are a line each (see `drover-drafts-file-lines')."
  (let ((plan (drover-drafts-plan-p draft)))
    (delq nil
          (list (cons (if plan "In" "To")
                      (concat (drover-drafts-kind-label (plist-get draft :kind)) ", " (drover-drafts-to-text draft)))
                (when-let* ((variables (and plan (drover-drafts-variables-text draft))))
                  (cons "With" variables))
                (cons "Status" (concat (drover-drafts-status-word draft)
                                       (and (plist-get draft :approval) (eq (plist-get draft :status) 'approved)
                                            (format " (by %s)" (if (eq (plist-get draft :approval) 'prompt) "a prompt" "you")))
                                       (and (plist-get draft :host) (concat ", sent from " (plist-get draft :host)))))
                (and (plist-get draft :outcome) (cons (if plan "Applied" "Sent") (drover-drafts--outcome-text draft)))
                (and (plist-get draft :error) (cons "Error" (plist-get draft :error)))
                (and (plist-get draft :files) (cons "Files" (string-join (drover-drafts-file-lines draft) "\n")))
                (cons (if plan "Plan" "Text") (plist-get draft :text))))))

(defun drover-drafts-variables-text (draft)
  "Return the variables DRAFT, a plan, is made and applied with, a line, or nil.
Those whose values pass tells are named with their entry."
  (let ((to (plist-get draft :to)))
    (when-let* ((parts (append (mapcar (lambda (pair) (concat (car pair) "=" (cdr pair)))
                                       (plist-get to :environment))
                               (mapcar (lambda (pair) (format "%s from pass %s" (car pair) (cdr pair)))
                                       (plist-get to :secrets))
                               (unless (equal (plist-get to :program) "terraform")
                                 (list (concat "run by " (plist-get to :program)))))))
      (string-join parts ", "))))

(provide 'drover-drafts)
;;; drover-drafts.el ends here
