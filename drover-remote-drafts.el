;;; drover-remote-drafts.el --- The drafts of the sessions of other hosts  -*- lexical-binding: t; -*-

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

;; The drafts of a session (see `drover-drafts') are kept by the host
;; running the session, whose agent writes them.  This file has another
;; host read them, show them and act on them for its user, as its own,
;; and has a draft go from the host its kind goes from: a Slack
;; message written on a host without Slack goes from the host whose
;; Slack works.
;;
;; The owner answers its peers telling the capability `drafts': request
;; `drafts', the drafts of one of its sessions, and, with :follow, a
;; message `drafts' naming each list as it changes; `drafts-act', an
;; action of the user on a draft (edit, edit-to, remove-file, approve,
;; unapprove, discard, send, editing).  A prompt the peer's user wrote
;; approves drafts through the action `send' (see `drover-remote').  Any
;; host answers
;; `draft-deliver', a draft to send from there, the bytes of its files
;; with it, written for the send and deleted after.  Reading takes
;; `read' access; acting and delivering `act', as a prompt sent does.
;; A request is performed once, by its identifier: asked again after
;; its stream ended, it gets its outcome.
;;
;; The viewer keeps what each host told, in memory, by the key here of
;; the session; a list is read as a view shows its session, and again
;; as its host tells it changed.  Nothing is waited for.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)
(require 'drover-remote)
(require 'drover-drafts)

(declare-function spyglass-connection-clock-offset "ext:spyglass-conn" (connection))

(defconst drover-remote-drafts-told 100
  "Drafts at most a host tells of a list, the newest.")

(defconst drover-remote-drafts-lists-limit 50
  "Lists of other hosts' sessions this host keeps at most, those read last.")

;;;; What travels

(defun drover-remote-drafts--false (value)
  "Return VALUE, or false as JSON tells it when VALUE is nil."
  (or value :false))

(defun drover-remote-drafts--wire-to (draft)
  "Return where DRAFT goes, as it travels."
  (let ((to (plist-get draft :to)))
    (pcase (plist-get draft :kind)
      ('slack (list :ch (plist-get to :channel)
                    :th (drover-remote-drafts--false (plist-get to :thread))
                    :l (drover-remote-drafts--false (plist-get to :link))
                    :dm (if (plist-get to :dm) t :false)))
      ('terraform (list :d (plist-get to :directory)
                        :ho (drover-remote-drafts--false (plist-get to :host))
                        :pr (plist-get to :program)
                        :a (vconcat (plist-get to :arguments))
                        :v (drover-remote-drafts--wire-pairs (plist-get to :environment))
                        :sc (drover-remote-drafts--wire-pairs (plist-get to :secrets))))
      (_ (list :to (drover-remote-drafts--false (plist-get to :to))
               :cc (drover-remote-drafts--false (plist-get to :cc))
               :bcc (drover-remote-drafts--false (plist-get to :bcc))
               :sb (drover-remote-drafts--false (plist-get to :subject))
               :re (drover-remote-drafts--false (plist-get to :reply))
               :fr (drover-remote-drafts--false (plist-get to :from)))))))

(defun drover-remote-drafts--wire-pairs (pairs)
  "Return PAIRS, (NAME . TEXT) each, as they travel."
  (vconcat (mapcar (lambda (pair) (vector (car pair) (cdr pair))) pairs)))

(defun drover-remote-drafts--wire-text (draft)
  "Return the text of DRAFT as it travels: whole, but for a plan long over.
Of one no view shows any more, its head alone (see
`drover-drafts-plan-head')."
  (let ((text (plist-get draft :text)))
    (if (and (drover-drafts-plan-p draft) (not (drover-drafts-open-p draft))
             (< (plist-get draft :updated) (- (float-time) drover-drafts-shown-seconds)))
        (drover-drafts-plan-head text)
      text)))

(defun drover-remote-drafts--wire-files (draft)
  "Return the files DRAFT carries, as they travel in a list: what each is."
  (vconcat (mapcar (lambda (file)
                     (list :p (plist-get file :path) :nm (plist-get file :name) :sz (plist-get file :size)))
                   (plist-get draft :files))))

(defun drover-remote-drafts--wire-draft (draft)
  "Return DRAFT as it travels."
  (let ((outcome (plist-get draft :outcome)))
    (list :n (plist-get draft :id)
          :kd (symbol-name (plist-get draft :kind))
          :to (drover-remote-drafts--wire-to draft)
          :x (drover-remote-drafts--wire-text draft)
          :f (drover-remote-drafts--wire-files draft)
          :st (symbol-name (plist-get draft :status))
          :r (plist-get draft :revision)
          :by (symbol-name (plist-get draft :by))
          :og (drover-remote-drafts--false (plist-get draft :origin))
          :ap (drover-remote-drafts--false (and (plist-get draft :approval) (symbol-name (plist-get draft :approval))))
          :h (drover-remote-drafts--false (plist-get draft :host))
          :o (if outcome
                 (list :l (drover-remote-drafts--false (plist-get outcome :link))
                       :lb (drover-remote-drafts--false (plist-get outcome :label)))
               :false)
          :e (drover-remote-drafts--false (plist-get draft :error))
          :c (plist-get draft :created)
          :u (plist-get draft :updated)
          :s (drover-remote-drafts--false (plist-get draft :sent)))))

(defun drover-remote-drafts--wire-list (list)
  "Return LIST, of drafts, as it travels: its newest drafts."
  (list :u (or (plist-get list :updated) 0)
        :d (vconcat (mapcar #'drover-remote-drafts--wire-draft
                            (last (plist-get list :drafts) drover-remote-drafts-told)))))

(defun drover-remote-drafts--field (value &optional limit)
  "Return VALUE, a string received, as a line of LIMIT characters, or nil."
  (and (stringp value) (not (string-empty-p value))
       (drover-bound-line value (or limit drover-drafts-field-limit))))

(defun drover-remote-drafts--decode-to (kind value)
  "Return VALUE, where a draft of KIND goes as it travels, as a plist, or nil."
  (when (plistp value)
    (pcase kind
      ('slack (when-let* ((channel (drover-remote-drafts--field (plist-get value :ch) 200)))
                (list :channel channel :thread (drover-remote-drafts--field (plist-get value :th) 64)
                      :link (drover-remote-drafts--field (plist-get value :l))
                      :dm (eq (plist-get value :dm) t))))
      ('email (let ((to (list :to (drover-remote-drafts--field (plist-get value :to))
                              :cc (drover-remote-drafts--field (plist-get value :cc))
                              :bcc (drover-remote-drafts--field (plist-get value :bcc))
                              :subject (drover-remote-drafts--field (plist-get value :sb) 1000)
                              :reply (drover-remote-drafts--field (plist-get value :re) 1000)
                              :from (drover-remote-drafts--field (plist-get value :fr) 200))))
                (and (or (plist-get to :to) (plist-get to :reply)) to)))
      ('terraform (when-let* ((directory (drover-remote-drafts--field (plist-get value :d))))
                    (list :directory directory
                          :host (drover-remote-drafts--field (plist-get value :ho) 200)
                          :program (or (drover-remote-drafts--field (plist-get value :pr)) "terraform")
                          :arguments (and (vectorp (plist-get value :a))
                                          (seq-keep #'drover-remote-drafts--field (seq-take (plist-get value :a) 200)))
                          :environment (drover-remote-drafts--decode-pairs (plist-get value :v))
                          :secrets (drover-remote-drafts--decode-pairs (plist-get value :sc))))))))

(defun drover-remote-drafts--decode-pairs (value)
  "Return VALUE, pairs as they travel, as (NAME . TEXT) each."
  (and (vectorp value)
       (seq-keep (lambda (pair)
                   (when-let* (((vectorp pair))
                               ((length= pair 2))
                               (name (drover-remote-drafts--field (aref pair 0)))
                               (text (drover-remote-drafts--field (aref pair 1))))
                     (cons name text)))
                 (seq-take value 200))))

(defun drover-remote-drafts--decode-text (kind text)
  "Return TEXT, that of a draft of KIND received, bounded as its kind is.
A plan is bounded by its characters alone, as its owner bounds it: cut,
it would hide what it changes."
  (let ((limit (alist-get kind drover-drafts-text-limits 10000)))
    (drover-bound-text text (if (drover-drafts-plan-p kind) limit 4000) limit)))

(defun drover-remote-drafts--symbol (value choices)
  "Return VALUE, a string received, as the symbol of CHOICES it names, or nil."
  (and (stringp value) (car (memq (intern-soft value) choices))))

(defun drover-remote-drafts--decode-files (value)
  "Return VALUE, the files of a draft as a list tells them, as a draft keeps them.
Those of no known shape are left out, past `drover-drafts-files-count'
too.  Their paths are the owner's; their digests stay there."
  (and (vectorp value)
       (seq-keep (lambda (file)
                   (when-let* (((plistp file))
                               (path (drover-remote-drafts--field (plist-get file :p) 4096))
                               (name (drover-remote-drafts--field (plist-get file :nm) 255))
                               (size (plist-get file :sz))
                               ((natnump size)))
                     (list :path path :name name :size size)))
                 (seq-take value drover-drafts-files-count))))

(defun drover-remote-drafts--time (value offset)
  "Return VALUE, a time of a host whose clock is OFFSET seconds ahead, as here."
  (and (numberp value) (- value offset)))

(defun drover-remote-drafts--decode-draft (value offset)
  "Return VALUE, a draft as it travels, as a draft, or nil when it is none.
OFFSET is how far the clock of the host telling it is ahead."
  (when (plistp value)
    (let* ((kind (drover-remote-drafts--symbol (plist-get value :kd) drover-drafts-kinds))
           (to (and kind (drover-remote-drafts--decode-to kind (plist-get value :to))))
           (number (plist-get value :n))
           (text (plist-get value :x))
           (status (drover-remote-drafts--symbol (plist-get value :st) drover-drafts-statuses))
           (outcome (plist-get value :o)))
      (when (and kind to (natnump number) (> number 0) (stringp text) status)
        (list :id number :kind kind :to to
              :text (drover-remote-drafts--decode-text kind text)
              :files (drover-remote-drafts--decode-files (plist-get value :f))
              :status status
              :revision (if (natnump (plist-get value :r)) (plist-get value :r) 1)
              :by (or (drover-remote-drafts--symbol (plist-get value :by) '(agent user)) 'agent)
              :origin (drover-remote-drafts--field (plist-get value :og) 64)
              :approval (drover-remote-drafts--symbol (plist-get value :ap) '(user prompt))
              :host (drover-remote-drafts--field (plist-get value :h) 200)
              :outcome (and (plistp outcome)
                            (list :link (drover-remote-drafts--field (plist-get outcome :l))
                                  :label (drover-remote-drafts--field (plist-get outcome :lb) 300)))
              :error (drover-remote-drafts--field (plist-get value :e) 500)
              :created (or (drover-remote-drafts--time (plist-get value :c) offset) 0)
              :updated (or (drover-remote-drafts--time (plist-get value :u) offset) 0)
              :sent (drover-remote-drafts--time (plist-get value :s) offset))))))

(defun drover-remote-drafts--decode-list (key name value offset)
  "Return VALUE, the drafts the host NAME told of the session KEY, or nil.
As a list of drafts.  OFFSET is how far NAME's clock is ahead."
  (when (plistp value)
    (let ((drafts (and (vectorp (plist-get value :d))
                       (seq-keep (lambda (draft) (drover-remote-drafts--decode-draft draft offset))
                                 (seq-take (plist-get value :d) drover-remote-drafts-told)))))
      (list :key key :host name :drafts drafts
            :updated (or (drover-remote-drafts--time (plist-get value :u) offset) 0)))))

(defun drover-remote-drafts--wire-key (key)
  "Return KEY, of a session of this host, as it travels, or nil."
  (when-let* ((id (drover-remote--wire-id (cdr key))))
    (vector (symbol-name (car key)) id)))

(defun drover-remote-drafts--wire-given (given)
  "Return GIVEN, where the user has a draft go, as it travels in `edit-to'.
GIVEN is as `drover-drafts-edit-to' takes it."
  (cl-flet ((field (name) (let ((value (plist-get given name))) (if (stringp value) value :false))))
    (list :to (field :to) :cc (field :cc) :bcc (field :bcc) :sb (field :subject)
          :l (field :link) :ch (field :channel) :th (field :thread))))

(defun drover-remote-drafts--decode-given (value)
  "Return VALUE, where a peer's user has a draft go, as the owner takes it.
As `drover-drafts-edit-to' takes it, or nil when of no known shape.
Each field is a line, empty leaving it unset."
  (when (plistp value)
    (cl-flet ((field (name &optional limit)
                (let ((given (plist-get value name)))
                  (and (stringp given) (drover-bound-line given (or limit drover-drafts-field-limit))))))
      (list :to (field :to) :cc (field :cc) :bcc (field :bcc) :subject (field :sb 1000)
            :link (field :l) :channel (field :ch 200) :thread (field :th 64)))))

;;;; On the owner

(defvar drover-remote-drafts--followers (make-hash-table :test #'eq :weakness 'key)
  "Connections whose peers follow this host's drafts.")

(defvar drover-remote-drafts--changed nil
  "The keys of the lists of drafts changed, the followers not told of yet.")

(defvar drover-remote-drafts--timer nil
  "The timer telling the followers the lists of drafts that changed, or nil.")

(defun drover-remote-drafts--session (message)
  "Return the session of this host MESSAGE's :key names, or nil."
  (when-let* ((key (drover-remote--key (plist-get message :key))))
    (car (drover-remote--served key))))

(defun drover-remote-drafts--on-read (connection message reply)
  "Tell CONNECTION's peer, through REPLY, the drafts MESSAGE asks for.
With its :key, the drafts of that session, false when it has none;
with :follow, the peer is told as a list changes, in messages `drafts'."
  (when (eq (plist-get message :follow) t)
    (puthash connection t drover-remote-drafts--followers)
    (add-hook 'drover-drafts-changed-hook #'drover-remote-drafts--list-changed))
  (cond
   ((null (plist-get message :key)) (funcall reply nil))
   (t (if-let* ((session (drover-remote-drafts--session message)))
          (let ((list (drover-drafts-list-of session)))
            (funcall reply (list :list (if list (drover-remote-drafts--wire-list list) :false))))
        (funcall reply nil "no such session here")))))

(defun drover-remote-drafts--list-changed (key _number)
  "Tell the peers following this host's drafts that the list of KEY changed.
A tenth of a second later, several changes told once.  For
`drover-drafts-changed-hook'; a list of another host is that host's to
tell."
  (drover-with-reporting "remote drafts"
    (when (and (> (hash-table-count drover-remote-drafts--followers) 0)
               (not (drover-drafts--there-p key)))
      (cl-pushnew key drover-remote-drafts--changed :test #'equal)
      (unless drover-remote-drafts--timer
        (setq drover-remote-drafts--timer (run-at-time 0.1 nil #'drover-remote-drafts--tell))))))

(defun drover-remote-drafts--tell ()
  "Tell the followers the lists of drafts that changed.
A message `drafts' each: :k, the keys of the sessions showing its
conversation that this host serves, :u, when it changed last."
  (drover-with-reporting "remote drafts"
    (setq drover-remote-drafts--timer nil)
    (let ((changed (nreverse drover-remote-drafts--changed)))
      (setq drover-remote-drafts--changed nil)
      (dolist (key changed)
        (let ((sessions (vconcat (seq-keep (lambda (session)
                                             (and (drover-remote--served session)
                                                  (drover-remote-drafts--wire-key session)))
                                           (seq-take (or (copy-sequence (gethash key (drover--index-engines (drover-index))))
                                                         (and (drover-index-session key) (list key)))
                                                     8)))))
          (when (length> sessions 0)
            (let ((message (list :t "drafts" :k sessions
                                 :u (or (plist-get (drover-drafts--list key) :updated) 0))))
              (dolist (connection (hash-table-keys drover-remote-drafts--followers))
                (drover-remote--send connection message)))))))))

(defun drover-remote-drafts--allowed (peer what)
  "Return why PEER may not WHAT, acting on a draft, or nil.
Acting takes `act' access, as sending a prompt does."
  (let ((access (drover-remote--access peer)))
    (unless (drover-remote--allows-p access "send")
      (drover-remote--refuse-action peer what (format "%s has %s access" (drover-remote--label peer) access)))))

(defun drover-remote-drafts--once (state id reply perform)
  "Perform a peer's request of identifier ID once, in STATE, answering REPLY.
PERFORM is called, from a timer, with a function of the outcome, a
plist, (:failure WHY) for a refusal, which is kept for the request
asked again after its stream ended."
  (let ((known (and (stringp id) (gethash id (drover-remote--state-outcomes state)))))
    (cond
     ((not (and (stringp id) (string-match-p drover-remote--id-regexp id)))
      (funcall reply nil "no identifier"))
     ((and known (car known)) (drover-remote--new-reply reply (cdr known)))
     (known (setcdr known (cons reply (cdr known))))
     (t
      (drover-remote--begin-outcome state id reply)
      (let ((finish (lambda (outcome)
                      (let ((entry (gethash id (drover-remote--state-outcomes state))))
                        (puthash id (cons t outcome) (drover-remote--state-outcomes state))
                        (dolist (pending (cdr entry))
                          (drover-with-reporting "remote drafts"
                            (drover-remote--new-reply pending outcome)))))))
        (run-at-time 0 nil
                     (lambda ()
                       (drover-with-reporting "remote drafts"
                         (condition-case err
                             (drover-quietly
                               (funcall perform finish))
                           (error (funcall finish (list :failure (or (drover-bound-line (drover-error-message err))
                                                                     "failed")))))))))))))

(defun drover-remote-drafts--act (peer message finish)
  "Do what MESSAGE, PEER's, asks of a draft of this host, then call FINISH.
FINISH gets (:draft DRAFT), the draft as it travels, or (:failure WHY)."
  (let ((session (drover-remote-drafts--session message))
        (op (plist-get message :do))
        (number (plist-get message :n))
        (given (and (equal (plist-get message :do) "edit-to")
                    (drover-remote-drafts--decode-given (plist-get message :to)))))
    (cond
     ((null session) (funcall finish (list :failure "no such session here")))
     ((not (member op '("edit" "edit-to" "remove-file" "approve" "unapprove" "discard" "send" "editing")))
      (funcall finish (list :failure "unknown action")))
     ((not (natnump number))
      (funcall finish (list :failure "no draft named")))
     ((and (equal op "edit-to") (not given))
      (funcall finish (list :failure "where it goes, of no known shape")))
     (t
      (drover-drafts-act
       (drover-drafts--key session) number op
       (list :text (and (stringp (plist-get message :text))
                        (drover-bound-text (plist-get message :text) 4000 100000))
             :to given
             :file (drover-remote-drafts--field (plist-get message :file) 4096)
             :token (format "%s %s" (drover-remote--peer-name peer)
                            (or (drover-remote--line (plist-get message :token) 200) ""))
             :on (eq (plist-get message :on) t))
       (lambda (result)
         (drover-with-reporting "remote drafts"
           (funcall finish
                    (if (plist-get result :failure)
                        result
                      (list :draft (drover-remote-drafts--wire-draft result)))))))))))

(defun drover-remote-drafts--deliver (message id finish)
  "Send from this host the draft MESSAGE, a peer's, tells, then call FINISH.
A message alone: a plan is applied by the host whose agent made it.
FINISH gets (:link LINK :label LABEL), or (:failure WHY).  The files
it carries are written under the state directory for request ID,
checked as a prompt's are, and deleted once it went or failed."
  (let* ((kind (drover-remote-drafts--symbol (plist-get message :kd) drover-drafts-message-kinds))
         (to (and kind (drover-remote-drafts--decode-to kind (plist-get message :to))))
         (text (plist-get message :x))
         (files (let ((given (plist-get message :f)))
                  (and (vectorp given) (length> given 0)
                       (drover-remote--check-files given drover-drafts-files-count
                                                   drover-drafts-files-travel-limit)))))
    (cond
     ((not (and kind to (stringp text) (not (string-blank-p text))))
      (funcall finish (list :failure "no draft of a known shape")))
     ((stringp files) (funcall finish (list :failure (concat "its files: " files))))
     (t
      (let* ((directory (and files (drover-remote-drafts--deliver-directory id)))
             (written (and files (drover-remote-drafts--write-files directory files))))
        (if (stringp written)
            (funcall finish (list :failure written))
          (drover-drafts-deliver-here
           (list :kind kind :to to :files written
                 :text (drover-remote-drafts--decode-text kind text))
           (lambda (outcome)
             (when directory
               (ignore-errors (delete-directory directory t)))
             (funcall finish (if (plist-get outcome :failure)
                                 (list :failure (drover-bound-line (plist-get outcome :failure) 500))
                               (list :link (drover-remote-drafts--false (plist-get outcome :link))
                                     :label (drover-remote-drafts--false (plist-get outcome :label)))))))))))))

(defun drover-remote-drafts--deliver-directory (id)
  "Return the directory where the files of the draft of request ID are written.
Those left by a send Emacs stopped in, a day old, go first."
  (let ((root (expand-file-name "drafts/delivered/" drover-state-directory)))
    (when (file-directory-p root)
      (dolist (old (directory-files root t "\\`[^.]"))
        (when (< (float-time (file-attribute-modification-time (file-attributes old)))
                 (- (float-time) 86400))
          (ignore-errors (delete-directory old t)))))
    (file-name-as-directory
     (expand-file-name (if (string-match-p "\\`[A-Za-z0-9][A-Za-z0-9._-]*\\'" id) id (md5 id)) root))))

(defun drover-remote-drafts--write-files (directory files)
  "Write FILES, (NAME . BYTES) each, in DIRECTORY; return them as drafts hold them.
Or a line telling why they could not be written."
  (condition-case err
      (progn
        (make-directory directory t)
        (mapcar (lambda (file)
                  (let ((path (expand-file-name (car file) directory))
                        (coding-system-for-write 'no-conversion))
                    (write-region (cdr file) nil path nil 'silent)
                    (list :path path :name (car file) :size (length (cdr file)))))
                files))
    (error (ignore-errors (delete-directory directory t))
           (format "its files were not written: %s" (drover-error-message err)))))

;;;###autoload
(defun drover-remote-drafts-answer (state peer connection message reply)
  "Answer PEER's request MESSAGE about drafts, through REPLY.
STATE is the remote layer's, CONNECTION the one MESSAGE came by."
  (pcase (plist-get message :op)
    ("drafts" (drover-remote-drafts--on-read connection message reply))
    ((and (or "drafts-act" "draft-deliver") op)
     (if-let* ((why (drover-remote-drafts--allowed peer (if (equal op "draft-deliver") "send a draft" "act on a draft"))))
         (funcall reply nil why)
       (drover-remote-drafts--once
        state (plist-get message :id) reply
        (lambda (finish)
          (if (equal op "draft-deliver")
              (drover-remote-drafts--deliver message (plist-get message :id) finish)
            (drover-remote-drafts--act peer message finish))))))
    (_ (funcall reply nil "unknown request"))))

;;;; On the viewer

(defvar drover-remote-drafts--lists (make-hash-table :test #'equal)
  "What each host told of the drafts of its sessions, by the session's key here.
Each a plist: :list, the list as `drover-remote-drafts--decode-list'
reads it, nil for a session without drafts; :read, when it was told;
:asked, when it was asked, while not answered; :failure, why its host
did not tell it.")

(defun drover-remote-drafts--entry (key)
  "Return what the host of the session KEY told of its drafts, a plist, or nil."
  (gethash key drover-remote-drafts--lists))

(defun drover-remote-drafts--note (key &rest properties)
  "Keep PROPERTIES of what the host of the session KEY told of its drafts.
The lists read longest ago go past `drover-remote-drafts-lists-limit'."
  (let ((entry (copy-sequence (gethash key drover-remote-drafts--lists))))
    (cl-loop for (property value) on properties by #'cddr
             do (setq entry (plist-put entry property value)))
    (puthash key entry drover-remote-drafts--lists)
    (when (> (hash-table-count drover-remote-drafts--lists) drover-remote-drafts-lists-limit)
      (let ((oldest nil))
        (maphash (lambda (other entry)
                   (let ((time (or (plist-get entry :read) (plist-get entry :asked) 0)))
                     (when (and (not (equal other key)) (or (null oldest) (< time (cdr oldest))))
                       (setq oldest (cons other time)))))
                 drover-remote-drafts--lists)
        (when oldest
          (remhash (car oldest) drover-remote-drafts--lists))))
    entry))

(defun drover-remote-drafts-list (key)
  "Return the drafts its host told of the session KEY, a key here, or nil."
  (plist-get (drover-remote-drafts--entry key) :list))

(defun drover-remote-drafts--key-peer (key)
  "Return the peer owning the session KEY, a key here, or nil."
  (seq-find (lambda (peer) (eq (drover-remote--peer-backend peer) (car key)))
            (drover-remote--peers)))

(defun drover-remote-drafts--wire (key)
  "Return the owner's key of the session KEY, a key here, as it travels."
  (vector (symbol-name (cadr key)) (cddr key)))

(defun drover-remote-drafts--offset (peer)
  "Return how far PEER's clock is ahead of this host's, in seconds."
  (or (when-let* ((connection (drover-remote--peer-connection peer)))
        (spyglass-connection-clock-offset connection))
      0))

(defun drover-remote-drafts--peer-refusal (peer label &optional act)
  "Return why PEER, named LABEL, cannot be asked of drafts, a line, or nil.
With ACT, why it cannot be asked to act."
  (cond
   ((not peer) (format "%s is not a peer of this host" label))
   ((not (eq (drover-remote--peer-state peer) 'open)) (format "%s is not connected" label))
   ((drover-remote--viewer-p peer) (format "%s keeps no session" label))
   ((and act (not (drover-remote--allows-p (or (drover-remote--peer-granted peer) 'read) "send")))
    (format "%s grants this host %s access" label (or (drover-remote--peer-granted peer) "read")))))

(defun drover-remote-drafts-refusal (key &optional act)
  "Return why the drafts of the session KEY, a key here, cannot be read, or nil.
With ACT, why they cannot be acted on."
  (let ((peer (drover-remote-drafts--key-peer key)))
    (drover-remote-drafts--peer-refusal
     peer (if peer (drover-remote--label peer)
            (drover-host-label (string-remove-prefix "remote:" (symbol-name (car key)))))
     act)))

(defun drover-remote-drafts-host-refusal (host)
  "Return why a draft cannot be sent from HOST, a peer's name, or nil."
  (let ((peer (drover-remote--peer (downcase host))))
    (drover-remote-drafts--peer-refusal peer (if peer (drover-remote--label peer) host) t)))

(defun drover-remote-drafts--install (key peer reply)
  "Keep REPLY, what PEER answered of the drafts of the session KEY, and tell views."
  (drover-remote-drafts--note key :read (float-time) :asked nil :failure nil
                              :list (drover-remote-drafts--decode-list
                                     key (drover-remote--peer-name peer) (plist-get reply :list)
                                     (drover-remote-drafts--offset peer)))
  (drover-run-hook-reporting 'drover-drafts-changed-hook key nil))

(defun drover-remote-drafts-read-key (key &optional callback)
  "Ask its host for the drafts of the session KEY, a key here.
Nothing is waited for: once it answered, the drafts are kept, the views
told, and CALLBACK, if any, gets (:list LIST), or (:failure WHY).  A
host that cannot tell them now is asked once it follows this host
again (see `drover-remote-drafts-follow')."
  (if-let* ((why (drover-remote-drafts-refusal key)))
      (progn
        (unless (drover-remote-drafts--entry key)
          (drover-remote-drafts--note key :read nil))
        (when callback (funcall callback (list :failure why))))
    (let ((peer (drover-remote-drafts--key-peer key)))
      (drover-remote-drafts--note key :asked (float-time))
      (drover-remote--request
       peer (list :op "drafts" :key (drover-remote-drafts--wire key))
       (lambda (reply error)
         (drover-with-reporting "remote drafts"
           (if error
               (progn (drover-remote-drafts--note key :asked nil :failure error)
                      (when callback (funcall callback (list :failure error))))
             (drover-remote-drafts--install key peer reply)
             (when callback (funcall callback (list :list (drover-remote-drafts-list key)))))))))))

(defun drover-remote-drafts-want (key)
  "Have the drafts of the session KEY, a key here, read unless they stand read.
For a view drawing them: read when never read, not being read, and no
read failed."
  (let ((entry (drover-remote-drafts--entry key)))
    (unless (or (plist-get entry :read)
                (and (plist-get entry :asked)
                     (< (- (float-time) (plist-get entry :asked)) (+ drover-remote-request-timeout 10)))
                (plist-get entry :failure))
      (drover-remote-drafts-read-key key))))

(defun drover-remote-drafts--token (token)
  "Return TOKEN, naming who edits a draft here, as a line that travels."
  (drover-bound-line (format "%s %s" drover-host (if (stringp token) token (prin1-to-string token))) 200))

(defun drover-remote-drafts-act (key number op arguments callback)
  "Have the host of the session KEY, a key here, do OP to its draft NUMBER.
As `drover-drafts-act' does: ARGUMENTS and CALLBACK are as it takes
them.  What the host kept shows once it answered."
  (if-let* ((why (drover-remote-drafts-refusal key t)))
      (funcall callback (list :failure why))
    (let ((peer (drover-remote-drafts--key-peer key)))
      (drover-remote--request
       peer (append (list :op "drafts-act" :id (drover-remote--action-id peer)
                          :key (drover-remote-drafts--wire key) :do op)
                    (and number (list :n number))
                    (and (plist-get arguments :text) (list :text (plist-get arguments :text)))
                    (and (plist-get arguments :to) (list :to (drover-remote-drafts--wire-given (plist-get arguments :to))))
                    (and (plist-get arguments :file) (list :file (plist-get arguments :file)))
                    (and (plist-member arguments :token)
                         (list :token (drover-remote-drafts--token (plist-get arguments :token))
                               :on (if (plist-get arguments :on) t :false))))
       (lambda (reply error)
         (drover-with-reporting "remote drafts"
           (if error
               (funcall callback (list :failure error))
             (let ((draft (drover-remote-drafts--decode-draft (plist-get reply :draft)
                                                              (drover-remote-drafts--offset peer)))
                   (list (drover-remote-drafts-list key)))
               (if (not (and draft list))
                   (drover-remote-drafts-read-key key)
                 (plist-put list :drafts (mapcar (lambda (each)
                                                   (if (eql (plist-get each :id) (plist-get draft :id)) draft each))
                                                 (plist-get list :drafts)))
                 (drover-run-hook-reporting 'drover-drafts-changed-hook key (plist-get draft :id)))
               (funcall callback (or draft (list :failure "it told a draft of no known shape")))))))
       (+ (float-time) (if (equal op "send") 180 drover-remote-request-timeout))))))

(defun drover-remote-drafts--encode-files (draft)
  "Return the files DRAFT carries as they travel to the host sending it.
A vector of [NAME BASE64], NAME of one component, distinct, as a
prompt's files travel (see `drover-remote--check-files')."
  (let ((names nil))
    (vconcat
     (mapcar (lambda (file)
               (let ((name (drover-remote--attachment-name (plist-get file :name) names)))
                 (push name names)
                 (vector name (base64-encode-string
                               (with-temp-buffer
                                 (set-buffer-multibyte nil)
                                 (insert-file-contents-literally (plist-get file :path))
                                 (buffer-string))
                               t))))
             (plist-get draft :files)))))

(defun drover-remote-drafts-deliver (host draft callback)
  "Have HOST, a peer, send DRAFT from there, then call CALLBACK.
CALLBACK gets how it went, as the senders of `drover-drafts-senders'
call theirs; a host that cannot be asked is a failure, said why.  The
files DRAFT carries travel with it, read here."
  (if-let* ((why (drover-remote-drafts-host-refusal host)))
      (funcall callback (list :failure (format "it goes from %s: %s" host why)))
    (let ((peer (drover-remote--peer (downcase host)))
          (files (condition-case err
                     (drover-remote-drafts--encode-files draft)
                   (error (format "its files were not read: %s" (drover-error-message err))))))
      (if (stringp files)
          (funcall callback (list :failure files))
        (drover-remote--request
         peer (append (list :op "draft-deliver" :id (drover-remote--action-id peer)
                            :kd (symbol-name (plist-get draft :kind)) :to (drover-remote-drafts--wire-to draft)
                            :x (plist-get draft :text))
                      (and (length> files 0) (list :f files)))
         (lambda (reply error)
           (drover-with-reporting "remote drafts"
             (funcall callback
                      (if error
                          (list :failure (format "%s: %s" (drover-remote--label peer) error))
                        (list :link (drover-remote-drafts--field (plist-get reply :link))
                              :label (or (drover-remote-drafts--field (plist-get reply :label) 300)
                                         (format "sent from %s" (drover-remote--label peer))))))))
         (+ (float-time) 180))))))

;;;###autoload
(defun drover-remote-drafts-follow (peer)
  "Follow PEER's drafts: each change of a list is told.
As PEER grants this host access on the connection kept with it.  The
lists of its sessions held here are read again at once."
  (let ((backend (drover-remote--backend-name (drover-remote--peer-name peer))))
    (maphash (lambda (key _entry)
               (when (eq (car key) backend)
                 (drover-remote-drafts-read-key key)))
             drover-remote-drafts--lists))
  (drover-remote--request peer (list :op "drafts" :follow t) #'ignore nil t))

;;;###autoload
(defun drover-remote-drafts-on-message (peer message)
  "Take MESSAGE, PEER's `drafts' message: the drafts of a session changed.
Its :k names the sessions showing them; those held here are read again."
  (let ((name (drover-remote--peer-name peer))
        (sessions (plist-get message :k)))
    (when (vectorp sessions)
      (seq-doseq (wire (seq-take sessions 8))
        (when-let* ((there (drover-remote--key wire))
                    (key (drover-remote-session-key name there))
                    ((drover-remote-drafts--entry key)))
          (drover-remote-drafts-read-key key))))))

(defun drover-remote-drafts-unload-function ()
  "Stop telling peers of this host's drafts."
  (remove-hook 'drover-drafts-changed-hook #'drover-remote-drafts--list-changed)
  (when (timerp drover-remote-drafts--timer)
    (cancel-timer drover-remote-drafts--timer))
  (setq drover-remote-drafts--timer nil
        drover-remote-drafts--changed nil)
  nil)

(provide 'drover-remote-drafts)
;;; drover-remote-drafts.el ends here
