;;; drover-remote-automations.el --- The automations of other hosts' services  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: tools, calendar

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

;; A host's agent services run automations of their own (see
;; `drover-automations'), which that host alone reaches: its drover
;; reads them from its services and acts on them there.  This file has
;; the owner tell them and act on them for its peers, and the viewer
;; read each peer's, for the list of scheduled prompts to show them
;; beside this host's, and act on one through its host.
;;
;; The owner, telling the capability `automations', answers the request
;; `automations' with those of its services, read anew unless just
;; read, each with the first characters of what it runs; and the
;; request `automation', which reads one whole (`get'), pauses,
;; resumes or runs it (`pause', `resume', `run', for a peer of act
;; access), deletes it or replaces it with one changed (`delete',
;; `replace', for a peer of full access, as what deletes).
;;
;; A service tells no change of an automation, so there is nothing for
;; the owner to follow, and it keeps nothing for its peers: the viewer
;; asks again while it shows them, as it reads its own (see
;; `drover-automations-watch').  It tells the owner what it holds, a
;; token of the owner's, and is answered that nothing changed rather
;; than the same automations again.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)
(require 'drover-links)
(require 'drover-remote)
(require 'drover-automations)
(require 'drover-remote-schedule)

(declare-function spyglass-connection-live-p "ext:spyglass-conn" (connection))

(defconst drover-remote-automations-limit 300
  "Automations at most a host tells its peers, the first its services tell.")

(defconst drover-remote-automations-text 2000
  "Characters at most of what an automation runs, told among the others.
A peer showing or editing one asks for it whole.")

;;;; On the owner

(defun drover-remote-automations--wire (view &optional whole)
  "Return the automation of VIEW as it travels to peers.
VIEW is as `drover-automations-view' describes it, of this host.  What
it runs is cut to `drover-remote-automations-text' characters, unless
WHOLE."
  (let* ((automation (plist-get view :automation))
         (trigger (plist-get automation :trigger))
         (action (plist-get automation :action))
         (text (or (plist-get action :text) ""))
         (value (lambda (key) (or (drover-remote--plain (plist-get automation key)) :false)))
         (time (lambda (key) (or (drover-remote--number (plist-get automation key)) :false))))
    (list :id (plist-get automation :id)
          :n (plist-get automation :name)
          :st (symbol-name (plist-get automation :status))
          :tr (list :y (symbol-name (plist-get trigger :type))
                    :v (plist-get trigger :value)
                    :tz (or (plist-get trigger :zone) :false))
          :z (funcall value :zone)
          :a (list :y (symbol-name (plist-get action :type))
                   :x (if whole text (string-limit text drover-remote-automations-text))
                   :xn (plist-get action :length)
                   :to (or (plist-get action :to) :false)
                   :ar (or (plist-get action :args) :false))
          :k (if-let* ((key (plist-get view :key))
                       (id (drover-remote--wire-id (cdr key))))
                 (vector (symbol-name (car key)) id)
               :false)
          :ln (or (drover-remote--plain (plist-get view :link)) :false)
          :ti (or (drover-remote--plain (plist-get view :title)) "")
          :d (funcall value :directory)
          :svc (funcall value :service)
          :nx (funcall time :next)
          :ex (funcall time :expires)
          :lr (funcall time :last)
          :c (funcall time :created)
          :u (funcall time :updated)
          :r (plist-get automation :runs)
          :oc (if-let* ((outcome (plist-get automation :outcome))) (symbol-name outcome) :false)
          :out (funcall value :output)
          :kept (funcall value :state))))

(defun drover-remote-automations--on-list (message reply)
  "Tell a peer, through REPLY, the automations this host's services keep.
Read anew unless just read.  With MESSAGE's :have, the token this host
answered them with before, the answer says so when they are the same,
rather than tell them again."
  (drover-automations-read-fresh
   (lambda (automations failure)
     (if (and failure (null automations))
         (funcall reply nil failure)
       (let* ((wire (vconcat (mapcar (lambda (automation)
                                       (drover-remote-automations--wire (drover-automations-view automation)))
                                     (seq-take automations drover-remote-automations-limit))))
              (token (md5 (prin1-to-string wire))))
         (funcall reply (append (if (equal (plist-get message :have) token)
                                    (list :same t)
                                  (list :au wire))
                                (list :v token)
                                (and failure (list :er failure)))))))))

(defun drover-remote-automations--changes (message)
  "Return the changes MESSAGE, a request to replace an automation, tells.
As the `replace' of `drover-automations-ask' takes them: :name, of :n;
:trigger, of :tr, {y, its type, v, its value, tz, its zone or false};
:text, of :x, what it runs; and :expires, of :ex when given, a time as
the service reads one, or false for never.  A string tells what does
not fit."
  (let* ((name (drover-remote--line (plist-get message :n)))
         (trigger (plist-get message :tr))
         (trigger (and (consp trigger) (keywordp (car trigger)) trigger))
         (type (car (memq (drover-remote--symbol (plist-get trigger :y)) '(at every cron))))
         (value (drover-remote--line (plist-get trigger :v)))
         (zone (drover-remote--line (plist-get trigger :tz) 100))
         (text (plist-get message :x))
         (expires (plist-get message :ex)))
    (cond
     ((not name) "no name")
     ((not (and type value)) "no trigger at a time, every interval or on a cron")
     ((not (and (stringp text) (not (string-blank-p text)) (<= (length text) drover-remote-prompt-limit)))
      "nothing to run, or too long")
     ((not (or (not (plist-member message :ex)) (eq expires :false) (drover-remote--line expires 100)))
      "an end of no known shape")
     (t (append (list :name name
                      :trigger (list :type type :value value :zone zone)
                      :text (substring-no-properties text))
                (and (plist-member message :ex)
                     (list :expires (drover-remote--line expires 100))))))))

(defun drover-remote-automations--on-act (peer message reply)
  "Act for PEER on the automation MESSAGE names, answering through REPLY.
MESSAGE's :id names it, :do what to do: \"get\" tells it whole;
\"pause\", \"resume\" and \"run\" take act access; \"delete\" and
\"replace\" full access, as what deletes, a replacement with its
changes (see `drover-remote-automations--changes').  REPLY gets the
automation as it is then, :au, false once deleted, and :note, what did
not follow."
  (let* ((id (plist-get message :id))
         (action (car (member (plist-get message :do) '("get" "pause" "resume" "run" "delete" "replace"))))
         (level (pcase action
                  ("get" nil)
                  ((or "delete" "replace") "delete")
                  (_ "send")))
         (phrase (format "%s an automation" action))
         (changes (and (equal action "replace") (drover-remote-automations--changes message))))
    (cond
     ((not action) (funcall reply nil "no such action on an automation"))
     ((not (and (stringp id) (not (string-empty-p id)) (length< id 200)))
      (funcall reply nil "no automation named"))
     ((and level (not (drover-remote--allows-p (drover-remote--access peer) level)))
      (funcall reply nil (drover-remote--refuse-action
                          peer phrase (format "%s has %s access" (drover-remote--label peer)
                                              (drover-remote--access peer)))))
     ((stringp changes)
      (funcall reply nil (drover-remote--refuse-action peer phrase changes)))
     (t
      (drover-automations-read-fresh
       (lambda (automations _failure)
         (let ((automation (seq-find (lambda (automation) (equal (plist-get automation :id) id))
                                     automations)))
           (cond
            ((not automation) (funcall reply nil "no such automation here"))
            ((equal action "get")
             (funcall reply (list :au (drover-remote-automations--wire (drover-automations-view automation) t))))
            (t
             (drover-automations-ask
              (drover-automations-view automation) (intern action) changes
              (lambda (view note)
                (drover-remote--event peer 'automation "asked to %s: %s" phrase
                                      (or (drover-bound-line (plist-get automation :name) 80) id))
                (funcall reply (append (list :au (if view (drover-remote-automations--wire view t) :false))
                                       (and note (list :note note)))))
              (lambda (why)
                (funcall reply nil why))))))))))))

;;;###autoload
(defun drover-remote-automations-answer (peer message reply)
  "Answer PEER's request MESSAGE about this host's automations, through REPLY."
  (pcase (plist-get message :op)
    ("automations" (drover-remote-automations--on-list message reply))
    ("automation" (drover-remote-automations--on-act peer message reply))
    (_ (funcall reply nil "unknown request"))))

;;;; On the viewer

(defvar drover-remote-automations--peers (make-hash-table :test #'equal)
  "What each peer told of its automations last, by its name.
A plist of :token, the peer's, naming what it told; :views, its
automations as `drover-remote-automations--decode' reads them; :failure,
why it told none when asked last, a line; and :asked, when a request
went that is not answered yet.")

(defun drover-remote-automations--decode (name data offset)
"Return DATA, an automation the peer NAME told, as lists show it, or nil.
In the shape of `drover-automations-view': its :host NAME, :key the key
here of the session that created it, :link its conversation's, naming
NAME; its times are moved OFFSET seconds, NAME's clock being that far
ahead."
(when (and (consp data) (keywordp (car data)))
  (let* ((trigger (plist-get data :tr))
         (trigger (and (consp trigger) (keywordp (car trigger)) trigger))
         (action (plist-get data :a))
         (action (and (consp action) (keywordp (car action)) action))
         (key (drover-remote--key (plist-get data :k)))
         (time (lambda (wire) (drover-remote--time (plist-get data wire) offset)))
         (automation
          (drover-automations-checked
           nil
           (list :id (plist-get data :id)
                 :service (plist-get data :svc)
                 :name (plist-get data :n)
                 :status (plist-get data :st)
                 :trigger (list :type (plist-get trigger :y) :value (plist-get trigger :v)
                                :zone (plist-get trigger :tz))
                 :zone (plist-get data :z)
                 :action (list :type (plist-get action :y) :text (plist-get action :x)
                               :length (drover-remote--count (plist-get action :xn))
                               :to (plist-get action :to) :args (plist-get action :ar))
                 :directory (plist-get data :d)
                 :next (funcall time :nx) :expires (funcall time :ex) :last (funcall time :lr)
                 :created (funcall time :c) :updated (funcall time :u)
                 :runs (drover-remote--count (plist-get data :r))
                 :outcome (plist-get data :oc)
                 :output (plist-get data :out)
                 :state (plist-get data :kept)))))
    (when automation
      (let ((text (plist-get (plist-get automation :action) :text)))
        (list :host name
              :id (plist-get automation :id)
              :automation automation
              :key (and key (drover-remote-session-key name key))
              :link (drover-remote-schedule--link name (drover-remote--line (plist-get data :ln) 300))
              :title (or (drover-remote--line (plist-get data :ti)) "")
              :prompt text
              :length (plist-get (plist-get automation :action) :length)
              :status (plist-get automation :status)
              :created (plist-get automation :created)
              :sent (plist-get automation :last)
              :next (and (eq (plist-get automation :status) 'active) (plist-get automation :next))))))))

(defun drover-remote-automations--offset (peer)
  "Return how far PEER's clock is ahead of this host's, in seconds."
  (drover-remote-schedule--offset peer))

(defun drover-remote-automations--put (name &rest properties)
  "Set PROPERTIES in what the peer NAME told of its automations.
Run `drover-automations-changed-hook' when its automations, or why it
told none, changed."
  (let* ((held (gethash name drover-remote-automations--peers))
         (new (copy-sequence held)))
    (cl-loop for (key value) on properties by #'cddr
             do (setq new (plist-put new key value)))
    (puthash name new drover-remote-automations--peers)
    (unless (and (equal (plist-get new :views) (plist-get held :views))
                 (equal (plist-get new :failure) (plist-get held :failure)))
      (drover-run-hook-reporting 'drover-automations-changed-hook))))

(defun drover-remote-automations--keep (name id view)
  "Keep VIEW in place of the automation ID the peer NAME told.
The automation goes when VIEW is nil.  VIEW of another identifier, a
replacement, comes after the others.  The peer is asked anew next: what
it told is no longer what is held."
  (let* ((views (plist-get (gethash name drover-remote-automations--peers) :views))
         (kept (seq-remove (lambda (other) (equal (plist-get other :id) id)) views)))
    (drover-remote-automations--put
     name :token nil
     :views (cond ((not view) kept)
                  ((equal (plist-get view :id) id)
                   (mapcar (lambda (other) (if (equal (plist-get other :id) id) view other)) views))
                  (t (append kept (list view)))))))

(defun drover-remote-automations--tells-p (peer)
  "Return non-nil when PEER tells this host its automations now."
  (and (eq (drover-remote--peer-state peer) 'open)
       (not (drover-remote--viewer-p peer))
       (drover-remote--capable-p peer "automations")
       (not (eq (drover-remote--peer-granted peer) 'none))))

;;;###autoload
(defun drover-remote-automations-refresh (&optional told)
  "Ask every connected peer telling automations for its own, anew.
Nothing is waited for: `drover-automations-changed-hook' runs as those
of a peer turn out changed.  A peer asked and not answered yet is not
asked again.  With TOLD, as a command asks, the echo area tells why a
peer told none."
  (dolist (peer (drover-remote--peers))
    (when (drover-remote-automations--tells-p peer)
      (let* ((name (drover-remote--peer-name peer))
             (held (gethash name drover-remote-automations--peers))
             (asked (plist-get held :asked))
             (offset (drover-remote-automations--offset peer)))
        (unless (and asked (< (- (float-time) asked) drover-remote-request-timeout))
          (drover-remote-automations--put name :asked (float-time))
          (drover-remote--request
           peer (append (list :op "automations")
                        (and (plist-get held :token) (list :have (plist-get held :token))))
           (lambda (reply error)
             (drover-with-reporting "remote automations"
               (cond
                (error
                 (drover-remote-automations--put name :asked nil :failure error)
                 (when told
                   (drover-message "%s told no automations: %s" (drover-remote--label peer) error)))
                ((eq (plist-get reply :same) t)
                 (drover-remote-automations--put
                  name :asked nil :failure (drover-remote--line (plist-get reply :er))))
                ((vectorp (plist-get reply :au))
                 (drover-remote-automations--put
                  name :asked nil :failure (drover-remote--line (plist-get reply :er))
                  :token (drover-remote--line (plist-get reply :v) 64)
                  :views (seq-keep (lambda (data) (drover-remote-automations--decode name data offset))
                                   (seq-take (plist-get reply :au) drover-remote-automations-limit))))
                (t (drover-remote-automations--put name :asked nil :failure "it told no automations")))
               ;; Those it told before stay: why they are not read anew.
               (when-let* ((told)
                           ((not error))
                           (failure (plist-get (gethash name drover-remote-automations--peers) :failure)))
                 (drover-message "%s read no automations: %s" (drover-remote--label peer) failure))))
           nil t))))))

(defun drover-remote-automations--state-changed (peer _state)
  "Draw the automations again as PEER comes or goes.
Lists tell whether the host of PEER's automations is connected.  For
`drover-remote-state-functions'."
  (when (plist-get (gethash (drover-remote--peer-name peer) drover-remote-automations--peers) :views)
    (drover-run-hook-reporting 'drover-automations-changed-hook)))

(add-hook 'drover-remote-state-functions #'drover-remote-automations--state-changed)

;;;###autoload
(defun drover-remote-automations-views ()
  "Return the automations the peers' services keep, as they told them last.
In the shape of `drover-automations-view', by peer in the order
configured; those of a peer not connected carry :stale, when it was
last heard from."
  (let ((views nil))
    (dolist (peer (drover-remote--peers))
      (let ((stale (unless (eq (drover-remote--peer-state peer) 'open)
                     (or (drover-remote--peer-heard peer) 0))))
        (dolist (view (plist-get (gethash (drover-remote--peer-name peer) drover-remote-automations--peers)
                                 :views))
          (push (if stale (append (list :stale stale) view) view) views))))
    (nreverse views)))

;;;###autoload
(defun drover-remote-automations-failures ()
  "Return why the connected peers told no automations last, a list of lines.
Each names its peer; a peer not connected is told by its rows."
  (let ((failures nil))
    (dolist (peer (drover-remote--peers))
      (when-let* (((eq (drover-remote--peer-state peer) 'open))
                  (failure (plist-get (gethash (drover-remote--peer-name peer) drover-remote-automations--peers)
                                      :failure)))
        (push (format "%s: %s" (drover-remote--label peer) failure) failures)))
    (nreverse failures)))

;;;###autoload
(defun drover-remote-automations-refusal (view action)
  "Return why the host of VIEW, a peer's automation, takes no ACTION on it now.
A line, or nil when it does.  ACTION is as `drover-automations-ask'
takes it, or `get': pausing, resuming and running take act access,
deleting and replacing full access."
  (let* ((name (plist-get view :host))
         (peer (drover-remote--peer name))
         (level (pcase action
                  ('get nil)
                  ((or 'delete 'replace) "delete")
                  (_ "send"))))
    (cond
     ((not peer) (format "%s is not a peer" name))
     ((not (eq (drover-remote--peer-state peer) 'open))
      (format "%s is not connected" (drover-remote--label peer)))
     ((not (drover-remote--capable-p peer "automations"))
      (format "%s runs an older drover, which tells no automations: update it" (drover-remote--label peer)))
     ((and level (not (drover-remote--allows-p (or (drover-remote--peer-granted peer) 'read) level)))
      (format "%s grants this host %s access" (drover-remote--label peer)
              (or (drover-remote--peer-granted peer) "read"))))))

(defun drover-remote-automations--wire-changes (changes)
  "Return CHANGES, of a replacement, as they travel in its request.
CHANGES are as the `replace' of `drover-automations-ask' takes them."
  (let ((trigger (plist-get changes :trigger)))
    (append (list :n (plist-get changes :name)
                  :tr (list :y (symbol-name (plist-get trigger :type))
                            :v (plist-get trigger :value)
                            :tz (or (plist-get trigger :zone) :false))
                  :x (substring-no-properties (plist-get changes :text)))
            (and (plist-member changes :expires)
                 (list :ex (or (plist-get changes :expires) :false))))))

;;;###autoload
(defun drover-remote-automations-ask (view action arguments then else)
  "Have the host of VIEW, a peer's automation, do ACTION on it.
ACTION, ARGUMENTS, THEN and ELSE are as `drover-automations-ask' takes
them.  Nothing is waited for, and the request is asked once: one whose
stream ended before its answer may have been done."
  (if-let* ((why (drover-remote-automations-refusal view action)))
      (funcall else why)
    (let* ((name (plist-get view :host))
           (peer (drover-remote--peer name))
           (id (plist-get view :id))
           (offset (drover-remote-automations--offset peer)))
      (drover-remote--request
       peer (append (list :op "automation" :id id :do (symbol-name action))
                    (and (eq action 'replace) (drover-remote-automations--wire-changes arguments)))
       (lambda (reply error)
         (drover-with-reporting "remote automation"
           (if error
               (funcall else error)
             (let ((new (drover-remote-automations--decode name (plist-get reply :au) offset)))
               (if (and (not new) (not (eq action 'delete)))
                   (funcall else (format "%s told no automation" (drover-remote--label peer)))
                 (drover-remote-automations--keep name id new)
                 (funcall then new (drover-remote--line (plist-get reply :note))))))))
       (+ (float-time) drover-remote-request-timeout) t))))

;;;###autoload
(defun drover-remote-automations-whole (view)
  "Return VIEW, a peer's automation, as its host tells it whole, waited for.
For a command showing or editing it: signal a `user-error' telling why
it was not told."
  (when-let* ((why (drover-remote-automations-refusal view 'get)))
    (user-error "%s" why))
  (let* ((name (plist-get view :host))
         (peer (drover-remote--peer name)))
    (pcase-let ((`(,reply ,error)
                 (drover-remote--wait peer (list :op "automation" :id (plist-get view :id) :do "get")
                                      drover-remote-request-timeout)))
      (when error
        (user-error "%s: %s" (drover-remote--label peer) error))
      (or (drover-remote-automations--decode name (plist-get reply :au)
                                             (drover-remote-automations--offset peer))
          (user-error "%s told no automation" (drover-remote--label peer))))))

;;;###autoload
(defun drover-remote-automations-later (callback &optional seconds)
  "Ask every peer the automations of its services, and call CALLBACK once told.
Nothing is waited for: CALLBACK gets, once, a list of plists, one by
peer, of :host, its name, :label, and :automations, as
`drover-remote-automations-views' gives them, or :failure, why it told
none.  A peer has SECONDS, by default `drover-remote-request-timeout',
to answer.  Return a function stopping the asking, after which CALLBACK
is not called."
  (drover-remote-schedule-gather
   (list :op "automations") "automations" "it runs an older drover, which tells no automations"
   :automations
   (lambda (name reply offset)
     (if (vectorp (plist-get reply :au))
         (seq-keep (lambda (data) (drover-remote-automations--decode name data offset))
                   (seq-take (plist-get reply :au) drover-remote-automations-limit))
       "it told no automations"))
   callback seconds))

(defun drover-remote-automations-unload-function ()
  "Stop drawing the automations as peers come and go, before unloading."
  (remove-hook 'drover-remote-state-functions #'drover-remote-automations--state-changed)
  nil)

(provide 'drover-remote-automations)
;;; drover-remote-automations.el ends here
