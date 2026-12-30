;;; drover-remote-schedule.el --- Prompts scheduled for the sessions of other hosts  -*- lexical-binding: t; -*-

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

;; A prompt scheduled for a session goes to the queue of the host owning
;; it (see `drover-schedule'): that host delivers it through its own
;; front ends, out of every window, its time read on its clock, its
;; events its own.  This file has the owner keep the prompts its peers
;; schedule and tell its queue, and the viewer schedule there, follow
;; each peer's queue and act on it, as on this host's own.
;;
;; The owner answers the requests of its peers telling the capability
;; `jobs': `jobs', its queue, followed as it changes with :follow, in
;; messages `jobs'; `triggers', the events a prompt may wait for there;
;; `schedule', `unschedule' and `retry'.  Telling `jobs-fire', it takes
;; `fire' too: an event shared between hosts happened on the peer (see
;; :shared of `drover-schedule-define-trigger'), and the prompts waiting
;; for it there are released.  Telling `handoff-lines', it replaces the
;; lines /handoff of a prompt scheduled asking it, as the prompt goes;
;; telling `jobs-handoff', it tells the sessions such a prompt quotes,
;; which the request names with their pieces, once the prompt went, as
;; it tells those its own user's prompt quotes (see `drover-handoff').
;; Telling `jobs-chain', it schedules the prompts a request names to
;; follow the one asked, each once the turn the one before it starts
;; ended (:then, see `drover-schedule-add-followers').  Telling
;; `received', it tells whether a conversation of its own got a prompt a
;; peer's queue may have sent it.
;;
;; The viewer follows the queue of each peer telling `jobs' as the peer
;; grants it access, and gives `drover-schedule-list' the prompts told,
;; in the shape of `drover-schedule-view'.  What its user schedules for
;; a session there is read as here and sent (`drover-schedule-enqueue'),
;; cancelled and retried there.  It asks here for the shared events the
;; peers' prompts wait for, and tells the peer once one happened.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)
(require 'drover-links)
(require 'drover-remote)
(require 'drover-schedule)

(declare-function spyglass-connection-clock-offset "ext:spyglass-conn" (connection))
(declare-function spyglass-connection-live-p "ext:spyglass-conn" (connection))

(defvar drover-remote-handoff-piece-limit)
(defvar drover-items-work-through-prompts)

(defconst drover-remote-schedule-limit 200
  "Scheduled prompts at most a host tells its peers, the newest.")

(defconst drover-remote-schedule-events-limit 32
  "Events at most a host tells its peers a prompt may wait for.")

(defconst drover-remote-schedule-tell-limit 20
  "Sessions at most a prompt a peer schedules has told once it went.
Those it quotes, each with its piece: a request naming more is refused,
none left out.")

(defconst drover-remote-schedule--clock-margin 2
  "Seconds before a prompt began to be sent what its host got counts from.
The clocks of two hosts are known to agree within less.")

(defconst drover-remote-schedule-wait 5
  "Seconds a command waits for a peer to tell the events of its queue.")

;;;; On the owner

(defvar drover-remote-schedule--followers (make-hash-table :test #'eq :weakness 'key)
  "Connections whose peers follow this host's queue of scheduled prompts.")

(defvar drover-remote-schedule--timer nil
  "Timer telling the followers the queue changed, coalescing its changes.")

(defun drover-remote-schedule--wire-options (options)
  "Return OPTIONS, the agent, model and effort of a prompt, as they travel.
As {a, m [PROVIDER-or-false, ID], v}, each false when not chosen."
  (let ((model (plist-get options :model))
        (variant (plist-get options :variant))
        (agent (plist-get options :agent)))
    (list :a (if (and (stringp agent) (not (string-empty-p agent)))
                 (substring-no-properties (drover-bound-line agent 200))
               :false)
          :m (if (and (drover-model-p model) (drover-model-id model))
                 (vector (or (drover-model-provider-id model) :false)
                         (substring-no-properties (drover-model-id model)))
               :false)
          :v (if (and variant (symbolp variant)) (symbol-name variant) :false))))

(defun drover-remote-schedule--sessions ()
  "Return this host's sessions by backend and conversation, a hash table.
Keyed by (BACKEND ENGINE . ID), as a scheduled prompt names its session."
  (let ((sessions (make-hash-table :test #'equal)))
    (dolist (session (drover-index-sessions))
      (when-let* ((key (drover-session-engine-key session)))
        (puthash (cons (drover-session-backend session) key) session sessions)))
    sessions))

(defun drover-remote-schedule--wire-job (job &optional sessions)
  "Return the scheduled prompt JOB as it travels to peers.
SESSIONS are this host's, as `drover-remote-schedule--sessions' returns
them, found anew when nil."
  (let* ((view (drover-schedule-view job))
         (key (ignore-errors (drover-schedule--key job)))
         (record (and key (gethash (cons (plist-get job :backend) key)
                                   (or sessions (drover-remote-schedule--sessions)))))
         (prompt (plist-get view :prompt)))
    (append
     (list :id (plist-get view :id)
           :k (if-let* ((record) (id (drover-remote--wire-id (drover-session-id record))))
                  (vector (symbol-name (drover-session-backend record)) id)
                :false)
           :ln (or (drover-remote--plain (plist-get view :link)) :false)
           :ti (or (drover-bound-line (plist-get view :title)) "")
           :p (string-limit prompt 2000)
           :pn (plist-get view :length)
           :o (drover-remote-schedule--wire-options (plist-get job :options))
           :w (cond ((plist-get view :next)
                     (append (list :at (plist-get view :next))
                             (and (plist-get view :every) (list :ev (plist-get view :every)))))
                    ((plist-get view :turn)
                     (append (list :turn t)
                             (and (plist-get view :follows)
                                  (list :fo (drover-bound-line (plist-get view :follows) 200)))))
                    (t (append (list :after (plist-get view :after) :tr (or (plist-get view :trigger) ""))
                               (and (plist-get view :each) (list :ea t))
                               (and (plist-get view :argument) (list :ar (plist-get view :argument)))
                               (and (stringp (plist-get view :value))
                                    (list :av (drover-bound-line (plist-get view :value) 2000))))))
           :st (symbol-name (plist-get view :status))
           :er (or (drover-remote--plain (plist-get view :error)) :false)
           :c (or (drover-remote--number (plist-get view :created)) :false)
           :sa (or (drover-remote--number (plist-get view :sent)) :false)
           :by (or (plist-get view :by) :false))
     (and (> (plist-get view :fired) 0) (list :fi (plist-get view :fired)))
     (and (> (plist-get view :skipped) 0) (list :sk (plist-get view :skipped))))))

(defun drover-remote-schedule--wire-jobs ()
  "Return this host's scheduled prompts as they travel, the newest first."
  (let ((sessions (drover-remote-schedule--sessions)))
    (vconcat (mapcar (lambda (job) (drover-remote-schedule--wire-job job sessions))
                     (seq-take (sort (drover-schedule--jobs) :key (lambda (job) (or (plist-get job :created) 0)) :reverse t)
                               drover-remote-schedule-limit)))))

(defun drover-remote-schedule--on-jobs (connection message reply)
  "Tell CONNECTION's peer, through REPLY, this host's scheduled prompts.
With MESSAGE's :follow, the peer is told them again as they change, in
`jobs' messages."
  (condition-case err
      (progn
        (drover-schedule-load)
        (when (eq (plist-get message :follow) t)
          (puthash connection t drover-remote-schedule--followers)
          (add-hook 'drover-schedule-changed-hook #'drover-remote-schedule--changed))
        (funcall reply (list :jobs (drover-remote-schedule--wire-jobs))))
    (error (funcall reply nil (drover-error-message err)))))

(defun drover-remote-schedule--changed ()
  "Tell the peers following the queue it changed, half a second later.
For `drover-schedule-changed-hook'."
  (drover-with-reporting "remote jobs"
    (unless drover-remote-schedule--timer
      (setq drover-remote-schedule--timer
            (run-at-time 0.5 nil
                         (lambda ()
                           (drover-with-reporting "remote jobs"
                             (setq drover-remote-schedule--timer nil)
                             (when (> (hash-table-count drover-remote-schedule--followers) 0)
                               (let ((jobs (drover-remote-schedule--wire-jobs)))
                                 (dolist (connection (hash-table-keys drover-remote-schedule--followers))
                                   (if (spyglass-connection-live-p connection)
                                       (drover-remote--send connection (list :t "jobs" :jobs jobs))
                                     (remhash connection drover-remote-schedule--followers))))))))))))

(defun drover-remote-schedule--on-triggers (reply)
  "Tell a peer, through REPLY, the events a prompt may wait for here."
  (funcall reply (list :tr (vconcat (mapcar (lambda (trigger)
                                              (list :n (symbol-name (car trigger))
                                                    :l (or (drover-bound-line (format "%s" (cdr trigger)) 80) "")))
                                            (seq-take (drover-schedule-triggers) drover-remote-schedule-events-limit))))))

(defun drover-remote-schedule--refused (peer action reply)
  "Return non-nil, REPLY told why, when PEER may not ACTION, a line, here.
Scheduling, cancelling, retrying and telling events take `act' access."
  (unless (drover-remote--allows-p (drover-remote--access peer) "send")
    (funcall reply nil (drover-remote--refuse-action peer action
                                                     (format "%s has %s access" (drover-remote--label peer)
                                                             (drover-remote--access peer))))
    t))

(defun drover-remote-schedule--told (record value)
  "Return the sessions VALUE names, told once a prompt for RECORD went.
VALUE is the :tell of a request `schedule', what a peer sent: a vector
of the sessions its prompt quotes, each {key, the session's key on its
host; host, the name of the host that runs it, false or none for one
of this host; piece, the text quoted from it}, as the request `handoff'
names a session and its piece.  Returned as a prompt scheduled keeps
them (see `drover-handoff-scheduled-sources'): plists of :conversation
and :piece, a session named twice once, its pieces joined, and RECORD
itself, where the prompt goes, left out, as quoting it hands nothing
over.  A string tells why VALUE does not fit: not a vector, more than
`drover-remote-schedule-tell-limit' sessions, an entry of no known
shape, or a session this host does not list, whose conversation it
could not name; nothing is then scheduled.  A piece is cut to
`drover-remote-handoff-piece-limit' characters, as one that travels."
  (cond
   ((memq value '(nil :false)) nil)
   ((not (vectorp value)) "sessions to tell of no known shape")
   ((length> value drover-remote-schedule-tell-limit)
    (format "more than %d sessions to tell" drover-remote-schedule-tell-limit))
   (t
    (require 'drover-remote-handoff)
    (let ((target (drover-links-conversation record))
          (sources nil))
      (catch 'refused
        (seq-doseq (entry value)
          (let* ((entry (and (consp entry) (keywordp (car entry)) entry))
                 (key (drover-remote--key (plist-get entry :key)))
                 (host (plist-get entry :host))
                 (named (and (stringp host) (string-match-p drover-remote--name-regexp host)))
                 (here (or (memq host '(nil :false)) (and named (drover-host-local-p host))))
                 (owner (and named (not here) (drover-remote--find-peer host)))
                 (piece (plist-get entry :piece))
                 (session (cond ((not key) nil)
                                (here (car (drover-remote--served key)))
                                (owner (drover-index-session
                                        (drover-remote-session-key (drover-remote--peer-name owner) key)))))
                 (conversation (and session (drover-links-conversation session))))
            (cond
             ((not (and key (or here named) (stringp piece) (not (string-blank-p piece))))
              (throw 'refused "a session to tell of no known shape"))
             ((not (or here owner))
              (throw 'refused (format "a session to tell runs on %s, which is no peer of this host" host)))
             ((not session)
              (throw 'refused (format "no session %s/%s%s to tell" (car key) (drover-remote--wire-id (cdr key))
                                      (if here "" (format " of %s" (drover-remote--label owner))))))
             ((not conversation)
              (throw 'refused (format "%s, a session to tell, tells no conversation yet"
                                      (drover-bound-line (format "%s" (drover-session-display-title session)) 60))))
             ((equal conversation target))
             (t
              (let ((piece (string-limit (substring-no-properties piece) drover-remote-handoff-piece-limit)))
                (if-let* ((known (seq-find (lambda (source) (equal (plist-get source :conversation) conversation))
                                           sources)))
                    (plist-put known :piece (concat (plist-get known :piece) "\n\n" piece))
                  (push (list :conversation conversation :piece piece) sources)))))))
        (nreverse sources))))))

(defun drover-remote-schedule--then (value)
  "Return the prompts VALUE names to follow a prompt scheduled, or why not.
VALUE is the :then of a request `schedule', what a peer sent: a vector
of prompts, each of `drover-remote-prompt-limit' characters at most,
fewer than `drover-schedule-chain-limit'; false, or none, for none.
Returned as a list, or a line telling why it does not fit."
  (cond
   ((memq value '(nil :false)) nil)
   ((not (vectorp value)) "prompts to follow of no known shape")
   ((length> value (1- drover-schedule-chain-limit))
    (format "more than %d prompts to follow" (1- drover-schedule-chain-limit)))
   ((seq-every-p (lambda (prompt) (and (stringp prompt) (not (string-blank-p prompt))
                                       (<= (length prompt) drover-remote-prompt-limit)))
                 value)
    (mapcar #'substring-no-properties value))
   (t "a prompt to follow is empty, too long, or no text")))

(defun drover-remote-schedule--on-schedule (state peer key message reply)
  "Schedule for PEER the prompt MESSAGE describes for session KEY, in STATE.
MESSAGE's :text, then :at, an absolute time of this host's clock in
the future, :turn, the end of the session's turn, :trigger, an event's
name, or :w, when as text, read as `drover-schedule-when' reads it
here, with :ar, what an event concerns; :o, the options to apply
first, and :by, who asked on PEER.  With :handoff true, the lines
/handoff of the prompt are replaced with this host's instruction as the
prompt goes, each copy of one that recurs alike (:handoff-lines of the
prompt kept, see `drover-schedule--going').  With :then, prompts follow
it, each once the turn the one before it starts ended (see
`drover-remote-schedule--then' and `drover-schedule-add-followers'),
scheduled with it or not at all.  With :tell, the sessions
the prompt quotes, each with its piece, they are told once the prompt
went that their pieces were handed over, as this host tells those its
own user's scheduled prompt quotes (see `drover-remote-schedule--told'
and `drover-handoff-scheduled-sources'): a prompt that recurs and a
watch with their first copy, a prompt cancelled never.  Its :id has it
scheduled once,
asked again after a stream ended.  It is delivered by this host's queue
as its own prompts are, out of every window; REPLY gets the prompt
scheduled, or why it was not."
  (let* ((id (plist-get message :id))
         (known (and (stringp id) (gethash id (drover-remote--state-outcomes state)))))
    (cond
     ((drover-remote-schedule--refused peer "schedule a prompt" reply))
     ((not (and (stringp id) (string-match-p drover-remote--id-regexp id)))
      (funcall reply nil "no identifier"))
     ((and known (car known)) (drover-remote--new-reply reply (cdr known)))
     (known (setcdr known (cons reply (cdr known))))
     (t
      (let* ((record (car (and key (drover-remote--served key))))
             (text (plist-get message :text))
             (at (drover-remote--number (plist-get message :at)))
             (turn (eq (plist-get message :turn) t))
             (trigger (and (stringp (plist-get message :trigger))
                           (drover-remote--symbol (plist-get message :trigger))))
             (text-when (let ((w (plist-get message :w)))
                          (and (stringp w) (not (string-blank-p w)) (length< w 200) w)))
             (chosen (and text-when
                          (condition-case err
                              (append (seq-take (drover-schedule-when text-when) 3)
                                      (list (drover-remote--line (plist-get message :ar) 2000)))
                            (user-error (drover-error-message err)))))
             (by (drover-remote--line (plist-get message :by) 200))
             (lines (eq (plist-get message :handoff) t))
             (told (and record (drover-remote-schedule--told record (plist-get message :tell))))
             (then (drover-remote-schedule--then (plist-get message :then)))
             (options (let ((o (plist-get message :o)))
                        (if (and (consp o) (keywordp (car o)))
                            (drover-remote--check-options (list :agent (plist-get o :a) :model (plist-get o :m)
                                                                :variant (plist-get o :v))
                                                          nil)
                          (list :agent nil :model nil :variant nil))))
             (conversation (and record (drover-links-conversation record)))
             (why (cond
                   ((not record) "no such session here")
                   ((not (drover-supports-p record :submit)) "it takes no prompt from another host")
                   ((not (and (stringp text) (not (string-blank-p text))
                              (<= (length text) drover-remote-prompt-limit)))
                    "no prompt, or one too long")
                   ((stringp options) options)
                   ((not conversation) "its conversation is not known yet")
                   ((stringp told) told)
                   ((stringp then) then)
                   ((stringp chosen) chosen)
                   ((not (or at turn trigger chosen)) "no time, turn nor event")
                   ((and at (<= at (float-time))) "a time already past")
                   ((and trigger (not (assq trigger (drover-schedule-triggers))))
                    (format "no event %s here" trigger)))))
        (if why
            (funcall reply nil (drover-remote--refuse-action peer "schedule a prompt" why))
          (drover-remote--begin-outcome state id reply)
          ;; A prompt keeping the sessions it quotes tells them as it goes.
          (when told
            (require 'drover-handoff))
          (let* ((target (append (drover-remote--schedule-target record conversation options peer by)
                                 (and lines (list :handoff-lines t))
                                 (and told (list :handoff told))))
                 (instruction (format "scheduled from %s" (drover-remote--label peer)))
                 (answer (condition-case err
                             (let* ((job (drover-quietly
                                          (cond (chosen (drover-schedule-enqueue target chosen text))
                                                (at (drover-schedule-add target (seconds-to-time at) text instruction))
                                                (turn (drover-schedule-add-after-turn target text instruction))
                                                (t (drover-schedule-add-after-trigger target trigger text instruction))))))
                               ;; Followed by its chain, or not scheduled at all.
                               (when then
                                 (condition-case err
                                     (drover-quietly (drover-schedule-add-followers job then))
                                   (error (ignore-errors (drover-quietly (drover-schedule--cancel-job job)))
                                          (signal (car err) (cdr err)))))
                               (drover-remote--event peer 'schedule "scheduled %s for %s"
                                                     (if then (format "%d prompts" (1+ (length then))) "a prompt")
                                                     (plist-get job :title))
                               (list :job (drover-remote-schedule--wire-job job)))
                           (error (list :failure (or (drover-bound-line (drover-error-message err)) "failed"))))))
            (let ((entry (gethash id (drover-remote--state-outcomes state))))
              (puthash id (cons t answer) (drover-remote--state-outcomes state))
              (dolist (pending (cdr entry))
                (drover-with-reporting "remote schedule"
                  (drover-remote--new-reply pending answer)))))))))))

(defun drover-remote-schedule-work-through (record name)
  "Have RECORD, this host's, work through its items for the peer NAME.
This host's queue sends its own `drover-items-work-through-prompts', one
after the other, as `drover-items-work-through' does here, and keeps
that NAME asked.  Return them, a line each; signal an error telling why
when they were not queued.  The user here did not act: the turn is not
noted as handed back, and RECORD's buffers stay as they are."
  (require 'drover-items)
  (require 'drover-links)
  (let* ((peer (drover-remote--peer name))
         (conversation (or (drover-links-conversation record)
                           (user-error "Its conversation is not known yet")))
         (jobs (drover-quietly
                 (drover-schedule-add-chain (drover-remote--schedule-target record conversation nil peer)
                                            drover-items-work-through-prompts
                                            (format "asked from %s" (drover-remote--label peer))))))
    (drover-remote--event peer 'schedule "scheduled %d prompts for %s, to work through its items"
                          (length jobs) (drover-session-display-title record))
    (mapcar (lambda (job) (drover-schedule--prompt-line (plist-get job :prompt))) jobs)))

(defun drover-remote-schedule--peer-job (peer message reply action)
  "Return the scheduled prompt MESSAGE's :job names, for PEER's ACTION, or nil.
Nil when PEER may not, or there is no such prompt, REPLY told why."
  (let ((id (plist-get message :job)))
    (cond
     ((drover-remote-schedule--refused peer action reply) nil)
     ((not (and (stringp id) (length< id 100)))
      (funcall reply nil "no scheduled prompt named")
      nil)
     ((progn (ignore-errors (drover-schedule-load)) (drover-schedule--job id)))
     (t (funcall reply nil "no such scheduled prompt here") nil))))

(defun drover-remote-schedule--on-unschedule (peer message reply)
  "Cancel for PEER the scheduled prompt MESSAGE names, answering through REPLY.
One cancelled already is answered done."
  (when-let* ((job (drover-remote-schedule--peer-job peer message reply "cancel a scheduled prompt")))
    (condition-case err
        (progn
          (unless (eq (plist-get job :status) 'cancelled)
            (drover-quietly
              (drover-schedule-cancel job)))
          (funcall reply (list :ok t)))
      (error (funcall reply nil (drover-error-message err))))))

(defun drover-remote-schedule--on-retry (peer message reply)
  "Retry for PEER the scheduled prompt MESSAGE names, answering through REPLY.
With MESSAGE's :now, one waiting for an event or a turn is sent now."
  (when-let* ((job (drover-remote-schedule--peer-job peer message reply "retry a scheduled prompt")))
    (condition-case err
        (progn
          (drover-quietly
            (drover-schedule-retry-job job (eq (plist-get message :now) t)))
          (funcall reply (list :ok t)))
      (error (funcall reply nil (drover-error-message err))))))

(defun drover-remote-schedule--on-fire (peer message reply)
  "Release for PEER the prompts waiting here for the event MESSAGE tells of.
MESSAGE's :tr names the event, which this host must share with other
hosts (:shared of `drover-schedule-define-trigger'); :ar, what it
concerns, releases only the prompts waiting for it on that; :tx tells
what happened, and :cn, true or why, that it will not happen.  REPLY
gets how many prompts were released, :n."
  (let* ((trigger (drover-remote--symbol (plist-get message :tr)))
         (argument (drover-remote--line (plist-get message :ar) 2000))
         (text (and (stringp (plist-get message :tx)) (drover-bound-text (plist-get message :tx) 40 4000)))
         (cancelled (let ((cn (plist-get message :cn)))
                      (cond ((eq cn t) t)
                            ((stringp cn) (drover-remote--line cn 200))))))
    (cond
     ((drover-remote-schedule--refused peer "tell an event" reply))
     ((not (and trigger (drover-schedule-shared-p trigger)))
      (funcall reply nil (drover-remote--refuse-action
                          peer "tell an event"
                          (format "no event %s shared here" (or (drover-remote--line (plist-get message :tr) 60) "named")))))
     (t
      (condition-case err
          (let ((count (drover-quietly (drover-schedule-fire-relayed trigger cancelled text argument))))
            (drover-remote--event peer 'fire "told of the %s: %d prompt%s released"
                                  (drover-schedule--trigger-label trigger) count (if (= count 1) "" "s"))
            (funcall reply (list :n count)))
        (error (funcall reply nil (drover-error-message err))))))))

(defun drover-remote-schedule--on-received (state peer key message reply)
  "Tell PEER, through REPLY, whether a conversation here got a prompt.
A prompt of PEER's queue, whose sending, an action `send', told no
outcome.  MESSAGE names its run, :run, its conversation, :c [ENGINE ID],
its :text, and :since, when it began to be sent, on this host's clock;
KEY is its session's, when PEER lists it.  Taken in by this host's
queue, or by an action of STATE that went well, it was received: what
becomes of it is this host's to tell.  Else its conversation is read, as
for a prompt of this host's queue (see :received of
`drover-register-engine').  REPLY gets :r, \"received\", with :at, when,
or false; \"absent\"; \"gone\", the conversation no longer existing;
\"untold\", nothing here ever telling, or \"unread\", not now, with :why."
  (let* ((run (plist-get message :run))
         (text (plist-get message :text))
         (since (drover-remote--number (plist-get message :since)))
         (c (plist-get message :c))
         (engine (and (vectorp c) (length= c 2) (drover-remote--symbol (aref c 0))))
         (id (and engine (drover-remote--line (aref c 1) 200))))
    (cl-flet ((tell (found &rest more) (funcall reply (append (list :r found) more))))
      (cond
       ((drover-remote-schedule--refused peer "look for a prompt" reply))
       ((not (and (stringp run) (string-match-p drover-remote--id-regexp run) since id
                  (stringp text) (not (string-blank-p text)) (<= (length text) drover-remote-prompt-limit)))
        (funcall reply nil "a prompt of no known shape"))
       ((progn (drover-schedule-load)
               (seq-some (lambda (job) (equal (plist-get job :run) run)) (drover-schedule--jobs)))
        (tell "received" :at :false))
       ((seq-some (lambda (task) (equal (plist-get (plist-get task :args) :run) run))
                  (drover-remote--state-tasks state))
        (tell "unread" :why "it is still being sent there"))
       ((seq-some (lambda (outcome)
                    (let ((answer (and (car outcome) (cdr outcome))))
                      (and (consp answer) (equal (plist-get answer :run) run)
                           (eq (aref (plist-get answer :out) 0) t))))
                  (hash-table-values (drover-remote--state-outcomes state)))
        (tell "received" :at :false))
       (t
        (let ((record (or (car (and key (drover-remote--served key)))
                          (drover-find-engine-session engine id)))
              (received (drover-engine-property engine :received)))
          (if (not (functionp received))
              (tell "untold" :why "nothing there reads its conversation")
            (funcall received
                     (list :id id :text (substring-no-properties text) :run run :since since
                           :backend (and record (drover-session-backend record))
                           :directory (and record (drover-session-directory record)))
                     (lambda (found &optional detail)
                       (pcase found
                         ('received (tell "received" :at (or (drover-remote--number detail) :false)))
                         ('absent (tell "absent"))
                         ;; Shown by a running front end, it exists, though nothing is recorded of it yet.
                         ('gone (tell (if (and record (process-live-p (get-buffer-process
                                                                       (drover-session-buffer record))))
                                          "absent"
                                        "gone")))
                         (_ (tell (if (eq found 'untold) "untold" "unread")
                                  :why (or (drover-remote--plain detail) :false)))))))))))))

;;;###autoload
(defun drover-remote-schedule-answer (state peer connection key message reply)
  "Answer PEER's request MESSAGE about this host's queue, through REPLY.
STATE is the remote layer's, CONNECTION the one MESSAGE came by, KEY
the session it names, if any."
  (pcase (plist-get message :op)
    ("jobs" (drover-remote-schedule--on-jobs connection message reply))
    ("triggers" (drover-remote-schedule--on-triggers reply))
    ("schedule" (drover-remote-schedule--on-schedule state peer key message reply))
    ("unschedule" (drover-remote-schedule--on-unschedule peer message reply))
    ("retry" (drover-remote-schedule--on-retry peer message reply))
    ("fire" (drover-remote-schedule--on-fire peer message reply))
    ("received" (drover-remote-schedule--on-received state peer key message reply))
    (_ (funcall reply nil "unknown request"))))

;;;; On the viewer

(defvar drover-remote-schedule--peers (make-hash-table :test #'equal)
  "The prompts of each peer's queue as it told them last, by its name.
As `drover-remote-schedule--decode' reads them, the newest first.")

(defvar drover-remote-schedule--followed (make-hash-table :test #'equal)
  "The connection each peer's queue is followed on, by the peer's name.")

(defvar drover-remote-schedule-wanted-functions nil
  "Functions of no argument telling, any non-nil, that peers' queues are wanted.
As a hand-off waits for a prompt a peer keeps to go (see
`drover-handoff-scheduled-there').")

(defvar drover-remote-schedule-told-functions nil
  "Functions called with a peer's name once it told its queue anew.
`drover-remote-schedule-views' then tells its prompts as they are.")

(defun drover-remote-schedule--wanted-p ()
  "Return non-nil when this host has a use for its peers' queues.
While the list of scheduled prompts shows them, while an event of this
host is recognized in prompts sent (:recognize) or shared, whose offers
and relays need what the peers' prompts wait for, and while a function
of `drover-remote-schedule-wanted-functions' says so."
  (or (get-buffer drover-schedule--list-buffer)
      (seq-some (lambda (entry) (or (plist-get (cdr entry) :recognize) (plist-get (cdr entry) :shared)))
                drover-schedule--triggers)
      (progn
        ;; Hand-offs waiting since an earlier Emacs: drover-handoff tells them.
        (when (and (not (featurep 'drover-handoff))
                   (file-exists-p (expand-file-name "handoff-scheduled.eld" drover-state-directory)))
          (require 'drover-handoff))
        (run-hook-with-args-until-success 'drover-remote-schedule-wanted-functions))))

(defvar drover-remote-schedule--events (make-hash-table :test #'equal)
  "The events a prompt may wait for on each peer, by its name.
As (CONNECTION . EVENTS), told on that connection.")

(defun drover-remote-schedule--offset (peer)
  "Return how far PEER's clock is ahead of this host's, in seconds."
  (or (when-let* ((connection (drover-remote--peer-connection peer)))
        (spyglass-connection-clock-offset connection))
      0))

(defun drover-remote-schedule--count (value)
  "Return VALUE, a count received, bounded, or 0 when it is none."
  (if (natnump value) (min value 1000000) 0))

(defun drover-remote-schedule--decode-options (data)
  "Describe DATA, the options of a prompt as they travel, or return nil."
  (when (and (consp data) (keywordp (car data)))
    (let* ((agent (drover-remote--line (plist-get data :a) 200))
           (model (plist-get data :m))
           (model (and (vectorp model) (length= model 2) (drover-remote--line (aref model 1) 200)))
           (variant (drover-remote--line (plist-get data :v) 60))
           (text (string-join (delq nil (list (and agent (format "agent %s" agent))
                                              (and model (format "model %s" model))
                                              (and variant (format "effort %s" variant))))
                              ", ")))
      (and (not (string-empty-p text)) text))))

(defun drover-remote-schedule--link (name link)
  "Return LINK, of a prompt the peer NAME keeps, naming its conversation's host.
NAME writes the link of a conversation of its own without a host, as
links of this host name its own: read here, it would name one of this
host.  A link naming a host, or no conversation, is LINK as it is."
  (let ((prefix (concat drover-links-type ":")))
    (if-let* (((stringp link))
              ((string-prefix-p prefix link))
              (conversation (drover-links-parse (string-remove-prefix prefix link)))
              ((null (plist-get conversation :host))))
        (drover-links-link (plist-put conversation :host name))
      link)))

(defun drover-remote-schedule--decode (name data offset)
  "Return DATA, a scheduled prompt the peer NAME told, as a plist, or nil.
In the shape of `drover-schedule-view', its :host NAME, :key its
session's key here, or nil, :link its conversation's, naming NAME (see
`drover-remote-schedule--link'); its times are moved OFFSET seconds,
NAME's clock being that far ahead."
  (when (and (consp data) (keywordp (car data)))
    (let* ((key (drover-remote--key (plist-get data :k)))
           (w (and (consp (plist-get data :w)) (keywordp (car (plist-get data :w))) (plist-get data :w)))
           (status (car (memq (drover-remote--symbol (plist-get data :st)) drover-schedule--statuses))))
      (when-let* ((id (drover-remote--line (plist-get data :id) 100))
                  (status))
        (list :host name
              :id id
              :key (and key (drover-remote-session-key name key))
              :link (drover-remote-schedule--link name (drover-remote--line (plist-get data :ln) 300))
              :title (or (drover-remote--line (plist-get data :ti)) "")
              :prompt (or (drover-remote--text (plist-get data :p)) "")
              :length (drover-remote--number (plist-get data :pn))
              :status status
              :error (drover-remote--line (plist-get data :er))
              :by (drover-remote--line (plist-get data :by) 200)
              :created (drover-remote--time (plist-get data :c) offset)
              :sent (drover-remote--time (plist-get data :sa) offset)
              :next (drover-remote--time (plist-get w :at) offset)
              :every (drover-remote--line (plist-get w :ev) 200)
              :turn (eq (plist-get w :turn) t)
              :follows (drover-remote--line (plist-get w :fo) 200)
              :after (drover-remote--line (plist-get w :after) 200)
              :trigger (drover-remote--line (plist-get w :tr) 100)
              :argument (drover-remote--line (plist-get w :ar) 200)
              :value (drover-remote--line (plist-get w :av) 2000)
              :each (eq (plist-get w :ea) t)
              :fired (drover-remote-schedule--count (plist-get data :fi))
              :skipped (drover-remote-schedule--count (plist-get data :sk))
              :options (drover-remote-schedule--decode-options (plist-get data :o)))))))

(defun drover-remote-schedule--store (name jobs offset)
  "Keep JOBS, what the peer NAME told of its queue, its clock OFFSET ahead.
The list of scheduled prompts is drawn again, and the shared events the
prompts told wait for are asked for here."
  (when (vectorp jobs)
    (puthash name (seq-keep (lambda (data) (drover-remote-schedule--decode name data offset))
                            (seq-take jobs drover-remote-schedule-limit))
             drover-remote-schedule--peers)
    (drover-remote-schedule--hold)
    (drover-schedule-redraw)
    (drover-run-hook-reporting 'drover-remote-schedule-told-functions name)))

(defun drover-remote-schedule--keep (view)
  "Keep VIEW, a prompt of a peer as it told it now, among those it told."
  (let ((name (plist-get view :host)))
    (puthash name (cons view (seq-remove (lambda (other) (equal (plist-get other :id) (plist-get view :id)))
                                         (gethash name drover-remote-schedule--peers)))
             drover-remote-schedule--peers)
    (drover-remote-schedule--hold)
    (drover-schedule-redraw)
    (drover-run-hook-reporting 'drover-remote-schedule-told-functions name)))

;;;###autoload
(defun drover-remote-schedule-follow (peer &optional how)
  "Follow PEER's queue of scheduled prompts, as it tells it now and as it changes.
HOW nil follows it only while this host has a use for it (see
`drover-remote-schedule--wanted-p'), `once' whatever its use, each
once a connection; `again' asks it anew.  A queue is a host's whole,
told again as it changes: one nobody here shows costs both hosts."
  (let ((name (drover-remote--peer-name peer))
        (connection (drover-remote--peer-connection peer)))
    (when (and connection
               (or (eq how 'again)
                   (and (or how (drover-remote-schedule--wanted-p))
                        (not (eq (gethash name drover-remote-schedule--followed) connection)))))
      (puthash name connection drover-remote-schedule--followed)
      (drover-remote--request
       peer (list :op "jobs" :follow t)
       (lambda (reply error)
         (drover-with-reporting "remote scheduled prompts"
           (if error
               (remhash name drover-remote-schedule--followed)
             (drover-remote-schedule--store name (plist-get reply :jobs) (drover-remote-schedule--offset peer)))))))))

;;;###autoload
(defun drover-remote-schedule-follow-all (&optional again)
  "Follow the queue of every connected peer owning sessions.
With AGAIN, each is asked anew; otherwise once a connection."
  (dolist (peer (drover-remote--peers))
    (when (and (eq (drover-remote--peer-state peer) 'open)
               (not (drover-remote--viewer-p peer))
               (not (eq (drover-remote--peer-granted peer) 'none)))
      (drover-remote-schedule-follow peer (if again 'again 'once)))))

(defun drover-remote-schedule--state-changed (peer _state)
  "Draw the list of scheduled prompts again as PEER comes or goes.
The list shows the host of PEER's prompts, and whether it is connected.
For `drover-remote-state-functions'."
  (when (gethash (drover-remote--peer-name peer) drover-remote-schedule--peers)
    (drover-schedule-redraw)))

(add-hook 'drover-remote-state-functions #'drover-remote-schedule--state-changed)

;;;###autoload
(defun drover-remote-schedule-on-message (peer message)
  "Take MESSAGE, PEER's `jobs' message: its queue as it is now."
  (drover-remote-schedule--store (drover-remote--peer-name peer) (plist-get message :jobs)
                                 (drover-remote-schedule--offset peer)))

;;;###autoload
(defun drover-remote-schedule-views ()
  "Return the prompts the peers' queues hold, as they told them last.
In the shape of `drover-schedule-view', by peer in the order
configured; those of a peer not connected carry :stale, when it was
last heard from."
  (let ((views nil))
    (dolist (peer (drover-remote--peers))
      (let ((stale (unless (eq (drover-remote--peer-state peer) 'open)
                     (or (drover-remote--peer-heard peer) 0))))
        (dolist (view (gethash (drover-remote--peer-name peer) drover-remote-schedule--peers))
          (push (if stale (append (list :stale stale) view) view) views))))
    (nreverse views)))

(defun drover-remote-schedule--refusal (peer session &optional name)
  "Return why PEER schedules no prompt for SESSION now, a line, or nil.
NAME is the peer's name, told when it is not one."
  (cond
   ((not peer) (format "%s is not a peer" (or name "its host")))
   ((drover-remote--refusal peer session "send"))))

;;;###autoload
(defun drover-remote-schedule-target (session)
  "Return where a prompt scheduled for SESSION, of a peer, goes.
A plist of :host, the peer's name, :session, SESSION, :link, its
conversation, and :title, as `drover-schedule-session-target' returns
it.  Signal a `user-error' when its host schedules no prompt for it
now: not connected, or granting too little access."
  (let* ((name (drover-session-host session))
         (title (drover-session-display-title session)))
    (when-let* ((why (drover-remote-schedule--refusal (drover-remote--peer name) session name)))
      (user-error "%s: %s" title why))
    (list :host name :session session
          :link (when-let* ((conversation (drover-links-conversation session)))
                  (drover-links-link conversation))
          :title (drover-bound-line (format "%s" title)))))

;;;###autoload
(defun drover-remote-schedule-events (name)
  "Return the events a prompt may wait for on the peer NAME, as it tells them.
As `drover-schedule--triggers' holds them, (EVENT :label LABEL), those
taking an argument left out, which a peer is not told.  Asked once a
connection, waited for in the command: none when NAME does not answer."
  (let* ((peer (drover-remote--peer name))
         (connection (and peer (drover-remote--peer-connection peer)))
         (known (gethash name drover-remote-schedule--events)))
    (cond
     ((not connection) nil)
     ((and known (eq (car known) connection)) (cdr known))
     (t
      (pcase-let ((`(,reply ,error) (drover-remote--wait peer (list :op "triggers") drover-remote-schedule-wait)))
        (unless error
          (let ((events (and (vectorp (plist-get reply :tr))
                             (seq-keep (lambda (data)
                                         (when-let* (((and (consp data) (keywordp (car data))))
                                                     (event (drover-remote--symbol (plist-get data :n)))
                                                     (label (drover-remote--line (plist-get data :l) 80))
                                                     ((not (string-blank-p label))))
                                           (list event :label label)))
                                       (seq-take (plist-get reply :tr) drover-remote-schedule-events-limit)))))
            (puthash name (cons connection events) drover-remote-schedule--events)
            events)))))))

(defun drover-remote-schedule--request (session when text argument by options &optional then)
  "Return the request `schedule' of TEXT for SESSION, as (PEER MESSAGE).
WHEN, ARGUMENT, BY and OPTIONS are as `drover-remote-schedule-later'
takes them; THEN, prompts following TEXT, as `drover-remote-schedule-now'
takes them.  A line telling why it cannot be asked, instead."
  (let* ((name (drover-session-host session))
         (peer (drover-remote--peer name))
         (text-when (and (stringp when) (string-trim when))))
    (cond
     ((drover-remote-schedule--refusal peer session name))
     (t
      (list peer
            (append (list :op "schedule" :id (drover-remote--action-id peer)
                          :key (drover-remote--wire-key session)
                          :text (substring-no-properties text))
                    (if (consp when)
                        (list :at (+ (float-time when) (drover-remote-schedule--offset peer)))
                      (list :w text-when))
                    (and argument (list :ar argument))
                    (and by (list :by by))
                    (and options (list :o (drover-remote-schedule--wire-options options)))
                    (and then (list :then (vconcat (mapcar #'substring-no-properties then))))))))))

;;;###autoload
(defun drover-remote-schedule-ask (session when text argument by options callback &optional once then)
  "Have the host of SESSION schedule TEXT for it; call CALLBACK once it answered.
WHEN, ARGUMENT, BY and OPTIONS are as `drover-remote-schedule-later'
takes them, THEN as `drover-remote-schedule-now' does.  CALLBACK gets
\(VIEW ERROR): the prompt scheduled, as `drover-remote-schedule-views'
gives them, kept among those the host told, or nil and a line.  With
ONCE, the request is not asked again after its stream ended.  Return
the peer asked, or nil."
  (let ((request (drover-remote-schedule--request session when text argument by options then)))
    (if (stringp request)
        (progn (funcall callback nil request) nil)
      (pcase-let ((`(,peer ,message) request))
        (drover-remote--request
         peer message
         (lambda (reply error)
           (drover-with-reporting "remote schedule"
             (let ((view (and (not error)
                              (drover-remote-schedule--decode (drover-remote--peer-name peer) (plist-get reply :job)
                                                              (drover-remote-schedule--offset peer)))))
               (when view
                 (drover-remote-schedule--keep view)
                 (drover-remote-schedule-follow peer 'once))
               (funcall callback view (cond (error)
                                            ((not view) (format "%s told no scheduled prompt"
                                                                (drover-remote--label peer))))))))
         (+ (float-time) drover-remote-request-timeout) once)
        peer))))

;;;###autoload
(defun drover-remote-schedule-now (session when text argument &optional by options then)
  "Have the host of SESSION, a peer's, schedule TEXT for it, waited for.
WHEN, ARGUMENT, BY and OPTIONS are as `drover-remote-schedule-later'
takes them.  THEN, a list of prompts, follow TEXT there, each once the
turn the one before it starts ended (see `drover-schedule-chain'),
scheduled with it or not at all.  For a command: return the prompt
scheduled, as `drover-remote-schedule-views' gives them, or signal a
`user-error' telling why it was not."
  (let* ((answer nil)
         (peer (drover-remote-schedule-ask session when text argument by options
                                            (lambda (view error) (setq answer (list view error)))
                                            t then)))
    (when (and peer (not answer))
      (let ((outcome (drover-remote--await peer (lambda () answer) drover-remote-request-timeout)))
        (unless answer
          (setq answer (list nil (or outcome "no answer"))))))
    (pcase-let ((`(,view ,error) answer))
      (when error
        (user-error "%s: %s" (drover-session-display-title session) error))
      view)))

;;;###autoload
(defun drover-remote-schedule-later (session when text argument by callback &optional options)
  "Have the host of SESSION, a peer's, schedule TEXT for it; call CALLBACK then.
WHEN is a Lisp time, or what the host reads as its own scheduling reads
it: \"in 90m\", \"every weekday 9am\", \"when turn ends\", \"after
LABEL\" of one of its events, ARGUMENT telling what such an event
concerns.  BY names who asks, such as an agent; OPTIONS are the agent,
model and effort to apply first, as `drover-schedule-add' takes them.
Nothing is waited for: CALLBACK gets, once, (:id ID :title TITLE :next
TIME :when LINE), TIME on this host's clock or nil, or (:failure WHY)."
  (drover-remote-schedule-ask
   session when text argument by options
   (lambda (view error)
     (funcall callback
              (if error
                  (list :failure error)
                (list :id (plist-get view :id)
                      :title (plist-get view :title)
                      :next (plist-get view :next)
                      :when (cond ((plist-get view :every))
                                  ((plist-get view :follows) (drover-schedule--turn-line view))
                                  ((plist-get view :turn) "when its turn ends")
                                  ((plist-get view :after) (concat "after the next " (plist-get view :after)))
                                  ((plist-get view :next) "once"))))))))

;;;###autoload
(defun drover-remote-schedule-act (view action &optional now)
  "Have the host of VIEW, a prompt a peer told, cancel it or retry it.
ACTION is `cancel' or `retry'; NOW sends one waiting for an event, a
turn or its next run now.  Waited for in the command: signal a
`user-error' telling why it was not done."
  (let* ((name (plist-get view :host))
         (peer (drover-remote--peer name)))
    (cond
     ((not peer) (user-error "%s is not a peer" name))
     ((not (eq (drover-remote--peer-state peer) 'open))
      (user-error "%s is not connected" (drover-remote--label peer))))
    (pcase-let ((`(,_reply ,error)
                 (drover-remote--wait peer (append (list :op (if (eq action 'cancel) "unschedule" "retry")
                                                         :job (plist-get view :id))
                                                   (and now (list :now t)))
                                      drover-remote-request-timeout)))
      (when error
        (user-error "%s: %s" (drover-remote--label peer) error)))))

;;;###autoload
(defun drover-remote-schedule-received (name query callback)
  "Ask the peer NAME whether a conversation of its own got the prompt of QUERY.
QUERY and CALLBACK are as :received of `drover-register-engine' takes
them, QUERY with :engine too.  The peer answers from its queue, the
actions it performed and what its engine recorded (see
`drover-remote-schedule--on-received'), times moved between the clocks
of both hosts, a margin allowed for how well that is known.  Not
connected, it cannot be read now."
  (let ((peer (drover-remote--peer name)))
    (if (not peer)
        (funcall callback nil (format "%s is not a peer" name))
      (let* ((engine (plist-get query :engine))
             (id (plist-get query :id))
             (offset (drover-remote-schedule--offset peer))
             (session (seq-find (lambda (session)
                                  (equal (drover-session-engine-key session) (cons name (cons engine id))))
                                (drover-known-sessions))))
        (drover-remote--request
         peer (append (list :op "received" :run (plist-get query :run) :c (vector (symbol-name engine) id)
                            :text (substring-no-properties (plist-get query :text))
                            :since (- (+ (plist-get query :since) offset) drover-remote-schedule--clock-margin))
                      (and session (list :key (drover-remote--wire-key session))))
         (lambda (reply error)
           (drover-with-reporting "remote scheduled prompts"
             (let ((why (drover-remote--line (plist-get reply :why) 300)))
               (pcase (and (not error) (plist-get reply :r))
                 ("received" (funcall callback 'received (drover-remote--time (plist-get reply :at) offset)))
                 ("absent" (funcall callback 'absent))
                 ("gone" (funcall callback 'gone))
                 ("untold" (funcall callback 'untold (or why "its host cannot tell")))
                 (_ (funcall callback nil (or error why (format "%s told nothing of it"
                                                                (drover-remote--label peer))))))))))))))

;;;###autoload
(defun drover-remote-schedule-jobs-later (callback &optional seconds)
  "Ask every peer its queue of scheduled prompts, and call CALLBACK once told.
Nothing is waited for: CALLBACK gets, once, a list of plists, one by
peer, of :host, its name, :label, and :jobs, the prompts as
`drover-remote-schedule-views' gives them, the newest first, or
:failure, why it told none.  A peer has SECONDS, by default
`drover-remote-request-timeout', to answer.  Return a function
stopping the asking, after which CALLBACK is not called."
  (drover-remote-schedule-gather
   (list :op "jobs")
   :jobs
   (lambda (name reply offset)
     (if (vectorp (plist-get reply :jobs))
         (seq-keep (lambda (data) (drover-remote-schedule--decode name data offset))
                   (seq-take (plist-get reply :jobs) drover-remote-schedule-limit))
       "it told no scheduled prompts"))
   callback seconds))

;;;###autoload
(defun drover-remote-schedule-gather (message key read callback &optional seconds)
  "Ask every peer MESSAGE, a request, and call CALLBACK once all answered.
For what gathers of every host what each keeps, as its scheduled
prompts.  Nothing is waited for: CALLBACK gets, once, a list of
plists, one by peer, of :host, its name, :label, and KEY, a keyword,
with what READ made of its answer, or :failure, why it told nothing.
READ is called with the peer's name, its answer and how far its clock
is ahead, in seconds, and returns a list, or a line telling why the
answer does not read.  A peer not connected fails, saying so.  A peer
has SECONDS, by default `drover-remote-request-timeout', to answer.
Return a function stopping the asking, after which CALLBACK is not
called."
  (let* ((peers (seq-remove #'drover-remote--viewer-p (drover-remote--peers)))
         (seconds (or seconds drover-remote-request-timeout))
         (entries (mapcar (lambda (peer)
                            (list (drover-remote--peer-name peer) :label (drover-remote--label peer)))
                          peers))
         (pending (length peers))
         (finished nil)
         (timer nil))
    (cl-labels
        ((finish ()
           (unless finished
             (setq finished t)
             (when timer (cancel-timer timer))
             (funcall callback
                      (mapcar (lambda (entry)
                                (append (list :host (car entry)) (cdr entry)
                                        (unless (or (plist-member (cdr entry) key)
                                                    (plist-member (cdr entry) :failure))
                                          (list :failure (format "did not answer within %d seconds" seconds)))))
                              entries))))
         (settle (name &rest properties)
           (let ((entry (assoc name entries)))
             (unless (or finished (plist-member (cdr entry) key) (plist-member (cdr entry) :failure))
               (setcdr entry (append (cdr entry) properties))
               (when (zerop (cl-decf pending))
                 (finish))))))
      (if (null peers)
          (progn (setq finished t) (funcall callback nil))
        (setq timer (run-at-time seconds nil (lambda () (drover-with-reporting "remote jobs" (finish)))))
        (dolist (peer peers)
          (let ((name (drover-remote--peer-name peer)))
            (cond
             ((not (eq (drover-remote--peer-state peer) 'open))
              (settle name :failure "not connected"))
             (t
              (let ((offset (drover-remote-schedule--offset peer)))
                (drover-remote--request
                 peer message
                 (lambda (reply error)
                   (drover-with-reporting "remote jobs"
                     (if error
                         (settle name :failure error)
                       (let ((told (funcall read name reply offset)))
                         (if (stringp told)
                             (settle name :failure told)
                           (settle name key told))))))
                 (+ (float-time) seconds))))))))
      (lambda () (setq finished t) (when timer (cancel-timer timer))))))

;;;; Events shared between hosts

(defun drover-remote-schedule--waits-for-p (view trigger argument)
  "Return non-nil when VIEW, a prompt as told, waits for TRIGGER on ARGUMENT.
TRIGGER is an event's name; ARGUMENT nil matches any."
  (and (memq (drover-schedule-view-kind view) '(event watch))
       (equal (plist-get view :trigger) trigger)
       (or (null argument) (equal (plist-get view :value) argument))))

(defun drover-remote-schedule--hold ()
  "Ask here for the shared events the peers' prompts wait for, and only those.
See `drover-schedule-hold-for-peers'."
  (let ((wanted nil))
    (maphash (lambda (_name views)
               (dolist (view views)
                 (when-let* (((memq (drover-schedule-view-kind view) '(event watch)))
                             (trigger (and (plist-get view :trigger) (intern-soft (plist-get view :trigger))))
                             ((drover-schedule-shared-p trigger)))
                   (push (cons trigger (plist-get view :value)) wanted))))
             drover-remote-schedule--peers)
    (drover-schedule-hold-for-peers wanted)))

(defun drover-remote-schedule--relay (trigger argument cancelled text)
  "Tell the peers whose prompts wait for TRIGGER on ARGUMENT that it happened.
For `drover-schedule-relay-functions': CANCELLED and TEXT are as
`drover-schedule-fire' takes them.  A peer not connected misses it."
  (let ((name (symbol-name trigger)))
    (dolist (peer (drover-remote--peers))
      (when (and (eq (drover-remote--peer-state peer) 'open)
                 (seq-some (lambda (view) (drover-remote-schedule--waits-for-p view name argument))
                           (gethash (drover-remote--peer-name peer) drover-remote-schedule--peers)))
        (drover-remote--request
         peer (list :op "fire" :tr name :ar (or argument :false) :tx (or text :false)
                    :cn (cond ((stringp cancelled) cancelled) (cancelled t) (t :false)))
         (lambda (_reply error)
           (drover-with-reporting "remote event"
             (when error
               (drover-remote--event peer 'fire "was not told of the %s: %s"
                                     (drover-schedule--trigger-label trigger) error)
               (drover-warn "%s was not told of the %s: %s" (drover-remote--label peer)
                            (drover-schedule--trigger-label trigger) error)))))))))

(add-hook 'drover-schedule-relay-functions #'drover-remote-schedule--relay)

;;;###autoload
(defun drover-remote-schedule-stop ()
  "Stop telling this host's queue to its peers, as the remote layer stops."
  (clrhash drover-remote-schedule--followers)
  (when drover-remote-schedule--timer
    (cancel-timer drover-remote-schedule--timer)
    (setq drover-remote-schedule--timer nil))
  (remove-hook 'drover-schedule-changed-hook #'drover-remote-schedule--changed))

(defun drover-remote-schedule-unload-function ()
  "Stop telling the queue to peers and relaying events, before unloading."
  (drover-remote-schedule-stop)
  (remove-hook 'drover-schedule-relay-functions #'drover-remote-schedule--relay)
  (remove-hook 'drover-remote-state-functions #'drover-remote-schedule--state-changed)
  nil)

(provide 'drover-remote-schedule)
;;; drover-remote-schedule.el ends here
