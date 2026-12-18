;;; drover-owners.el --- The sessions owning items and tasks  -*- lexical-binding: t; -*-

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

;; One owner per item, so that an agent never takes over work another
;; session owns.  The owner of an item of a list is the session that
;; took it first, the one the item records (see `drover-items'); the
;; owner of a task, an Org heading sessions serve, is the first of them
;; to serve it, the one created first among every session drover knows
;; serving it, live, archived or older.  Work is open while the item or
;; the heading is neither done nor decided.
;;
;; `drover-owners-check' tells who owns the open work a call of an
;; agent's tool would act on: a session, whose open items and task an
;; agent driving it would take over, or the headings of tasks a call
;; would start another session on.  Each host answers for the lists of
;; items it keeps: this one here (`drover-owners-held'), every peer
;; through `drover-remote-owners', which answers the same function
;; there.  drover-anvil refuses a call whose caller is not the owner,
;; unless the call carries an override, which the harness asked the
;; user for.  What the user does is never checked.
;;
;; A bot is an agent with one job, each run of which starts a fresh
;; session running that agent: the sessions of one host running one of
;; its bots (`drover-owners-bot-agents') count as one owner, so that a
;; run goes on with the work an earlier run took
;; (`drover-owners-as-one-p').  Each host tells which of its sessions
;; run a bot, as the agent it runs now.  So a session started running a
;; bot's agent would own what the bot owns: only the bot's own runs
;; start one (`drover-owners-start-check').

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)
(require 'drover-links)
(require 'drover-task)
(require 'drover-task-org)
(require 'drover-items)

(declare-function drover-remote-owners-gather "drover-remote-owners" (subject callback))
(declare-function drover-remote-owners-bots "drover-remote-owners" (name callback))

(defconst drover-owners-fetch-wait 10
  "Seconds at most a check waits for the archived sessions being fetched.
The first session serving a task may be archived since: its backend
tells of it once fetched, which may never answer.")

(defconst drover-owners-told 10
  "Pieces of work a refusal names at most; how many more it then tells.")

(defcustom drover-owners-bot-agents nil
  "The agents of this host that are bots, by name.
A bot is an agent with one job, each run of which starts a fresh
session running that agent, as an OpenCode agent of that name.  The
sessions of this host running one of these agents count as one owner:
any of them acts on the open work another of them owns, as that
session would itself.  A session counts by the agent it runs at the
time of the call, as `drover-session-agent' tells it: one switched to
another agent since owns its work alone.  Sessions of other hosts are
those hosts' bots, by their own lists.  So only the bot's own runs
start a session running one of these agents through an agent's tool;
another caller needs an override.  Empty, each session owns its work
alone."
  :type '(repeat (string :tag "Agent"))
  :group 'drover)

;;;; Sessions

;; A session is named as an item keeps the session that took it (see
;; `drover-items-session-of'): :engine, :id and :host, its conversation,
;; :host nil for this host, and :key, its key here when drover lists
;; it, :title; with :archived when it is archived, :gone when drover
;; lists it no more, and :bot, the agent it runs, when its host lists
;; that agent among its bots.

(defun drover-owners-bots ()
  "Return the agents of this host that are bots, names.
Those of `drover-owners-bot-agents' that are names."
  (seq-uniq (seq-filter (lambda (agent) (and (stringp agent) (not (string-empty-p agent))))
                        drover-owners-bot-agents)))

(defun drover-owners--agent-bot (agent bots)
  "Return AGENT, the name of an agent, when BOTS, names of bots, hold it."
  (and (stringp agent) (car (member agent bots))))

(defun drover-owners-of-record (session)
  "Return SESSION, a record, named as owners are.
A session of this host running one of its bots tells it, as :bot."
  (let ((named (drover-items-session-of session))
        (host (drover-session-host session)))
    (append named
            (and (not (plist-member named :host)) (list :host host))
            (and (drover-session-backend session) (list :key (drover-session-key session)))
            (and (drover-session-archived-p session) (list :archived t))
            (when-let* (((drover-owners--same-host-p host nil))
                        (bot (drover-owners--agent-bot (drover-session-agent session) (drover-owners-bots))))
              (list :bot bot)))))

(defun drover-owners--of-taken (taken)
  "Return TAKEN, the session an item records, named as owners are.
With its title and whether it is archived now, when drover knows it; a
session of this host drover lists no more is told gone.  A session of
another host this host does not list is that host's to tell of."
  (if-let* ((record (drover-items--find-session taken)))
      (let ((named (drover-owners-of-record record)))
        ;; Its conversation as the item keeps it, whatever record shows it.
        (if (plist-get taken :engine)
            (append (list :engine (plist-get taken :engine) :id (plist-get taken :id)
                          :host (plist-get taken :host))
                    named)
          named))
    (if (drover-owners--same-host-p (plist-get taken :host) nil)
        (append taken (list :gone t))
      taken)))

(defun drover-owners--same-host-p (a b)
  "Return non-nil when A and B, host names or nil for this host, name one host."
  (let ((a (and a (not (drover-host-local-p a)) a))
        (b (and b (not (drover-host-local-p b)) b)))
    (if (and a b) (string-equal-ignore-case a b) (and (null a) (null b)))))

(defun drover-owners-same-p (a b)
  "Return non-nil when A and B, sessions named as owners are, are one session.
By their conversations when both tell one, else by their keys."
  (and a b
       (if (and (plist-get a :engine) (plist-get b :engine))
           (and (eq (plist-get a :engine) (plist-get b :engine))
                (equal (plist-get a :id) (plist-get b :id))
                (drover-owners--same-host-p (plist-get a :host) (plist-get b :host)))
         (and (plist-get a :key) (equal (plist-get a :key) (plist-get b :key))))))

(defun drover-owners-as-one-p (a b)
  "Return non-nil when A and B, sessions named as owners are, count as one owner.
One session, or two sessions of one host running one of its bots, as
their :bot tells (see `drover-owners-bot-agents')."
  (and a b
       (or (drover-owners-same-p a b)
           (and (stringp (plist-get a :bot))
                (equal (plist-get a :bot) (plist-get b :bot))
                (drover-owners--same-host-p (plist-get a :host) (plist-get b :host))))))

(defun drover-owners--bot (owner told)
  "Return the bot OWNER, a session named as owners are, runs, or nil.
Its :bot, when it tells one.  Else, for a session of this host, the
agent its record runs now, when `drover-owners-bot-agents' lists it;
for a session of a peer, that agent as this host lists the session,
when the peer told it among its bots: TOLD is an alist (HOST . AGENTS)
of the bots each peer told."
  (or (plist-get owner :bot)
      (when-let* ((bots (if (drover-owners--same-host-p (plist-get owner :host) nil)
                            (drover-owners-bots)
                          (cdr (assoc-string (plist-get owner :host) told t))))
                  (record (drover-owners-record owner)))
        (drover-owners--agent-bot (drover-session-agent record) bots))))

(defun drover-owners-record (session)
  "Return the record this host knows of SESSION, named as owners are, or nil."
  (drover-items--find-session session))

(defun drover-owners-link (session)
  "Return SESSION, named as owners are, as an Org link showing its title.
Its title alone while no link names it; one archived or listed no more
told so."
  (concat (drover-items--table-link (drover-items-session-link session)
                                    (or (plist-get session :title) "A session"))
          (cond ((plist-get session :archived) " (archived)")
                ((plist-get session :gone) " (listed no more)")
                (t ""))))

;;;; Who owns what

(defun drover-owners--open-p (status)
  "Return non-nil when STATUS, of an item or a heading, tells open work."
  (not (memq status drover-items-closed-statuses)))

(defun drover-owners-first-serving (info)
  "Return the first session serving the task INFO tells of, or nil.
The one created first among every session drover knows that serves it,
live, archived or older (see `drover-task-sessions'); one telling no
time of creation, by its last activity."
  (let ((first nil)
        (first-time nil))
    (dolist (session (drover-task-sessions info t))
      (let ((time (or (drover-session-created session) (drover-session-updated session)
                      (drover-session-since session))))
        (when (or (null first) (and time (or (null first-time) (< time first-time))))
          (setq first session
                first-time time))))
    first))

(defun drover-owners--lists ()
  "Return the lists of items this host keeps, of its own sessions."
  (let ((lists nil))
    (maphash (lambda (_key list) (push list lists))
             (drover-items--table-lists (drover-items-load)))
    lists))

(defun drover-owners--list-session (list)
  "Return the session whose list LIST is, named as owners are.
Within `drover-items-with-serving'.  One drover finds no more is named
by its conversation, when links name its engine's, and its title."
  (let ((key (plist-get list :key)))
    (if-let* ((record (drover-items--list-session key)))
        (drover-owners-of-record record)
      (append (if (and (stringp (cdr key)) (drover-links-linkable-p (car key)))
                  (list :engine (car key) :id (cdr key))
                (list :key key))
              (list :title (or (plist-get list :title) "A session") :gone t)))))

(defun drover-owners--item-entry (list item)
  "Return ITEM, of LIST, as the work its owner owns, a plist.
See `drover-owners-check'."
  (list :kind 'item
        :owner (drover-owners--of-taken (plist-get item :session))
        :number (plist-get item :id)
        :title (plist-get item :title)
        :status (drover-items-item-status item)
        :list (drover-owners--list-session list)
        :heading (plist-get item :heading)))

(defun drover-owners--task-entry (info first)
  "Return the task INFO tells of, which FIRST serves first, as owned work."
  (list :kind 'task
        :owner (drover-owners-of-record first)
        :heading (plist-get info :id)
        :title (plist-get info :title)
        :status (drover-task-org-status info)))

(defun drover-owners--infos (ids callback)
  "Call CALLBACK with what the headings of IDS tell, those found, once.
A heading neither visited nor in the ID locations is looked for with
ripgrep (see `drover-task-org-find'); nothing is waited for.  A heading
that could not be read has CALLBACK get why, a line, instead."
  (let ((ids (seq-uniq (delq nil ids)))
        (infos nil)
        (failure nil))
    (if (null ids)
        (funcall callback nil)
      (let ((left (length ids)))
        (cl-flet ((one ()
                    (when (zerop (cl-decf left))
                      (funcall callback (or failure (nreverse infos))))))
          (drover-task-org-with-visited
            (dolist (id ids)
              (if-let* ((info (drover-task-info id)))
                  (progn (push info infos)
                         (one))
                (drover-task-org-find
                 id (lambda (marker)
                      (drover-with-reporting "owners' headings"
                        (when marker
                          (condition-case err
                              (push (drover-task-read marker id) infos)
                            (error (setq failure (format "the heading of ID %s did not read: %s"
                                                         id (drover-error-message err)))))
                          (set-marker marker nil))
                        (one))))))))))))

(defun drover-owners--heading-ids (info)
  "Return the IDs naming the heading INFO tells of: its ID and ORIG_ID."
  (delq nil (list (plist-get info :id) (plist-get info :orig-id))))

(defun drover-owners--entries (subject ids infos)
  "Return the open work of SUBJECT this host holds, as entries.
SUBJECT is as `drover-owners-check' takes it, IDS the IDs of the
headings of the tasks it names, and INFOS what those of them found
tell.  The items of this host's lists, and the tasks as this host knows
the sessions serving them."
  (drover-items-with-serving
    (drover-owners--entries-found subject ids infos)))

(defun drover-owners--entries-found (subject ids infos)
  "Return the open work of SUBJECT this host holds, IDS and INFOS its headings.
As `drover-owners--entries', within `drover-items-with-serving'."
  (let ((entries nil)
        (lists (drover-owners--lists)))
    (pcase subject
      (`(:session ,owner)
       (dolist (list lists)
         (dolist (item (plist-get list :items))
           (when-let* ((taken (plist-get item :session))
                       ((drover-owners-same-p taken owner))
                       ((drover-owners--open-p (drover-items-item-status item))))
             (push (drover-owners--item-entry list item) entries))))
       (dolist (info infos)
         (when-let* (((drover-owners--open-p (drover-task-org-status info)))
                     (first (drover-owners-first-serving info))
                     ((drover-owners-same-p (drover-owners-of-record first) owner)))
           (push (drover-owners--task-entry info first) entries))))
      (`(:headings ,_)
       (let ((named (seq-uniq (append ids (mapcan #'drover-owners--heading-ids infos)))))
         (dolist (info infos)
           (when-let* (((drover-owners--open-p (drover-task-org-status info)))
                       (first (drover-owners-first-serving info)))
             (push (drover-owners--task-entry info first) entries)))
         (dolist (list lists)
           (dolist (item (plist-get list :items))
             (when (and (plist-get item :session)
                        (member (plist-get item :heading) named)
                        (drover-owners--open-p (drover-items-item-status item)))
               (push (drover-owners--item-entry list item) entries)))))))
    (nreverse entries)))

(defun drover-owners--after-fetch (callback)
  "Call CALLBACK once the archived sessions are fetched, never waiting.
They are fetched and kept fetched, as the lists of items keep them
\(see `drover-items-want-archived'), and waited for
`drover-owners-fetch-wait' seconds at most: at once when no fetch is
awaited."
  (drover-keep-fetched '(archived) drover-items-archived-fetch-age)
  (if (not (drover-fetch-pending-p drover-owners-fetch-wait))
      (funcall callback)
    (let ((deadline (+ (float-time) drover-owners-fetch-wait))
          (timer nil))
      (setq timer (run-at-time
                   0.2 0.2
                   (lambda ()
                     (drover-with-reporting "owners"
                       (when (or (> (float-time) deadline)
                                 (not (drover-fetch-pending-p drover-owners-fetch-wait)))
                         (cancel-timer timer)
                         (funcall callback)))))))))

(defun drover-owners-held (subject callback)
  "Call CALLBACK with the open work of SUBJECT that this host holds, once.
SUBJECT is as `drover-owners-check' takes it.  CALLBACK gets the
entries: the items of this host's lists, and the tasks as this host
knows the sessions serving them, once the archived sessions are
fetched and the headings found; or a line telling why they could not be
told.  Nothing is waited for."
  (let ((told nil))
    (cl-flet ((tell (value)
                (unless told
                  (setq told t)
                  (funcall callback value))))
      (condition-case err
          (drover-owners--after-fetch
           (lambda ()
             (condition-case err
                 (let ((ids (pcase subject
                              (`(:session ,owner)
                               (when-let* ((record (drover-owners-record owner))
                                           (id (drover-task-id-of record)))
                                 (list id)))
                              (`(:headings ,ids) ids))))
                   (drover-owners--infos
                    ids (lambda (infos)
                          (tell (if (stringp infos)
                                    infos
                                  (condition-case err
                                      (drover-owners--entries subject ids infos)
                                    (error (drover-error-message err))))))))
               (error (tell (drover-error-message err))))))
        (error (tell (drover-error-message err)))))))

;;;; Checking a call

(defun drover-owners--same-entry-p (a b)
  "Return non-nil when the entries A and B tell the same work of one owner.
Sessions that count as one owner are one (see `drover-owners-as-one-p')."
  (and (eq (plist-get a :kind) (plist-get b :kind))
       (drover-owners-as-one-p (plist-get a :owner) (plist-get b :owner))
       (if (eq (plist-get a :kind) 'task)
           (equal (plist-get a :heading) (plist-get b :heading))
         (and (eql (plist-get a :number) (plist-get b :number))
              (drover-owners-same-p (plist-get a :list) (plist-get b :list))))))

(defun drover-owners--host-of (subject)
  "Return the host of the session SUBJECT names, nil for this host or a heading."
  (pcase subject
    (`(:session ,owner) (let ((host (plist-get owner :host)))
                          (and host (not (drover-host-local-p host)) host)))))

(defun drover-owners-check (subject caller callback)
  "Find who owns the open work SUBJECT names, on every host; call CALLBACK once.
SUBJECT is (:session SESSION), for a call acting on SESSION, named as
owners are: the open items it took and the open task it served first;
or (:headings IDS), for a call starting a session on the tasks of the
headings of IDS: the first session serving each, and the sessions that
took an open item of such a heading.  CALLER is the calling session,
named as owners are, or nil when its client names none.

Each host answers for the lists it keeps: this one, and every peer
through `drover-remote-owners-gather' when the remote layer runs.
CALLBACK gets a plist: :owned, the work open that a session other than
CALLER owns, entries; :unchecked, the hosts that could not tell, each
\(LABEL . WHY); or :failure, why the host of SESSION, whose own lists
and task tell most, could not tell, and nothing is known.  Another
session of this host running the bot CALLER runs counts as CALLER, its
work left out of :owned (see `drover-owners-as-one-p').

An entry is a plist: :kind, `item' or `task'; :owner, its owner, with
the bot it runs as its host tells it (see `drover-owners--bot'); :title
and :status; for an item, :number and :list, the session whose list
holds it, and :heading; for a task, :heading, its ID.  Nothing is
waited for: CALLBACK is called at once when everything is known here."
  (let ((pending 2)
        (here nil)
        (there nil)
        (finished nil)
        (required (drover-owners--host-of subject)))
    (cl-labels
        ((finish ()
           (let* ((failed (cond
                           ((stringp here)
                            (format "this host could not tell who owns the work: %s" here))
                           (required
                            (let ((entry (seq-find (lambda (entry)
                                                     (drover-owners--same-host-p (plist-get entry :host) required))
                                                   there)))
                              (cond ((null entry)
                                     (format "%s cannot be asked who owns the work of its session: %s"
                                             (drover-host-label required)
                                             (if (featurep 'drover-remote)
                                                 "it is not a peer of this host"
                                               "drover-remote-mode is off")))
                                    ((plist-get entry :failure)
                                     (format "%s could not tell who owns the work of its session: %s"
                                             (or (plist-get entry :label) (drover-host-label required))
                                             (plist-get entry :failure))))))))
                  (owned nil))
             (unless failed
               (let ((told (seq-keep (lambda (host)
                                       (when-let* ((bots (plist-get host :bots)))
                                         (cons (plist-get host :host) bots)))
                                     there)))
                 (dolist (entry (append here (mapcan (lambda (host) (copy-sequence (plist-get host :owned))) there)))
                   (let* ((owner (plist-get entry :owner))
                          (bot (drover-owners--bot owner told))
                          (entry (if (or (null bot) (plist-get owner :bot))
                                     entry
                                   (plist-put (copy-sequence entry) :owner (append (list :bot bot) owner)))))
                     (unless (or (drover-owners-as-one-p (plist-get entry :owner) caller)
                                 (seq-some (lambda (other) (drover-owners--same-entry-p entry other)) owned))
                       (push entry owned))))))
             (funcall callback
                      (if failed
                          (list :failure failed)
                        (list :owned (nreverse owned)
                              :unchecked (seq-keep (lambda (entry)
                                                     (when-let* ((why (plist-get entry :failure)))
                                                       (cons (or (plist-get entry :label) (plist-get entry :host)) why)))
                                                   there))))))
         (one ()
           (when (and (zerop (cl-decf pending)) (not finished))
             (setq finished t)
             (finish))))
      (drover-owners-held subject (lambda (entries) (setq here entries) (one)))
      (if (and (featurep 'drover-remote) (require 'drover-remote-owners nil t))
          (drover-remote-owners-gather subject (lambda (hosts) (setq there hosts) (one)))
        (one)))))

;;;; Starting a session running a bot's agent

(defun drover-owners--start-why (agent host kept)
  "Return why a session running AGENT, a bot's, is not started on HOST.
HOST is a peer's name, or nil for this host; KEPT is non-nil when the
session is a fork running the agent of the session it forks.  A
refusal's first sentence, without what to do."
  (format "Refused: %s is the agent of a bot%s, and only that bot's own runs start sessions of it%s"
          agent
          (if host (format " of %s" (drover-host-label host)) "")
          (if kept ": a fork runs the agent of the session it forks, unless given another" "")))

(defun drover-owners-start-check (start caller callback)
  "Tell CALLBACK, once, whether CALLER may start the session START tells of.
START is a plist: :agent, the agent the session asks to run, nil for
its harness's default; :host, the host it starts on, nil for this one;
:kept, non-nil when it is a fork running the agent of the session it
forks.  A session running one of its host's bots counts as that bot
\(see `drover-owners-bot-agents'), so only the bot's own runs start one:
CALLER, the calling session named as owners are, or nil, may when it is
a session of that host running that bot.

CALLBACK gets nil when CALLER may, else (:why SENTENCE), the first
sentence of a refusal.  The bots of another host are asked of it (see
`drover-remote-owners-bots'): a host that cannot tell refuses, as the
host of a session acted on that cannot tell who owns its work does.
Nothing is waited for: CALLBACK is called at once for this host."
  (let ((agent (plist-get start :agent))
        (host (let ((host (plist-get start :host)))
                (and host (not (drover-host-local-p host)) host)))
        (kept (plist-get start :kept)))
    (cl-flet ((judge (bots)
                (when (and (drover-owners--agent-bot agent bots)
                           (not (and (equal (plist-get caller :bot) agent)
                                     (drover-owners--same-host-p (plist-get caller :host) host))))
                  (list :why (drover-owners--start-why agent host kept)))))
      (cond
       ((not (and (stringp agent) (not (string-empty-p agent))))
        (funcall callback nil))
       ((null host)
        (funcall callback (judge (drover-owners-bots))))
       ((not (and (featurep 'drover-remote) (require 'drover-remote-owners nil t)))
        (funcall callback (list :why (format "Refused: only a bot's own runs start sessions of its agent, and %s cannot be asked whether %s is one of its bots: drover-remote-mode is off"
                                             (drover-host-label host) agent))))
       (t
        (drover-remote-owners-bots
         host
         (lambda (told)
           (funcall callback
                    (if-let* ((why (plist-get told :failure)))
                        (list :why (format "Refused: only a bot's own runs start sessions of its agent, and %s could not tell whether %s is one of its bots: %s"
                                           (drover-host-label host) agent why))
                      (judge (plist-get told :bots)))))))))))

;;;; Telling an agent

(defun drover-owners--owner-text (owner)
  "Return OWNER, a session named as owners are, as a refusal names it.
Its Org link, and the bot it runs, when it runs one."
  (concat (drover-owners-link owner)
          (if-let* ((bot (plist-get owner :bot)))
              (format ", a session of the bot %s," (drover-bound-line bot 60))
            "")))

(defun drover-owners-describe (entry)
  "Return what ENTRY, owned work, tells, one line for a refusal."
  (let ((owner (drover-owners--owner-text (plist-get entry :owner)))
        (status (symbol-name (plist-get entry :status))))
    (pcase (plist-get entry :kind)
      ('task (format "%s owns the task %s (%s), as the first session serving it"
                     owner
                     (drover-items--table-link (concat "id:" (plist-get entry :heading))
                                               (or (plist-get entry :title) (plist-get entry :heading)))
                     status))
      (_ (format "%s owns item %d, “%s” (%s), of the list of %s, as the session that took it"
                 owner (plist-get entry :number)
                 (drover-bound-line (format "%s" (or (plist-get entry :title) "")) 120)
                 status
                 (drover-owners-link (plist-get entry :list)))))))

(defun drover-owners-refusal (tool entries caller)
  "Return why TOOL, a tool of an agent, is refused: ENTRIES are owned by others.
ENTRIES are as `drover-owners-check' tells them; CALLER is the calling
session, named as owners are, or nil when its client names none.  The
owners named as Org links with their titles, the user to be told, or
the call made again with an override."
  (let ((told (seq-take entries drover-owners-told))
        (more (max 0 (- (length entries) drover-owners-told))))
    (format "Refused: another session owns this open work, and only its owner acts on it%s: %s%s.  Tell the user which session owns it, or, if the user should let this call act on it anyway, call %s again with override, saying why: the user is asked to allow it"
            (if caller "" " (the caller is unknown: its client names no session, which owns nothing)")
            (mapconcat #'drover-owners-describe told "; ")
            (if (> more 0) (format "; and %d more" more) "")
            tool)))

(provide 'drover-owners)
;;; drover-owners.el ends here
