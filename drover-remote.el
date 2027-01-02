;;; drover-remote.el --- Sessions of other hosts  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: tools, comm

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

;; Drover on one host lists the sessions of drover on others, each host
;; the authority over the sessions it runs.  `drover-remote-mode' talks
;; to the hosts of `drover-remote-peers' over spyglass connections, on
;; its channel "drover": each host sends the others the sessions its own
;; backends follow, never those it learnt from another host, so that
;; nothing loops; each peer is a backend here, `remote:NAME', whose
;; sessions are the owner's records as last received, their `host' its
;; name and their `origin' the owner's backend.
;;
;; The owner numbers the changes of its sessions: a snapshot, then
;; numbered updates, acknowledged, a session changing many times while
;; its peer lags being sent once.  A peer connecting again asks for the
;; changes since the revision it holds, and gets them, or a snapshot.
;; Either host may dial; when both do, both keep the connection dialed
;; by the host whose name sorts first.  The sessions of a peer not
;; connected stay listed, dimmed, as last received, and out of the
;; mode-line count.  Records are installed in slices from timers, and
;; sent in slices too: no step blocks Emacs long.
;;
;; A peer acts on the sessions of another host through it: marking them
;; seen, archiving, restoring, interrupting, deleting, renaming,
;; answering their requests and sending them prompts are requests its
;; owner performs through its own backends, as its access allows, the
;; outcome showing here once its records changed; many sessions go in a
;; few requests.  Opening a session of another host whose host runs it
;; in a terminal or a shell mirrors that terminal here, through
;; spyglass: its owner shares it with this host alone, taking its input
;; as its access allows, resuming a recorded conversation in its front
;; end first; other sessions show as their host tells them.  The
;; search of sessions searches what was said in a peer's sessions there,
;; with the peer's own backends, its matches coming as they are found.
;; A conversation is cloned to another host, which takes its files from
;; its owner in pieces and owns the clone (`drover-clone').
;; A peer this host cannot reach is tried less and less often, and at
;; once as the network changes or the machine wakes.  Each peer keeps a history
;; of its link, shown by `drover-remote-status'.  See doc/remote.org for
;; the whole design.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)
(require 'drover-pending)
(require 'drover-ui)
(require 'drover-model)
(require 'drover-query)
(require 'drover-selection)
(require 'drover-stall)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 52))
  (load "drover-core" nil t))

(autoload 'drover-wrap-up-session "drover-wrap-up")

;; Spyglass is loaded as the mode starts, not to compile this file.
(defvar spyglass-instance-id)
(defvar spyglass-remote-registration-file)
(declare-function spyglass-server "ext:spyglass-conn" ())
(declare-function drover-review-fetch "drover-review" (session scope callback))
(declare-function drover-summary-refusal "drover-summary" (session &optional now))
(declare-function drover-summarize "drover-summary" (sessions &optional anew))
(declare-function drover-prompt-edit-for "drover-prompt" (session text))
(declare-function drover-prompt-options-for "drover-prompt" (session options &optional _warn))
(declare-function spyglass-server-start "ext:spyglass-conn" (&rest arguments))
(declare-function spyglass-server-stop "ext:spyglass-conn" ())
(declare-function spyglass-connect "ext:spyglass-conn" (transport &rest arguments))
(declare-function spyglass-connections "ext:spyglass-conn" ())
(declare-function spyglass-disconnect "ext:spyglass-conn" (connection))
(declare-function spyglass-connection-live-p "ext:spyglass-conn" (connection))
(declare-function spyglass-connection-state "ext:spyglass-conn" (connection))
(declare-function spyglass-connection-transport "ext:spyglass-conn" (connection))
(declare-function spyglass-connection-plist "ext:spyglass-conn" (connection))
(declare-function spyglass-connection-clock-offset "ext:spyglass-conn" (connection))
(declare-function spyglass-connection-rtt "ext:spyglass-conn" (connection))
(declare-function spyglass-connection-attempts "ext:spyglass-conn" (connection))
(declare-function spyglass-connection-last-recv "ext:spyglass-conn" (connection))
(declare-function spyglass-connection-set-heartbeat "ext:spyglass-conn" (connection interval timeout))
(declare-function spyglass-connection-set-resume "ext:spyglass-conn" (connection seconds))
(declare-function drover-conversation-page "drover-conversation" (session before count callback))
(declare-function drover-conversation-follow "drover-conversation" (session from generation callback))
(declare-function drover-conversation-readable-p "drover-conversation" (session))
(declare-function drover-conversation-stop-all "drover-conversation" ())
(declare-function drover-conversation-file "drover-conversation" (session))
(declare-function drover-schedule-deliver "drover-schedule" (target prompt &rest properties))
(declare-function drover-schedule--reader "drover-schedule" (job))
(declare-function drover-remote-schedule-work-through "drover-remote-schedule" (record name))
(declare-function drover-remote-goal-answer "drover-remote-goal" (state peer connection message reply))
(declare-function drover-remote-goal-on-message "drover-remote-goal" (peer message))
(declare-function drover-remote-goal-follow "drover-remote-goal" (peer))
(declare-function drover-remote-items-answer "drover-remote-items" (state peer connection message reply))
(declare-function drover-remote-items-on-message "drover-remote-items" (peer message))
(declare-function drover-remote-items-follow "drover-remote-items" (peer))
(declare-function drover-remote-handoff-answer "drover-remote-handoff" (state peer message reply))
(declare-function drover-remote-notice-answer "drover-remote-notice" (state peer message reply))
(declare-function drover-remote-owners-answer "drover-remote-owners" (peer message reply))
(declare-function drover-remote-drafts-answer "drover-remote-drafts" (state peer connection message reply))
(declare-function drover-remote-drafts-on-message "drover-remote-drafts" (peer message))
(declare-function drover-remote-drafts-follow "drover-remote-drafts" (peer))
(declare-function drover-drafts-prompt-groups "drover-drafts" (done which))
(declare-function drover-drafts-nearly-lines "drover-drafts" (done &optional title))
(declare-function drover-remote-budget-answer "drover-remote-budget" (connection message reply))
(declare-function drover-remote-budget-on-message "drover-remote-budget" (peer message))
(declare-function drover-remote-budget-follow "drover-remote-budget" (peer))
(defvar drover-budget-mode)
(declare-function drover-remote-handoff-expand "drover-remote-handoff" (text))
(declare-function drover-remote-schedule-answer "drover-remote-schedule"
                  (state peer connection key message reply))
(declare-function drover-remote-schedule-on-message "drover-remote-schedule" (peer message))
(declare-function drover-remote-schedule-follow "drover-remote-schedule" (peer &optional how))
(declare-function drover-remote-schedule-stop "drover-remote-schedule" ())
(declare-function drover-remote-automations-answer "drover-remote-automations" (peer message reply))
(declare-function drover-review-root "drover-review" (session scope callback))
(declare-function drover-remote-conversation-insert "drover-remote-conversation" (peer session fallback))
(declare-function drover-remote-conversation-stop "drover-remote-conversation" ())
(defvar drover-goal-mode)
(declare-function drover-links-conversation "drover-links" (session))
(declare-function drover-links-link "drover-links" (conversation))
(declare-function drover-remote-push-start "drover-remote-push" (&optional restart))
(declare-function drover-remote-push-stop "drover-remote-push" ())
(declare-function drover-remote-push-available-p "drover-remote-push" ())
(declare-function drover-remote-push-on-request "drover-remote-push" (peer message reply))
(declare-function drover-remote-push-on-watch "drover-remote-push" (peer message reply))
(declare-function drover-remote-push-foreground "drover-remote-push" (peer on))
(declare-function drover-remote-push-detached "drover-remote-push" (peer))
(declare-function drover-remote-push-status "drover-remote-push" (peer))
(defvar drover-remote-push-endpoints)
(defvar spyglass-error-functions)
(defvar spyglass-share-state-functions)
(defvar spyglass-mirror-state-functions)
(defvar spyglass-input-function)
(defvar spyglass-input-connection)
(defvar spyglass-key-commands)
(defvar spyglass-mirror-mode-line-function)
(declare-function spyglass-default-input "ext:spyglass-owner" (kind value))
(declare-function comint-interrupt-subjob "comint" ())
(declare-function spyglass-share "ext:spyglass-owner" (&optional buffer &rest arguments))
(declare-function spyglass-share-of "ext:spyglass-owner" (buffer))
(declare-function spyglass-share-id "ext:spyglass-owner" (share))
(declare-function spyglass-shares "ext:spyglass-owner" ())
(declare-function spyglass-share-viewers "ext:spyglass-owner" (share))
(declare-function spyglass-share-buffer "ext:spyglass-owner" (share))
(declare-function spyglass-connection-peer-id "ext:spyglass-conn" (connection))
(declare-function spyglass-unshare "ext:spyglass-owner" (buffer-or-share))
(declare-function spyglass-open "ext:spyglass-mirror" (connection share-id &rest arguments))
(declare-function spyglass-close "ext:spyglass-mirror" (mirror-or-buffer))
(declare-function spyglass-mirror-state "ext:spyglass-mirror" (mirror-or-buffer))
(declare-function spyglass-mirror-closed-reason "ext:spyglass-mirror" (mirror-or-buffer))
(declare-function spyglass-mirror-connection "ext:spyglass-mirror" (mirror-or-buffer))
(declare-function spyglass-mirror-set-closed-reason "ext:spyglass-mirror" (mirror-or-buffer reason))
(declare-function spyglass-reconnect "ext:spyglass-conn" (connection &optional fresh))
(declare-function spyglass-connection-set-reconnect-delays "ext:spyglass-conn" (connection delays))
(declare-function spyglass-connection-next-attempt "ext:spyglass-conn" (connection))
(declare-function spyglass-file-transport "ext:spyglass-conn" (&optional file))
(declare-function spyglass-ssh-transport "ext:spyglass-conn" (host &rest arguments))
(declare-function spyglass-register-channel "ext:spyglass-channel" (name handler &rest arguments))
(declare-function spyglass-unregister-channel "ext:spyglass-channel" (name))
(declare-function spyglass-channel-decode "ext:spyglass-channel" (bytes))
(declare-function spyglass-channel-encode "ext:spyglass-channel" (message))
(declare-function spyglass-channel-send "ext:spyglass-channel" (connection channel message))
(declare-function spyglass-channel-request "ext:spyglass-channel"
                  (connection channel message callback &optional timeout))
(declare-function spyglass-wire-encode "ext:spyglass-wire" (value &optional depth))
(declare-function spyglass-wire-decode "ext:spyglass-wire" (data &optional depth))
(declare-function spyglass-wire-sanitize-string "ext:spyglass-wire" (string &optional depth))
(declare-function spyglass-wire-random-token "ext:spyglass-wire" ())
(declare-function spyglass-connection-ending "ext:spyglass-conn" (connection))
(declare-function treesit-language-available-p "treesit.c" (language &optional detail))
(declare-function markdown-ts-mode--initialize "markdown-ts-mode" ())
(declare-function opencode-fontify-markdown "opencode-render" (start end &optional loudly))
(defvar markdown-ts-hide-markup)
(defvar markdown-ts-enable-code-block-context-mode)
(defvar markdown-ts-enable-table-mode)
(defvar drover-links-remote-function)

;;;; Options

(defgroup drover-remote nil
  "Sessions of other hosts."
  :group 'drover
  :prefix "drover-remote-")

(defcustom drover-remote-peers nil
  "The hosts this Emacs exchanges sessions with, an alist (NAME . PROPERTIES).
NAME is the host's name, its `drover-host' there.  PROPERTIES is a plist:

 :label         How views name it unless `drover-host-labels' names it;
                NAME by default.
 :dial          Non-nil to connect to it; otherwise this Emacs waits for
                it to connect.
 :ssh           The host as SSH names it; NAME by default.
 :program       The SSH program, such as \"ssh\"; by default
                `drover-remote-ssh-program'.
 :args          More arguments of the SSH program, a list of strings.
 :registration  The file where spyglass registers its server there, as
                the host's shell names it; by default
                `spyglass-remote-registration-file'.
 :local         The registration file of a spyglass server of this
                host to connect to instead, without SSH: for another
                Emacs of this host.
 :access        What it may do with this host's sessions: `read', to
                list and read them; `act', to act on them too, but
                delete them; `full', to delete them too; `none',
                nothing: no subscription nor request is served it,
                while this host may still view and act on its sessions,
                for a host this one's sessions must not reach.
 :aliases       Other names of it, in links.
 :directories   Where its conversations go when cloned here: an alist
                (THEIRS . OURS) of directories, a directory of its
                under THEIRS cloned under OURS, the first matching;
                otherwise one under its home goes under this host's
                home.  See `drover-clone'.
 :viewer        Non-nil for a host owning no sessions, as a phone: this
                Emacs never subscribes to it, lists it in no view, and
                clones nothing to it.  A host whose drover tells the
                capability \"viewer\" is one too, as an Emacs setting
                `drover-remote-viewer' does.
 :heartbeat     Heartbeats of its connections, (INTERVAL . TIMEOUT) in
                seconds, instead of `drover-remote-heartbeat': a phone
                on a mobile network may be given longer.
 :resume        Seconds a connection it made waits for it to come back
                once its stream ended, its mirrors resuming, instead of
                spyglass's `spyglass-heartbeat-timeout'.
 :push-hold     Seconds of input in this Emacs during which pushes of
                what is new to it wait, instead of
                `drover-remote-push-hold'; a hold its phone asks for
                when it registers takes precedence.
 :tramp         How TRAMP reaches its files, a prefix put before their
                names there, such as \"/ssh:core:\": Magit opens the
                working tree of its sessions through it, from a review
                (see `drover-review-magit').

A host connecting under a name not here is refused, unless
`drover-remote-accept-unknown' says otherwise.  Change it, then call
`drover-remote-reconfigure' or enable `drover-remote-mode' again."
  :type '(alist :key-type (string :tag "Host")
                :value-type (plist :tag "Properties"))
  :group 'drover-remote)

(defcustom drover-remote-ssh-program "ssh"
  "The SSH program reaching peers whose :program is not set."
  :type 'string
  :group 'drover-remote)

(defcustom drover-remote-viewer nil
  "Non-nil when this Emacs owns no sessions, as the Emacs of a phone.
It tells its peers so (the capability \"viewer\"): they never subscribe
to it nor list it, as they would a peer configured :viewer there.  It
still views theirs, and writes the headings of their tasks it holds."
  :type 'boolean
  :group 'drover-remote)

(defcustom drover-remote-accept-unknown nil
  "What a host connecting under a name not in `drover-remote-peers' may do.
Nil refuses it; `read', `act' or `full' accept it with that access."
  :type '(choice (const :tag "Refuse" nil)
                 (const :tag "Read" read)
                 (const :tag "Act" act)
                 (const :tag "Full" full))
  :group 'drover-remote)

(defcustom drover-remote-standby-delay 30
  "Seconds a peer stays unreachable before this Emacs dials it again.
When both hosts dial, one connection is kept, the other closed: its
dialer stands by, and dials again once the kept connection has been
gone this long."
  :type 'number
  :group 'drover-remote)

(defcustom drover-remote-heartbeat '(5 . 20)
  "Heartbeats of the connections to peers, as (INTERVAL . TIMEOUT) in seconds.
A silent peer is dropped after TIMEOUT, and its sessions dimmed."
  :type '(cons (number :tag "Interval") (number :tag "Timeout"))
  :group 'drover-remote)

(defcustom drover-remote-request-timeout 20
  "Seconds a request to a peer, such as a recap, waits for its answer."
  :type 'number
  :group 'drover-remote)

(defcustom drover-remote-grace 5
  "Seconds a peer whose connection ended may take to connect again unnoticed.
When the connection a peer dialed ends, this host waits this long for
it to dial again before dimming its sessions: SSH connects again in
about a second, and a peer restarting its remote layer greets again
at once.  A peer saying its Emacs quits is dimmed at once."
  :type 'number
  :group 'drover-remote)

(defcustom drover-remote-fallback-delay 10
  "Seconds before this Emacs dials a peer whose own connection to it ended.
Only for a peer this Emacs dials too (:dial), the peer's connection being
the one kept: the peer dials again within seconds, as SSH and spyglass
retry after 0.2, 1, 2 and 5 seconds, so this Emacs dials only when it
did not.  A peer that said its Emacs quits is dialed after
`drover-remote-standby-delay' instead."
  :type 'number
  :group 'drover-remote)

(defcustom drover-remote-action-timeout 60
  "Seconds an action on a session of a peer waits for the owner's answer.
An action whose connection ends is asked again once connected anew, and
done once whatever: past this, its outcome is reported unknown."
  :type 'number
  :group 'drover-remote)

(defcustom drover-remote-backoff '(0.2 1 2 5 10 30 60 120 240 300)
  "Seconds before each attempt to reach again a peer this Emacs dials.
The Nth attempt after its connection broke waits the Nth delay, those
after the last its delay: a peer switched off for the night is tried
every five minutes, not every thirty seconds, each attempt through SSH
starting a process.  The delays start over as the network changes or
the machine wakes from sleep (see `drover-remote-lookout-interval'), and
when `drover-remote-check' is called."
  :type '(repeat number)
  :group 'drover-remote)

(defcustom drover-remote-lookout-interval 15
  "Seconds between two looks at the network, for peers backing off.
A change of this host's network addresses, or a gap between two looks
far longer than this, as after sleep, has peers still unreachable tried
again at once, their delays starting over."
  :type 'number
  :group 'drover-remote)

(defcustom drover-remote-open-timeout 10
  "Seconds opening a peer's terminal waits for its owner's answer."
  :type 'number
  :group 'drover-remote)

(defcustom drover-remote-resume-timeout 60
  "Seconds opening a peer's conversation waits for its owner to resume it.
Its owner starts its front end, as opening it there would, then shares
its terminal."
  :type 'number
  :group 'drover-remote)

(defcustom drover-remote-unshare-delay 60
  "Seconds a terminal this host shared stays shared once no peer mirrors it.
A peer opening it again meanwhile mirrors it at once."
  :type 'number
  :group 'drover-remote)

(defconst drover-remote-protocol 1
  "The version of drover's protocol between hosts.
Peers of the same version understand each other; what a drover adds is
told in the greeting's capabilities (`drover-remote-capabilities'), and
a host telling fewer runs an older drover, refused until it is updated
\(see `drover-remote--on-hello').")

(defvar drover-remote--acting-peer nil
  "The name of the peer whose action this host performs, while it does.")

(defvar drover-remote--acting-still #'always
  "Function telling whether the action this host performs awaits its outcome.
Bound while the action is started, for what goes on past it: past its
deadline, the peer was told it failed.")

(defconst drover-remote-capabilities
  '("actions" "bye" "grant" "mirror" "opencode" "unsent" "search" "clone" "review" "new" "usage" "task"
    "push" "opts" "dirs" "conv" "jobs" "queued" "changes" "wrap-up" "send-archived" "waits" "handed"
    "search-query" "prompts" "permissions" "jobs-when" "goals" "task-agent" "items" "handoff"
    "dismiss" "session-ops" "jobs-fire" "task-of" "sweep" "file" "attach" "fanout" "headings" "unask"
    "handoff-lines" "jobs-handoff" "automations" "owners" "jobs-chain" "stall" "drafts" "routines"
    "draft-files" "send-user" "draft-to" "budgets" "model-ids" "work-through" "notice" "received")
  "What this drover adds to its protocol's version, told in its greeting.
\"actions\": it performs actions on its sessions for its peers, and
tells which each session allows; \"bye\": its farewells say why it goes
\(`restart', `quit', `off' or `dropped'), only those for good closing a
peer; \"grant\": it tells each peer the access it grants it;
\"mirror\": it shares the terminals and shells of its sessions with the
peer opening them, resuming a conversation first when asked;
\"opencode\": it relays its OpenCode service to its peers, as their
access allows, for their opencode.el to open its sessions in full
buffers; \"unsent\": it takes what a buffer the peer mirrors held unsent
as it closed, as archiving closes it, for the peer's kill ring;
\"search\": it searches what was said in its sessions for its peers,
with its own backends, sending the matches as they come; \"clone\": it
exports its conversations for its peers to clone, and takes clones of
theirs from peers of full access; \"review\": it tells the changes its
sessions made, as `drover-review' shows them, for its peers to review;
\"new\": it starts sessions for its peers of act or full access, in
directories of its own they choose among those it lists, on its own
engines' agents and models, which it tells them; \"push\": it pushes
a phone, a peer owning no sessions, what needs the user while it is not
connected, encrypted, through the endpoint and with the key the phone
gave it (see drover-remote-push.el); \"opts\": it tells a session's
agent, model and effort and those its engine offers (request `opts'),
applies others to it (action `options') or before a prompt (`send'
with options), and lists the directories its sessions ran in (request
`dirs'), for a phone to start sessions in; \"conv\": it tells what
was said in a session as entries, read from what its engine records,
pages from the end (request `cv') and lines appended as they come
\(request `cvs', messages `cvd' and `cve', `cvc' stopping it); \"jobs\":
it tells its queue of scheduled prompts as it changes (request and
message `jobs'), the events a prompt may wait for (`triggers'), and
schedules, cancels and retries prompts for its peers (`schedule',
`unschedule', `retry'), delivering them out of every window;
\"task\": it starts
tasks in its own repositories for its peers of act or full access, and
finishes them for those of full access (see `drover-task'); \"queued\":
the answer to an action `send' tells, by session, why a prompt its
session could not take now waits in its queue of prompts (:queued),
rather than say it went in, and it sends such a peer no message `note'
of it; \"changes\": it reads what its sessions changed in all their
turns from its engines (see `drover-changes'), for those a peer shows
\(message `chg', the keys of the sessions), and tells them in their
records (:changes, the lines added and removed and the files) and the
files in their recaps (:files); \"wrap-up\": it wraps its sessions up
for its peers (action `wrap-up', see `drover-wrap-up'), telling the
peer that asked how each ended in a message `note'; \"send-archived\":
it takes a prompt (action `send', and `options' before it) for the
archived sessions it sent the peer (message `fetched'), whether or not
its own lists fetched them, offering it (:ops) only for those that may
take one (see `drover-archived-takes-prompt-p'); \"waits\": the answer to
an action `send' tells, by session, whether the session waited on a
request of the user's as the prompt went (:waits), so that the peer
leaves its buffers shown (see `drover-hold-handed-off'); \"handed\": it
takes a message `handed', the key of a session of the peer and how the
turn went (prompt or answer), which the peer sends as its user's input
in a mirror of the session hands it its turn (see
`drover-input-peer'); \"search-query\": the text of a request `search'
is a query, as `drover-query-parse' reads it, which it evaluates over
each of its sessions as a whole, rather than a phrase; \"prompts\": it
reads the prompts its user sent its sessions over a period from its
own engines (request `prompts', see `drover-prompts') and sends them;
\"permissions\": it reads the permission prompts its agents gave over a
period from its ledger (request `permissions', see
`drover-permissions') and sends them; \"jobs-when\": a request
`schedule' may tell when as text (:w), read here as this host's own
scheduling reads it, recurring or after one of its events, with what
the event concerns (:ar) and who asked on the peer (:by); \"goals\":
it runs goals on its sessions for its peers, tells them as they change
\(requests `goals', `goal-checks', `goal-set' and `goal-act', message
`goals'), and starts a task's session under one (see
`drover-remote-goal'); \"task-agent\": a request `task' starting a
session may name the agent it runs (:agent), refused when its harness
does not offer it; \"items\": it keeps the lists of the items of its
sessions for its peers (see `drover-remote-items'): it tells one
\(request `items'), each list as it changes (message `items'), says
where an item goes
\(`items-goes'), applies the choices, with the places of headings by
their Org IDs (`items-apply'), keeps the items an agent of the peer
gives (`items-set'), and offers places to a peer reading none
\(`items-places'); \"handoff\": it notes, for a peer whose user quoted
one of its sessions in a prompt sent elsewhere, that the piece quoted
was handed over (request `handoff', see `drover-remote-handoff'),
replaces the lines /handoff of a prompt a peer asks it to (:handoff of
an action `send'), keeps the session an item is given with (:session of
`items-set'), and tells the status of a session's turn when its status
shows another (:turn of a record); \"dismiss\": it dismisses the
requests a session waits on for its peers (action `dismiss', offered by
the op of that name), and takes, with a prompt (action `send'), what to
do when its session waits on its user (:pending, \"dismiss\" to dismiss
the requests first, \"queue\" to have it wait behind them, see
`drover-pending'); \"session-ops\": the answer to an
action may carry what it returned (:data), by session, and it forks
its sessions in no window (action `fork', the fork's key in :data),
compacts them (`compact'), takes back the prompts they hold unsent
\(`withdraw', their text in :data), offered only while a session holds
some, and summarizes them anew (`summarize'), each offered in a
record's :ops when it may; \"jobs-fire\": it takes a request
`fire', an event it shares with its peers that happened on the peer
\(:shared of `drover-schedule-define-trigger'), releasing the prompts
waiting for it here, and its records of scheduled prompts tell what an
event concerns as the event takes it (:av), the copies a watch or a
recurring prompt sent (:fi) and the runs skipped (:sk) (see
`drover-remote-schedule'); \"task-of\": a record tells the Org
ID of the task its session serves, as this host finds it from its
worktree and first prompt (:task, see `drover-task-id-of'), sent again
when it changes; \"sweep\": it lists the worktrees of its repositories
that may go for its peers of full access (a request `task' of :kind
`sweep'), and removes one they name (:kind `sweep-remove'), as
finishing a task cleans its place up (see `drover-task-sweep'); 
\"file\": it sends the text of a
file a review of one of its sessions names (request `file'), read
there, for its peers to visit (see `drover-review-visit'); \"attach\":
an action `send', and a request `new', may carry the files of the
prompt's attachments (:files, [NAME BASE64] each), which it keeps for
`drover-remote-attachment-days' and gives the session's backend as its
own attachments, or names in the prompt's text; \"fanout\": a request
`task' of kind \"fanout\" has it fan out a task of the peer working
in a worktree here, or a task's new worktree, of the attempts the peer
chose, as `drover-fanout' does (see `drover-fanout-remote-answer'),
telling where each works in requests `task-write', which the peer
writes on the task's heading, kept here until it does (see
`drover-remote-writes'); a request `fanout' tells such a fan-out drawn
as here, and checks, diffs, summarizes, keeps and adds its attempts
for the peer (see `drover-fanout-remote-act'), telling it in a message
`fanout-changed' as such a fan-out changes; \"headings\": it writes the
headings of tasks for its peers, whichever asked the fan-out: it tells
whether it holds the heading of a task (request `heading'), and takes
its writes (`task-write', :for naming the host the fan-out runs for)
from a peer of act or full access, as `drover-task-remote-write'
allows (see `drover-remote-writes'); \"unask\": it stops reading for
a request `prompts', `permissions', `routines' or `cv' once the peer
no longer wants the answer, as a message `unask' tells, naming the
request's :ask, as it stops once the stream that asked ends (see
`drover-remote--read-for'); \"handoff-lines\": it replaces the lines
/handoff of the prompt of a request `new', and of a request `schedule',
when the peer asks it (:handoff true), as it does those of an action
`send', with its own instruction: those of a session it starts before
the session takes its prompt, those of a prompt it keeps as the prompt
goes, not as it is scheduled (see `drover-remote-handoff-expand' and
:handoff-lines of a prompt of `drover-schedule'); \"jobs-handoff\": a
request `schedule' may name the sessions its prompt quotes (:tell,
each its :key, its :host when another host runs it, and the :piece
quoted from it), which it tells once the prompt went that their pieces
were handed over, as it tells those its own user's prompt quotes: one
of its own in its list and with a notice, one of another host through
that host's request `handoff' (see `drover-remote-schedule--told');
\"automations\": it tells the automations its agent services run by
themselves, such as OpenCode's (request `automations', answered that
nothing changed to a peer telling what it holds), tells one whole,
pauses, resumes and runs it for its peers of act or full access, and
deletes it or replaces it with one changed for those of full access
\(request `automation', see `drover-remote-automations'); \"owners\":
it tells who owns the open work it holds that a peer's agent would act
on (request `owners', see `drover-remote-owners'): the items of its
lists a session took, the tasks as it knows the sessions serving them;
\"jobs-chain\": a request `schedule' may name prompts to follow its
own (:then), each sent once the turn the one before it starts ended,
which it schedules with it or not at all, and its jobs name the prompt
a follower waits for the turn of (:fo of :w, see
`drover-schedule-add-followers'); \"stall\": it watches its sessions for
stalls (see `drover-stall-mode'), its records telling the choice of each
conversation (:unwatched), and keeps the choice for its peers (action
`stall-watch');
\"drafts\": it tells the drafts of messages its sessions' agents wrote
\(request `drafts', each list as it changes in a message `drafts'),
does what the peer's user does to one, editing, approving, discarding
or sending it (`drafts-act'), and sends from here a draft written on
the peer (`draft-deliver'), as a Slack message goes from the host whose
Slack works (see `drover-remote-drafts'); \"routines\": it reads the
routines of its agents over a period, its services' automations and
its queue's prompts that come back, with their runs and what each
run's turn cost (request `routines', see `drover-routines'), and sends
them; \"draft-files\": the drafts it tells name the files each carries,
it removes one for the peer's user (`drafts-act' `remove-file'), and a
draft it sends from here, or has a peer send, carries its files' bytes
\(`draft-deliver'); \"send-user\": a prompt the peer's user wrote (an action
`send' with :user true) counts as the user's here, as if typed here:
it approves the drafts its first line names, and the answer tells, by
session, those it approved and those it named saying more (:data, of
:approved and :nearly, and of :plans, those of them that are plans);
\"draft-to\": it changes where a draft goes for the peer's user
\(`drafts-act' `edit-to'); \"budgets\": it tells
the spend caps it owns, read from its sources, and the thresholds it told
the user of, followed as they change (request and message `budgets',
see drover-remote-budget.el); \"model-ids\": each model it tells
\(requests `catalogs' and `opts') carries the identity it shares with
the same model of other providers (:lid) and the provider serving it
\(:sp), for a peer to choose a model, then its provider, as the prompt
does (see `drover-remote--wire-model'); \"work-through\": it has a
session list its items, then work through them, for its peers (action
`work-through', see `drover-items-work-through'), the answer telling
the prompts it sends (:data); \"notice\": it gives one of its sessions
a notice for a peer (request `notice', see `drover-remote-notice');
\"received\": an action `send' may name the run of the scheduled prompt
it carries (:run), the answer to an action tells, by session, when a
failure is sure to have sent nothing (:fact, \"unsent\", or \"refused\"
when trying again would not help), a prompt whose sending failed
otherwise than refused goes on from its queue, and it tells whether a
conversation of its own got a prompt a peer may have sent it (request
`received', see `drover-remote-schedule-received').
Told with them,
\"viewer\" says this
Emacs owns no sessions (see `drover-remote-viewer').")

(defconst drover-remote-action-batch 100
  "Sessions at most in one request of an action on a peer's sessions.")

(defconst drover-remote-capabilities-limit 64
  "Capabilities at most taken of a peer's greeting.
Above the number `drover-remote-capabilities' holds: a peer's greeting
was once cut to 16, and the capabilities told last went unseen.")

(defconst drover-remote-history-size 64
  "Events of its link each peer keeps, the oldest going first.")

(defconst drover-remote-outcomes 256
  "Outcomes of the actions peers asked that this host keeps, by identifier.
An action asked again, its answer lost with its stream, gets its outcome
rather than run twice.")

(defconst drover-remote-prompt-limit 262144
  "Characters at most of a prompt sent to a session of a peer.")

(defconst drover-remote-attachment-count 16
  "Files at most a prompt carries to a session of a peer.")

(defconst drover-remote-attachment-limit (* 8 1024 1024)
  "Bytes at most of the files a prompt carries to a session of a peer, in all.
In base64 in its request, which spyglass sends in chunks, a third more,
well within `spyglass-channel-max-size'.")

(defcustom drover-remote-attachment-days 7
  "Days the files the prompts of peers carried stay on this host.
They are kept in `drover-state-directory', under remote-attachments/,
for the agents given them to read, later in their conversations too."
  :type 'number
  :group 'drover-remote)

(defconst drover-remote-channel "drover"
  "The spyglass channel drover talks on.")

(defconst drover-remote--share-prefix "drover/"
  "What the identifiers of the terminals this host shares begin with.")

(defconst drover-remote-batch 100
  "Records at most in one message of a snapshot or an update.")

(defconst drover-remote-window 4
  "Messages of a batch sent to a peer and not acknowledged, at most.")

(defconst drover-remote-tombstones 4096
  "Sessions gone whose revisions the owner keeps, for peers coming back.")

(defcustom drover-remote-apply-slice 0.008
  "Seconds a slice installing records received may take."
  :type 'number
  :group 'drover-remote)

(defcustom drover-remote-send-slice 0.004
  "Seconds a slice serializing records to send may take."
  :type 'number
  :group 'drover-remote)

(defconst drover-remote--name-regexp "\\`[A-Za-z0-9][A-Za-z0-9._-]\\{0,63\\}\\'"
  "What a host's name may be.")

(defconst drover-remote--symbol-regexp "\\`[a-z][a-z0-9:_-]\\{0,47\\}\\'"
  "What the name of a backend or an engine received may be, to be interned.")

;;;; State

(cl-defstruct (drover-remote--peer (:constructor drover-remote--peer-make)
                                   (:copier nil))
  "A host this Emacs exchanges sessions with."
  (name nil :documentation "Its name.")
  (properties nil :documentation "Its entry of `drover-remote-peers', a plist.")
  (ephemeral nil :documentation "Non-nil for a host accepted though not configured.")
  (backend nil :documentation "The symbol of its proxy backend, remote:NAME.")
  (records nil :documentation "Its sessions here, by the owner's key.")
  (dialed nil :documentation "The connection this Emacs dialed to it, or nil.")
  (candidates nil :documentation "Connections it greeted on, as (CONNECTION . HELLO).")
  (connection nil :documentation "The connection kept, or nil.")
  (state 'waiting :documentation "connecting, open, reconnecting, waiting or closed.")
  (heard nil :documentation "When it was last heard from, a float time.")
  (error nil :documentation "The last error, a line, or nil.")
  (epoch nil :documentation "The owner's epoch of the records held.")
  (rev nil :documentation "The owner's revision the records are at.")
  (stale nil :documentation "Non-nil while its records are stale.")
  (queue nil :documentation "Messages received and not applied, oldest first.")
  (position 0 :documentation "Records of the first message of QUEUE applied.")
  (worker nil :documentation "Timer applying the queue.")
  (snapshot nil :documentation "Hash table of the keys a snapshot in progress listed.")
  (standby nil :documentation "Timer dialing it again.")
  (prefetch nil :documentation "Keys of records whose details to fetch, and its timer.")
  (fetches nil :documentation "Older and archived sessions asked for, as (KIND GENERATION CALLBACK TABLE).
TABLE holds, by source, the records each of the owner's backends answered.")
  (asks nil :documentation "Requests whose stream ended before their answer, to ask again.
Each is (MESSAGE CALLBACK DEADLINE), oldest first.")
  (stats nil :documentation "Counters and measures, a plist.")
  (caps nil :documentation "The capabilities its drover told, strings, or nil until it greets.")
  (granted nil :documentation "The access it grants this host, a symbol, or nil when untold.")
  (history nil :documentation "Events of its link, newest first (see `drover-remote--history-add').")
  (error-time nil :documentation "When the last error happened, a float time.")
  (bye nil :documentation "Its last farewell, as (KIND WHY TIME), or nil.")
  (grace nil :documentation "Timer dimming its sessions once its connection did not come back.")
  (outbox nil :documentation "Actions to send, newest first, as (ACTION KEY ARGS THEN ELSE).")
  (flusher nil :documentation "Timer sending the actions of OUTBOX.")
  (ops nil :documentation "What the owner allows of each session, a list of strings, by its key.")
  (settable nil :documentation "Which of its options the owner can change of each session, by its key.
Each a list of :agent, :model and :variant; a key absent when the owner
told nothing of it.")
  (serial 0 :documentation "The number of the last action sent.")
  (awaited nil :documentation "Records awaited, as (KEY THEN ELSE TIMER), KEY the owner's.
See `drover-remote--await-record'.")
  (mirrors nil :documentation "The buffers mirroring its sessions' terminals here, by the owner's key.")
  (reach nil :documentation "How this host last dialed it, a plist (see `drover-remote--reach').")
  (rows (make-hash-table :test #'equal)
        :documentation "Its older and archived sessions decoded, by list held.
See `drover-remote--held-rows'."))

(cl-defstruct (drover-remote--sub (:constructor drover-remote--sub-make)
                                  (:copier nil))
  "A peer subscribed to this host's sessions, on one connection."
  (connection nil :documentation "The connection it subscribed on.")
  (peer nil :documentation "Its name.")
  (held nil :documentation "The revision it holds once a snapshot or update was sent.")
  (dirty nil :documentation "Hash table of the keys changed since last sent.")
  (kind nil :documentation "The batch being sent: `snap', `up', `sum' while it is compared, or nil.")
  (keys nil :documentation "Keys of the batch not sent yet.")
  (from nil :documentation "The revision the batch goes from.")
  (to nil :documentation "The revision the batch goes to.")
  (first nil :documentation "Non-nil until the batch's first message is sent.")
  (sent 0 :documentation "The last message number sent.")
  (acked 0 :documentation "The last message number acknowledged.")
  (timer nil :documentation "Timer sending what is due.")
  (stats nil :documentation "Counters and measures, a plist.")
  (hashed nil :documentation "Non-nil when it holds the records it takes by their fingerprints.")
  (digests nil :documentation "The digests of what it holds, a vector, until compared.")
  (summed nil :documentation "Sessions of the batch encoded to compare (see `drover-remote--summed').")
  (packs nil :documentation "Messages of the batch not sent yet (see `drover-remote--differing')."))

(cl-defstruct (drover-remote--state (:constructor drover-remote--state-make)
                                    (:copier nil))
  "Everything the remote layer keeps."
  ;; First, whatever the version: see `drover-layout-current-p'.
  (stamp (drover-layout 'drover-remote--state 'drover-remote--peer 'drover-remote--sub
                        'drover-session)
         :documentation "The layouts of the types it was made of.")
  (peers (make-hash-table :test #'equal) :documentation "Peers by name.")
  (order nil :documentation "Names of the peers, in the order configured.")
  (hellos (make-hash-table :test #'eq :weakness 'key)
          :documentation "The greeting of each connection's peer, a plist, by connection.
With :granted once the peer granted access on it.")
  (subs (make-hash-table :test #'eq :weakness 'key)
        :documentation "Peers subscribed, by connection.")
  (streams (make-hash-table :test #'eq :weakness 'key)
           :documentation "How many streams each connection had begun or ended, by connection.")
  (epoch nil :documentation "This host's epoch, made anew each time the mode starts.")
  (rev 0 :documentation "This host's last revision.")
  (revs (make-hash-table :test #'equal) :documentation "Revision of each session served, by key.")
  (sent (make-hash-table :test #'equal)
        :documentation "What each session served was last, as (RECORD . PARENT-KEY), by key.")
  (unrecorded (make-hash-table :test #'equal)
              :documentation "What each session served last told beyond its record's slots, by key.
See `drover-remote--unrecorded'.")
  (tombs (make-hash-table :test #'equal) :documentation "Revision each key went at, by key.")
  (tomb-order nil :documentation "The tombstones, oldest first, as a queue (HEAD . TAIL).")
  (tomb-count 0 :documentation "How many tombstones are kept.")
  (floor 0 :documentation "The revision before which tombstones were dropped.")
  (unsynced t :documentation "Non-nil when changes went unnoted, no peer subscribed.")
  (started-server nil :documentation "Non-nil when the mode started spyglass's server.")
  (outcomes (make-hash-table :test #'equal)
            :documentation "Actions peers asked, by identifier, as (DONE . VALUE).
DONE nil: VALUE lists the replies awaiting it; t: VALUE is its outcome.")
  (outcome-order nil :documentation "The identifiers of OUTCOMES, newest first.")
  (tasks nil :documentation "Actions peers asked being performed, oldest first.")
  (runner nil :documentation "Timer performing TASKS.")
  (flight 0 :documentation "Operations of TASKS whose backends have not answered.")
  (watch nil :documentation "Timer failing the operations of TASKS not answered in time.")
  (asked (make-hash-table :test #'eq :weakness 'key)
         :documentation "Greetings asked of each connection's peer and not received, by connection.")
  (shares (make-hash-table :test #'equal)
          :documentation "Terminals this host shares with peers, by share identifier.
Each a plist: :buffer, :key, the session's, :viewers, the peers that
asked, as (LINK . NAME), LINK their connection's `drover-link', and
:timer, unsharing it once no peer mirrors it.")
  (network nil :documentation "This host's network addresses at the last look, and when, as (TIME . ADDRESSES).")
  (served (make-hash-table :test #'equal)
          :documentation "The archived sessions this host last sent its peers, by source.
Each source, \"drover\" or a backend's name, holds a hash table of its
records by key, those its last answer to a fetch held (see
`drover-remote--served-archived').")
  (task-timer nil :documentation "Timer noting anew the sessions served once their tasks may have changed."))

(drover-note-layout 'drover-remote--peer 'drover-remote--sub 'drover-remote--state)

(defvar drover-remote--state nil
  "The state of the remote layer while `drover-remote-mode' is on.")

(defvar drover-remote--renewal nil
  "Timer restarting the remote layer whose state another version made, or nil.")

(defun drover-remote--current ()
  "Return the state of the remote layer, or nil when it does not run.
A state made by another version of drover, as drover's files loaded
anew while the mode ran leave it, is nil here: the layer restarts in
place from a timer (see `drover-remote--renew'), unless the mode is
turned on again first, as a package reloading drover does."
  (when drover-remote--state
    (if (drover-layout-current-p drover-remote--state 'drover-remote--state)
        drover-remote--state
      (unless (memq drover-remote--renewal timer-list)
        (setq drover-remote--renewal (run-at-time 0 nil #'drover-remote--renew)))
      nil)))

(defun drover-remote--renew ()
  "Restart the remote layer in place when another version of drover made its state.
From the timer `drover-remote--current' arms: what that state holds is
carried over and stopped as a restart (see `drover-remote--carry'), and
the layer starts anew."
  (drover-with-reporting "remote restart"
    (setq drover-remote--renewal nil)
    (when (and drover-remote--state
               (not (drover-layout-current-p drover-remote--state 'drover-remote--state)))
      (drover-stale-layout "the state of the remote layer")
      (if (bound-and-true-p drover-remote-mode)
          (drover-remote--restart)
        (drover-remote--stop)))))

(defun drover-remote--peer-blank ()
  "Return a peer whose tables are made, its other slots as made by default."
  (drover-remote--peer-make :records (make-hash-table :test #'equal)
                            :ops (make-hash-table :test #'equal)
                            :settable (make-hash-table :test #'equal)
                            :mirrors (make-hash-table :test #'equal)))

(defun drover-remote--carry (state)
  "Return STATE, the remote layer's, in the layouts of drover's types now, or nil.
STATE itself when current.  Made by another version of drover, as one
running while drover's files loaded anew, it is carried over by the
names of its slots, its peers and subscriptions too (see
`drover-layout-carry'), so that the layer stops it as it stops its own:
its peers told, the connections it dialed closed, its timers cancelled.
Nil for none, or one whose layouts are not known.  The structures
carried over share what STATE's held, and are not what its timers and
callbacks lead to: only stopping them is right."
  (when-let* ((carried (drover-layout-carried state 'drover-remote--state #'drover-remote--state-make)))
    (if (eq carried state)
        state
      (let ((layout (aref state 1))
            (peers (make-hash-table :test #'equal))
            (subs (make-hash-table :test #'eq :weakness 'key)))
        (when (hash-table-p (drover-remote--state-peers carried))
          (maphash (lambda (name peer)
                     (when-let* ((peer (drover-layout-carry peer 'drover-remote--peer layout
                                                            (drover-remote--peer-blank))))
                       (puthash name peer peers)))
                   (drover-remote--state-peers carried)))
        (when (hash-table-p (drover-remote--state-subs carried))
          (maphash (lambda (connection sub)
                     (when-let* ((sub (drover-layout-carry sub 'drover-remote--sub layout
                                                           (drover-remote--sub-make
                                                            :dirty (make-hash-table :test #'equal)))))
                       (puthash connection sub subs)))
                   (drover-remote--state-subs carried)))
        (setf (drover-remote--state-peers carried) peers
              (drover-remote--state-subs carried) subs)
        carried))))

(defun drover-remote--stat (object key &optional amount)
  "Add AMOUNT, 1 by default, to counter KEY of OBJECT, a peer or a sub."
  (if (drover-remote--peer-p object)
      (setf (drover-remote--peer-stats object)
            (plist-put (drover-remote--peer-stats object) key
                       (+ (or (plist-get (drover-remote--peer-stats object) key) 0) (or amount 1))))
    (setf (drover-remote--sub-stats object)
          (plist-put (drover-remote--sub-stats object) key
                     (+ (or (plist-get (drover-remote--sub-stats object) key) 0) (or amount 1))))))

(defun drover-remote--stat-max (object key value)
  "Keep the largest VALUE seen as KEY of OBJECT, a peer or a sub."
  (if (drover-remote--peer-p object)
      (when (> value (or (plist-get (drover-remote--peer-stats object) key) 0))
        (setf (drover-remote--peer-stats object)
              (plist-put (drover-remote--peer-stats object) key value)))
    (when (> value (or (plist-get (drover-remote--sub-stats object) key) 0))
      (setf (drover-remote--sub-stats object)
            (plist-put (drover-remote--sub-stats object) key value)))))

(defun drover-remote--peer (name)
  "Return the peer called NAME, or nil."
  (when-let* ((state (drover-remote--current)))
    (gethash name (drover-remote--state-peers state))))

(defun drover-remote--peers ()
  "Return the peers, in the order configured."
  (when-let* ((state (drover-remote--current)))
    (delq nil (mapcar (lambda (name) (gethash name (drover-remote--state-peers state)))
                      (drover-remote--state-order state)))))

(defun drover-remote--find-peer (name)
  "Return the peer NAME names, by its name or an alias, ignoring case, or nil."
  (and (stringp name)
       (seq-find (lambda (peer)
                   (seq-some (lambda (candidate)
                               (and (stringp candidate) (string-equal-ignore-case candidate name)))
                             (cons (drover-remote--peer-name peer)
                                   (plist-get (drover-remote--peer-properties peer) :aliases))))
                 (drover-remote--peers))))

(defun drover-remote--label (peer)
  "Return how views name PEER."
  (let ((label (plist-get (drover-remote--peer-properties peer) :label)))
    (drover-host-label (drover-remote--peer-name peer)
                       (if (and (stringp label) (not (string-empty-p label)))
                           label
                         (drover-remote--peer-name peer)))))

(defun drover-remote--access (peer)
  "Return what PEER may do with this host's sessions, a symbol.
One of `none', `read', `act' and `full'; `read' when its configuration
names none of them."
  (let ((access (plist-get (drover-remote--peer-properties peer) :access)))
    (if (memq access '(none read act full)) access 'read)))

(defun drover-remote--viewer-p (peer)
  "Return non-nil when PEER owns no sessions, as a phone.
So its configuration says (:viewer), or its drover told it (the
capability \"viewer\"): this host never subscribes to it, nor lists it."
  (or (and (plist-get (drover-remote--peer-properties peer) :viewer) t)
      (and (member "viewer" (drover-remote--peer-caps peer)) t)))

(defun drover-remote--heartbeat (peer)
  "Return PEER's heartbeats, (INTERVAL . TIMEOUT) in seconds.
Its :heartbeat when that makes one, else `drover-remote-heartbeat'."
  (let ((own (plist-get (drover-remote--peer-properties peer) :heartbeat)))
    (if (and (consp own) (numberp (car own)) (numberp (cdr own)) (< 0 (car own) (cdr own)))
        own
      drover-remote-heartbeat)))

(defun drover-remote--set-resume (peer connection)
  "Give CONNECTION, which PEER made, the resume window of PEER's :resume.
Only a connection the peer dialed waits for it to come back; a spyglass
without resume windows of connections keeps its own."
  (let ((resume (plist-get (drover-remote--peer-properties peer) :resume)))
    (when (and (numberp resume) (> resume 0)
               (not (spyglass-connection-transport connection))
               (fboundp 'spyglass-connection-set-resume))
      (spyglass-connection-set-resume connection resume))))

(defun drover-remote--allows-p (access action)
  "Return non-nil when ACCESS, `read', `act' or `full', allows ACTION, a string."
  (pcase access
    ('full t)
    ('act (not (equal action "delete")))
    (_ nil)))

(defconst drover-remote-history-line 200
  "Characters at most of an entry of a peer's history.")

(defconst drover-remote-history-action-line 600
  "Characters at most of an entry of a peer's history naming an action's sessions.
Room for some eight sessions, each its key and its title: a request on
more names the others in entries of their own, or counts them (see
`drover-remote--note-action').")

(defun drover-remote--history-add (peer kind text &optional limit same)
  "Note in PEER's history an event of KIND, a symbol, told by TEXT.
TEXT is kept on one line of LIMIT characters at most,
`drover-remote-history-line' by default.  The history keeps
`drover-remote-history-size' events, as (TIME KIND TEXT COUNT FIRST
SAME): an event as the last one, of its kind and text, as each failed
attempt to reach a peer away for the night, is counted there, COUNT
times since FIRST, rather than push the others out.  SAME, when given,
is what tells an event the same as the last in place of its text: a
prompt sent a session again is counted, its entry telling the last
request."
  (when peer
    (let* ((text (drover-bound-line text (or limit drover-remote-history-line)))
           (now (float-time))
           (last (car (drover-remote--peer-history peer))))
      (if (and last (eq (nth 1 last) kind)
               (if same (equal (nth 5 last) same) (equal (nth 2 last) text)))
          (setcar (drover-remote--peer-history peer)
                  (list now kind text (1+ (or (nth 3 last) 1)) (or (nth 4 last) (nth 0 last)) same))
        (let ((history (cons (list now kind text 1 now same) (drover-remote--peer-history peer))))
          (when (> (length history) drover-remote-history-size)
            (setcdr (nthcdr (1- drover-remote-history-size) history) nil))
          (setf (drover-remote--peer-history peer) history))))))

(defun drover-remote--event (peer kind format-string &rest args)
  "Note in PEER's history an event of KIND, a symbol.
FORMAT-STRING and ARGS tell it (see `drover-remote--history-add')."
  (drover-remote--history-add peer kind (apply #'format format-string args)))

(defconst drover-remote--named-actions '("delete" "archive" "unarchive" "send")
  "The actions whose every session a peer's history names.
In as many entries as it takes: what deleted a session, archived it or
sent it a prompt must be told from the history.  Any other action names
the sessions that fit in one entry, and counts the others.")

(defun drover-remote--session-name (key &optional title)
  "Return how a peer's history names the session KEY, titled TITLE.
KEY is (BACKEND . ID) on the host that runs it, written BACKEND/ID, as
the tools name a session there, and the same on both hosts; TITLE, when
it has one, follows in quotes, 60 characters at most."
  (let ((title (and title (drover-bound-line (format "%s" title) 60))))
    (concat (if (and (consp key) (car key))
                (drover-bound-line (format "%s/%s" (car key) (cdr key)) 120)
              "?")
            (if title (format " \"%s\"" title) ""))))

(defun drover-remote--note-action (peer lead action id sessions)
  "Note in PEER's history an action on sessions, and the request asking it.
LEAD tells who asked, as \"asked to\" for an action PEER asked of this
host and \"asked it to\" for one this host asked of PEER; ACTION is the
action, ID the identifier of the request, the same on both hosts, and
SESSIONS the sessions, each (KEY . TITLE), named as
`drover-remote--session-name' names them.  An entry holds
`drover-remote-history-action-line' characters at most.  The sessions
that do not fit are named in entries that follow, by their keys alone,
for the actions of `drover-remote--named-actions', and counted for the
others: a hundred sessions archived take some eight entries.  The same
action asked again of the same sessions is counted on its entry, which
tells the last request."
  (let* ((count (length sessions))
         (head (format "%s %s %d session%s, request %s: " lead action count (if (= count 1) "" "s") id))
         (all (member action drover-remote--named-actions))
         (same (list lead action (mapcar #'car sessions)))
         (left sessions)
         (first t))
    (while (or first left)
      (let ((text (if first head (format "request %s, to %s, %d more: " id action (length left))))
            (fitted 0)
            (name nil))
        ;; One at least, cut by the entry's bound if it must be.
        (while (and left
                    (setq name (drover-remote--session-name (caar left) (and first (cdar left))))
                    (or (zerop fitted)
                        (<= (+ (length text) (length name) 2 (if (cdr left) 12 0))
                            drover-remote-history-action-line)))
          (setq text (concat text (if (zerop fitted) "" "; ") name)
                left (cdr left)
                fitted (1+ fitted)))
        (when (and left (not all))
          (setq text (format "%s; +%d more" text (length left))
                left nil))
        (drover-remote--history-add peer 'act text drover-remote-history-action-line (and first same))
        (setq first nil)))))

(defun drover-remote--note-failures (peer lead action id names outcomes)
  "Note in PEER's history the sessions a request did not act on, and why.
LEAD is as \"did not\"; ACTION, ID and NAMES are as for
`drover-remote--note-action', NAMES the keys alone; OUTCOMES holds, for
each session in order, t for one acted on, else a line telling why not.
Nothing is noted when every session was acted on."
  (let ((failed (seq-filter #'identity
                            (seq-mapn (lambda (name outcome)
                                        (and (not (eq outcome t))
                                             (format "%s: %s" name
                                                     (or (drover-bound-line (format "%s" (or outcome "failed")) 100)
                                                         "failed"))))
                                      names outcomes))))
    (when failed
      (drover-remote--history-add peer 'act
                           (format "request %s: %s %s %d of %d session%s: %s" id lead action
                                   (length failed) (length names) (if (length= names 1) "" "s")
                                   (string-join failed "; "))
                           drover-remote-history-action-line))))

;;;; Records on the wire

(defun drover-remote--number (value)
  "Return VALUE when it is a number JSON carries, else nil."
  (and (numberp value)
       (or (integerp value)
           (not (or (isnan value) (= value 1.0e+INF) (= value -1.0e+INF))))
       (or (floatp value) (<= (abs value) 9007199254740991))
       value))

(defun drover-remote--wire-call (request)
  "Return what REQUEST, of a record, tells of the call that asks, as it travels.
A plist to add to the request: action, the tool's name; input, its
arguments, an object of names and values, a string, a number or a
boolean each; resources, what it acts on, strings.  Each only when
REQUEST tells it, bounded again as `drover-request-call' bounds them:
the names an OpenCode permission gives the same things, so that whoever
shows one shows the other."
  (when-let* ((call (drover-request-call (plist-get request :action) (plist-get request :input)
                                         (plist-get request :resources))))
    (append (and (plist-get call :action) (list :action (plist-get call :action)))
            (and (plist-get call :resources) (list :resources (vconcat (plist-get call :resources))))
            (and (plist-get call :input)
                 (list :input (mapcan (lambda (pair)
                                        (list (intern (concat ":" (car pair))) (cdr pair)))
                                      (plist-get call :input)))))))

(defun drover-remote--read-call (request)
  "Return what REQUEST, of a record received, tells of the call that asks.
A plist of :action, :input and :resources, as `drover-request-call'
makes it of what a peer sent (see `drover-remote--wire-call'), each
checked and bounded; nil when it tells none."
  (let ((input (plist-get request :input))
        (resources (plist-get request :resources))
        (pairs nil))
    (when (and (consp input) (keywordp (car input)))
      (while (and input (keywordp (car input)))
        (push (cons (substring (symbol-name (car input)) 1) (cadr input)) pairs)
        (setq input (cddr input))))
    (drover-request-call (drover-remote--line (plist-get request :action) 200)
                         (nreverse pairs)
                         (and (vectorp resources) (seq-filter #'stringp (append resources nil))))))

(defun drover-remote--plain (value)
  "Return VALUE, a string, without properties, or nil when it is not one."
  (and (stringp value) (substring-no-properties value)))

(defun drover-remote--faced (value)
  "Return VALUE, a string, as it travels with its faces and tooltips, or nil.
Of its properties, only its faces and the strings of its `help-echo'
travel, those bounded to `drover-text-lines' lines: a tooltip made by a
function is this host's to compute."
  (when (stringp value)
    (let* ((value (if (> (length value) (* 2 drover-line-limit))
                      (substring value 0 (* 2 drover-line-limit))
                    value))
           (copy (substring-no-properties value))
           (kept nil))
      (dolist (interval (object-intervals value))
        (let* ((plist (caddr interval))
               (face (plist-get plist 'face))
               (help (plist-get plist 'help-echo))
               (props (append (and face (list 'face face))
                              (and (stringp help)
                                   (list 'help-echo (drover-bound-lines (substring-no-properties help)))))))
          (when props
            (setq kept t)
            (set-text-properties (car interval) (cadr interval) props copy))))
      (if kept (spyglass-wire-encode copy 6) copy))))

(defun drover-remote--wire-id (id)
  "Return ID, an identifier of a session, as it travels, or nil when it cannot."
  (cond ((stringp id) (substring-no-properties id))
        ((integerp id) (drover-remote--number id))))

(defun drover-remote-encode-record (key record &optional parent)
  "Return RECORD, the session KEY of this host, as it travels to peers.
PARENT is the key of its parent among this host's sessions, if listed.
A plist JSON carries: the slots of `drover-session' that are set, by
name, times on this host's clock, and the key as K.  Nil when KEY's
identifier cannot travel."
  (when-let* ((id (drover-remote--wire-id (cdr key))))
    ;; Built backwards, reversed at the end.
    (let ((out (list (vector (symbol-name (car key)) id) :k)))
      (cl-flet ((put (name value) (when value (setq out (cons value (cons name out))))))
        (put :title (drover-remote--plain (drover-session-title record)))
        (put :directory (drover-remote--plain (drover-session-directory record)))
        (put :project (drover-remote--plain (drover-session-project record)))
        (put :branch (drover-remote--plain (drover-session-branch record)))
        ;; Read here, where the repository is: the peer never looks at
        ;; its own file system for a session of this host.
        (put :default-branch (and (drover-session-branch record)
                                  (drover-remote--plain
                                   (ignore-errors (drover-git-default-branch (drover-session-directory record))))))
        (let ((parent-id (and parent (drover-remote--wire-id (cdr parent)))))
          (cond (parent-id (put :parent (vector (symbol-name (car parent)) parent-id)))
                ((drover-remote--wire-id (drover-session-parent record))
                 (put :parent (vector (symbol-name (car key))
                                      (drover-remote--wire-id (drover-session-parent record)))))))
        (put :status (and (drover-session-status record) (symbol-name (drover-session-status record))))
        (put :requests
             (let ((requests (seq-filter #'consp (seq-take (drover-session-requests record) 20))))
               (and requests
                    (vconcat (mapcar (lambda (request)
                                       (append
                                        (list :kind (if (eq (plist-get request :kind) 'question)
                                                        "question" "permission")
                                              :summary (or (drover-remote--plain (plist-get request :summary))
                                                           ""))
                                        (drover-remote--wire-call request)))
                                     requests)))))
        (put :since (drover-remote--number (drover-session-since record)))
        (put :updated (drover-remote--number (drover-session-updated record)))
        (put :created (drover-remote--number (drover-session-created record)))
        (put :agent (drover-remote--plain (drover-session-agent record)))
        (put :model (drover-remote--plain (drover-session-model record)))
        (put :effort (drover-remote--plain (drover-session-effort record)))
        (put :effort-default (and (drover-session-effort-default record) t))
        (put :provider (drover-remote--faced (drover-session-provider record)))
        (put :provider-name (drover-remote--plain (drover-session-provider-name record)))
        (put :context-tokens (drover-remote--number (drover-session-context-tokens record)))
        (put :context-limit (drover-remote--number (drover-session-context-limit record)))
        (put :context-tier (pcase (drover-session-context-tier record)
                             (`(,state ,size ,label)
                              (and (memq state '(near over))
                                   (vector (symbol-name state) (or (drover-remote--number size) 0)
                                           (or (drover-remote--plain label) ""))))))
        (put :detail (drover-remote--plain (drover-session-detail record)))
        (put :background (let ((lines (seq-keep #'drover-remote--plain (drover-session-background record))))
                           (and lines (vconcat lines))))
        (put :engine (and (drover-session-engine record) (symbol-name (drover-session-engine record))))
        (put :engine-id (drover-remote--wire-id (drover-session-engine-id record)))
        (put :cache-expires (drover-remote--number (drover-session-cache-expires record)))
        (put :cache-ttl (drover-remote--number (drover-session-cache-ttl record)))
        (put :cache-tokens (drover-remote--number (drover-session-cache-tokens record)))
        (put :cache-prompt-tokens (drover-remote--number (drover-session-cache-prompt-tokens record)))
        (put :agent-display (drover-remote--faced (drover-session-agent-display record)))
        (put :context-estimated (and (drover-session-context-estimated record) t))
        (put :archived (let ((archived (drover-session-archived record)))
                         (if (eq archived t) t (drover-remote--number archived))))
        ;; Written here, by this host's model: peers never summarize
        ;; another host's sessions.
        (put :brief (drover-remote--plain (drover-session-brief record)))
        (put :brief-recap (drover-remote--plain (drover-session-brief-recap record)))
        (put :brief-session (drover-remote--plain (drover-session-brief-session record)))
        ;; Read here, from this host's engines (see `drover-changes').
        (put :changes (drover-remote--encode-totals (drover-session-changes record)))
        ;; Kept here: this host notifies of its sessions, desktop and phones.
        (put :notify (and (drover-session-notify record) t))
        ;; Kept here: this host tells whether its work left running keeps it working.
        (put :background-work (and (drover-session-background-work record) t))
        ;; Kept here: this host watches its sessions for stalls.
        (put :unwatched (and (drover-session-unwatched record) t))
        ;; What its turn tells, when that choice shows another status.
        (put :turn (and (drover-session-turn record) (symbol-name (drover-session-turn record))))
        ;; Found here, from its worktree and first prompt (see `drover-task').
        (put :task (drover-remote--task-of record))
        (put :ops (drover-remote--record-ops record))
        (put :set (drover-remote--record-settable record)))
      (nreverse out))))

(defun drover-remote--encode-totals (changes)
  "Return CHANGES, a record's slot `changes', as it travels, or nil.
A vector [ADDITIONS DELETIONS FILES], an unknown count false."
  (pcase changes
    (`(,additions ,deletions ,(and (pred natnump) files))
     (vector (or (drover-remote--number additions) :false)
             (or (drover-remote--number deletions) :false)
             files))))

(defun drover-remote--decode-totals (value)
  "Return VALUE, a record's changes as received, as its slot `changes', or nil.
See `drover-remote--encode-totals'."
  (when-let* (((vectorp value))
              ((= (length value) 3))
              (files (drover-remote--count (aref value 2)))
              ((> files 0)))
    (list (drover-remote--count (aref value 0)) (drover-remote--count (aref value 1)) files)))

(defun drover-remote--record-ops (record)
  "Return the actions this host performs on RECORD for a peer, a vector of strings.
What its backend supports of it, whatever a peer's access: each peer's
greys out what its access forbids, and this host checks it again."
  (drover-with-reporting "remote operations"
    (vconcat
     (delq nil
           (list (and (drover-supports-p record :interrupt) "interrupt")
                 (and (drover-supports-p record :mark-seen) "mark-seen")
                 (and (drover-archivable-p record) "archive")
                 (and (drover-session-archived-p record) (drover-unarchivable-p record) "unarchive")
                 (and (drover-supports-p record :delete) "delete")
                 (and (drover-supports-p record :rename) "rename")
                 (and (drover-supports-p record :requests) (drover-supports-p record :answer) "answer")
                 (and (drover-supports-p record :dismiss) "dismiss")
                 (and (if (drover-session-archived-p record)
                          (drover-archived-takes-prompt-p record :submit)
                        (drover-supports-p record :submit))
                      "send")
                 (and (drover-supports-p record :apply-options) "options")
                 (and (drover-wrap-up-p record) "wrap-up")
                 (and (not (drover-session-archived-p record)) (drover-supports-p record :submit) "work-through")
                 ;; Its choices of notifications and of work left running,
                 ;; which this host keeps.
                 "notify" "background-work" "stall-watch"
                 (and (drover-supports-p record :fork-hidden) "fork")
                 (and (drover-supports-p record :compact) "compact")))
     (drover-remote--unrecorded-ops record))))

(defun drover-remote--unrecorded-ops (record)
  "Return the actions of RECORD's ops that its slots do not tell, a list.
Taking back the prompts it holds unsent, only while it holds some, as
`drover-edit-pending-prompt' applies, setting the width of its terminal,
only once that keeps one, and summarizing it, while this host's
summaries are on: its record the same, its ops may change, which then
sends it anew (see `drover-remote--note').  It must cost little, read of
every session noted."
  (drover-with-reporting "remote operations"
    (delq nil (list (and (drover-supports-p record :withdraw-pending)
                         (> (drover-pending-prompts record) 0)
                         "withdraw")
                    (and (drover-supports-p record :fit-width) "fit-width")
                    (and (featurep 'drover-summary) (not (drover-summary-refusal record)) "summarize")))))

(defconst drover-remote--options
  '(("agent" . :agent) ("model" . :model) ("variant" . :variant))
  "The options of a session a record tells its owner can change, as named there.")

(defun drover-remote--settable (record)
  "Return which of :agent, :model and :variant RECORD's backend can change now.
Nil when its backend applies no options; all three when it applies them
and tells nothing more (see `drover-register-backend', :settable)."
  (cond ((not (drover-supports-p record :apply-options)) nil)
        ((drover-supports-p record :settable)
         (drover-with-reporting "remote options" (drover-backend-call record :settable)))
        (t '(:agent :model :variant))))

(defun drover-remote--record-settable (record)
  "Return which of its options this host can change of RECORD for a peer, or nil.
A vector of names among \"agent\", \"model\" and \"variant\", possibly
empty; nil when RECORD's backend applies no options, which its record's
`ops' tell already."
  (when (drover-supports-p record :apply-options)
    (let ((settable (drover-remote--settable record)))
      (vconcat (delq nil (mapcar (lambda (option)
                                   (and (memq (cdr option) settable) (car option)))
                                 drover-remote--options))))))

(defun drover-remote--symbol (value)
  "Return the symbol VALUE, a string received, names, or nil when it may not.
Only short names of lowercase letters, digits and dashes are interned."
  (and (stringp value)
       (let ((case-fold-search nil))
         (string-match-p drover-remote--symbol-regexp value))
       (intern value)))

(defun drover-remote--id (value)
  "Return VALUE, an identifier received, or nil when it is not one."
  (cond ((and (stringp value) (<= (length value) 1024)) value)
        ((integerp value) value)))

(defun drover-remote--key (value)
  "Return VALUE, a key received as [BACKEND ID], as (BACKEND . ID), or nil."
  (and (vectorp value) (= (length value) 2)
       (when-let* ((backend (drover-remote--symbol (aref value 0)))
                   (id (drover-remote--id (aref value 1))))
         (cons backend id))))

(defun drover-remote--line (value &optional limit)
  "Return VALUE, a string received, as a line of LIMIT characters at most."
  (and (stringp value) (drover-bound-line value limit)))

(defun drover-remote--text (value)
  "Return VALUE, a string received, bounded as a text of several lines, or nil."
  (and (stringp value) (drover-bound-text value)))

(defun drover-remote--faced-value (value)
  "Return VALUE, a string with faces received, sanitized, on one line, or nil.
Its tooltips, strings, are kept too, bounded to `drover-text-lines' lines."
  (let ((string (if (stringp value)
                    value
                  (and (consp value) (ignore-errors (spyglass-wire-decode value 6))))))
    (when (stringp string)
      (let* ((string (if (> (length string) (* 2 drover-line-limit))
                         (substring string 0 (* 2 drover-line-limit))
                       string))
             (clean (spyglass-wire-sanitize-string string 0)))
        (dolist (interval (object-intervals string))
          (let ((help (plist-get (caddr interval) 'help-echo)))
            (when (and (stringp help) (< (car interval) (length clean)))
              (put-text-property (car interval) (min (cadr interval) (length clean)) 'help-echo
                                 (drover-bound-lines (drover-bound-text (substring-no-properties help)))
                                 clean))))
        (drover-bound-line clean)))))

(defun drover-remote--time (value offset)
  "Return VALUE, a time of the owner's clock, on this host's, OFFSET behind."
  (when-let* ((time (drover-remote--number value)))
    (- time offset)))

(defconst drover-remote--statuses
  (seq-uniq (append drover-status-order opencode-session-statuses))
  "The statuses a record received may have.")

(defun drover-remote--status (value)
  "Return the status VALUE, a string received, names, else `idle'."
  (or (and (stringp value)
           (seq-find (lambda (status) (string= (symbol-name status) value))
                     (append drover-status-order drover-remote--statuses)))
      'idle))

(defun drover-remote--count (value)
  "Return VALUE when it is a natural number received, else nil."
  (and (natnump value) value))

(defun drover-remote--seconds (value)
  "Return VALUE when it is a positive number of seconds received, else nil.
A duration may be a float: OpenCode's prompt caches live 3600.0."
  (and (drover-remote--number value) (> value 0) value))

(defconst drover-remote-task-id-limit 200
  "Characters at most of the Org ID of the task a record received tells.")

(defun drover-remote--task-id (value)
  "Return VALUE, the Org ID of a task received, or nil when it cannot be one.
A string of one line, `drover-remote-task-id-limit' characters at
most: an ID cut short would name another heading, or none."
  (and (stringp value) (not (string-empty-p value))
       (<= (length value) drover-remote-task-id-limit)
       (not (string-match-p "[[:cntrl:]]" value))
       (substring-no-properties value)))

(defun drover-remote-decode-record (data peer-name backend offset)
  "Return the record DATA, received from the host PEER-NAME, or nil.
DATA is a plist as `drover-remote-encode-record' makes it, parsed as
JSON; whatever it holds is checked and bounded, unknown members
ignored.  The record is of BACKEND, the host's proxy, its identifier the
owner's key; its times are moved OFFSET seconds, the owner's clock
minus this host's.  Nil when DATA names no session."
  (when-let* (((and (consp data) (keywordp (car data))))
              (key (drover-remote--key (plist-get data :k))))
    (let ((origin (car key))
          (parent (plist-get data :parent)))
      (drover--bound-record
       (drover-session-create
        :backend backend :id key :host peer-name :origin origin
        :title (drover-remote--line (plist-get data :title))
        :directory (drover-remote--line (plist-get data :directory) 1024)
        :project (drover-remote--line (plist-get data :project))
        :branch (drover-remote--line (plist-get data :branch))
        :default-branch (drover-remote--line (plist-get data :default-branch))
        :parent (and parent (drover-remote--key parent))
        :status (drover-remote--status (plist-get data :status))
        :requests (let ((requests (plist-get data :requests)))
                    (and (vectorp requests)
                         (delq nil (mapcar (lambda (request)
                                             (and (consp request) (keywordp (car request))
                                                  (append
                                                   (list :kind (if (equal (plist-get request :kind) "question")
                                                                   'question 'permission)
                                                         :summary (or (drover-remote--text
                                                                       (plist-get request :summary))
                                                                      ""))
                                                   (drover-remote--read-call request))))
                                           (seq-take requests 20)))))
        :since (drover-remote--time (plist-get data :since) offset)
        :updated (drover-remote--time (plist-get data :updated) offset)
        :created (drover-remote--time (plist-get data :created) offset)
        :agent (drover-remote--line (plist-get data :agent))
        :model (drover-remote--line (plist-get data :model))
        :effort (drover-remote--line (plist-get data :effort))
        :effort-default (eq (plist-get data :effort-default) t)
        :provider (drover-remote--faced-value (plist-get data :provider))
        :provider-name (drover-remote--line (plist-get data :provider-name))
        :context-tokens (drover-remote--count (plist-get data :context-tokens))
        :context-limit (drover-remote--count (plist-get data :context-limit))
        :context-tier (let ((tier (plist-get data :context-tier)))
                        (and (vectorp tier) (= (length tier) 3)
                             (member (aref tier 0) '("near" "over"))
                             (list (intern (aref tier 0))
                                   (or (drover-remote--count (aref tier 1)) 0)
                                   (or (drover-remote--line (aref tier 2) 20) ""))))
        :detail (drover-remote--text (plist-get data :detail))
        :background (let ((lines (plist-get data :background)))
                      (and (vectorp lines)
                           (seq-keep #'drover-remote--line (seq-take lines drover-background-limit))))
        :engine (drover-remote--symbol (plist-get data :engine))
        :engine-id (let ((id (plist-get data :engine-id)))
                     (and (stringp id) (<= (length id) 1024) id))
        :cache-expires (drover-remote--time (plist-get data :cache-expires) offset)
        :cache-ttl (drover-remote--seconds (plist-get data :cache-ttl))
        :cache-tokens (drover-remote--count (plist-get data :cache-tokens))
        :cache-prompt-tokens (drover-remote--count (plist-get data :cache-prompt-tokens))
        :agent-display (drover-remote--faced-value (plist-get data :agent-display))
        :context-estimated (eq (plist-get data :context-estimated) t)
        :archived (let ((archived (plist-get data :archived)))
                    (if (eq archived t) t (drover-remote--time archived offset)))
        :brief (drover-remote--line (plist-get data :brief))
        :brief-recap (let ((recap (plist-get data :brief-recap)))
                       (and (stringp recap) (drover-bound-text recap drover-brief-recap-lines)))
        :changes (drover-remote--decode-totals (plist-get data :changes))
        :notify (eq (plist-get data :notify) t)
        :background-work (eq (plist-get data :background-work) t)
        :unwatched (eq (plist-get data :unwatched) t)
        :turn (and (stringp (plist-get data :turn)) (drover-remote--status (plist-get data :turn)))
        :task-id (drover-remote--task-id (plist-get data :task))
        :brief-session (let ((story (plist-get data :brief-session)))
                         (and (stringp story)
                              (drover-bound-text story drover-brief-recap-lines drover-brief-session-limit))))))))

;;;; Comparing what a peer holds
;;
;; A host keeps the records a peer sent, each with its fingerprint, and
;; asks for what differs: it puts them in groups by a hash of their keys,
;; and sends one digest a group.  The owner puts its own sessions in the
;; same groups, and sends whole those whose digests differ.

(defconst drover-remote--group-size 6
  "Sessions of a list held in a group, about.
Larger groups make the digests shorter, and send again more sessions
beside one that changed.")

(defconst drover-remote--group-least 64
  "Groups at least a list held is put in, for one grown long since.")

(defconst drover-remote--group-default 512
  "Groups a list of which nothing is held comes in.")

(defconst drover-remote--group-limit 4096
  "Groups at most a list may be compared in.")

(defconst drover-remote--digest-size 12
  "Hexadecimal digits of a fingerprint and of a group's digest.")

(defconst drover-remote--digest-none (make-string drover-remote--digest-size ?0)
  "The digest of a group without sessions.")

(defun drover-remote--sha1 (text)
  "Return the SHA-1 of TEXT in UTF-8, in hexadecimal digits."
  (secure-hash 'sha1 (encode-coding-string text 'utf-8 t)))

(defun drover-remote--data-text (data)
  "Return the text naming the session of DATA, a record as it travels, or nil.
Both hosts compare its sessions under that text."
  (when-let* (((consp data))
              (key (plist-get data :k))
              ((vectorp key))
              ((length= key 2))
              ((stringp (aref key 0)))
              ((or (stringp (aref key 1)) (integerp (aref key 1)))))
    (format "%s %s" (aref key 0) (aref key 1))))

(defun drover-remote--place (text)
  "Return the place of the session TEXT names, an integer under 2^28.
Sessions in the order of their places are in the order of their groups,
however many these are (see `drover-remote--group')."
  (string-to-number (substring (drover-remote--sha1 text) 0 7) 16))

(defun drover-remote--group (place count)
  "Return the group of PLACE among COUNT groups."
  (ash (* place count) -28))

(defun drover-remote--fingerprint (encoded record)
  "Return the fingerprint of ENCODED, the session RECORD as it travels.
It tells its texts only: the faces lists show some in follow the place
of an agent in a catalog, the session itself being the same."
  (let ((bare encoded))
    (cl-flet ((bare (name value)
                (unless (member (plist-get encoded name) (list nil (drover-remote--plain value)))
                  (when (eq bare encoded) (setq bare (copy-sequence encoded)))
                  (setq bare (plist-put bare name (drover-remote--plain value))))))
      (bare :provider (drover-session-provider record))
      (bare :agent-display (drover-session-agent-display record)))
    (substring (secure-hash 'sha1 (spyglass-channel-encode bare)) 0 drover-remote--digest-size)))

(defun drover-remote--summed (encoded record)
  "Return ENCODED, the session RECORD as it travels, as compared.
A list (TEXT PLACE FINGERPRINT DATA), DATA being ENCODED with its
fingerprint, as H."
  (let ((text (drover-remote--data-text encoded))
        (hash (drover-remote--fingerprint encoded record)))
    (list text (drover-remote--place text) hash (append (list :h hash) encoded))))

(defun drover-remote--digests (entries count)
  "Return the digests of the COUNT groups of ENTRIES, a vector of strings.
ENTRIES are sessions as (TEXT PLACE FINGERPRINT . REST).  The digest of
a group changes with its sessions and their fingerprints."
  (let ((groups (make-vector count nil)))
    (pcase-dolist (`(,text ,place ,hash . ,_) entries)
      (push (concat text " " hash) (aref groups (drover-remote--group place count))))
    (dotimes (number count)
      (aset groups number
            (if-let* ((lines (aref groups number)))
                (substring (drover-remote--sha1 (string-join (sort lines #'string<) "\n"))
                           0 drover-remote--digest-size)
              drover-remote--digest-none)))
    groups))

(defun drover-remote--read-digests (count sums)
  "Return the digests of COUNT groups a peer sent as SUMS, a vector, or nil.
SUMS is a string, the digests one after another; anything else, or of
another length, tells that it holds nothing.  Nil when COUNT is not a
number of groups: the peer does not compare what it holds."
  (when (and (natnump count) (<= 1 count drover-remote--group-limit))
    (let ((digests (make-vector count drover-remote--digest-none))
          (size drover-remote--digest-size))
      (when (and (stringp sums) (length= sums (* size count)))
        (dotimes (number count)
          (aset digests number (substring sums (* size number) (* size (1+ number))))))
      digests)))

(defun drover-remote--differing (entries digests)
  "Return the groups of ENTRIES to send a peer holding DIGESTS, and their digests.
ENTRIES are sessions as `drover-remote--summed' returns them, DIGESTS
those of what the peer holds.  A cons (PACKS . NOW): PACKS are the
messages the groups that differ go in, at least one, each (NUMBERS .
RECORDS), the numbers of its groups and all their records, vectors, up
to `drover-remote-batch' records unless a single group holds more; NOW
is what DIGESTS become once they are taken."
  (let* ((count (length digests))
         (now (drover-remote--digests entries count))
         (groups (make-vector count nil))
         (packs nil) (numbers nil) (records nil) (size 0))
    (pcase-dolist (`(,_ ,place ,_ ,data) entries)
      (push data (aref groups (drover-remote--group place count))))
    (cl-flet ((pack ()
                (push (cons (vconcat (nreverse numbers)) (vconcat records)) packs)
                (setq numbers nil records nil size 0)))
      (dotimes (number count)
        (unless (equal (aref now number) (aref digests number))
          (let ((more (length (aref groups number))))
            (when (and numbers (> (+ size more) drover-remote-batch)) (pack))
            (push number numbers)
            (setq records (nconc (aref groups number) records)
                  size (+ size more)))))
      (when (or numbers (null packs)) (pack)))
    (cons (nreverse packs) now)))

;;;;; What this host holds

(defvar drover-remote--held (make-hash-table :test #'equal)
  "What this host holds of the sessions its peers sent it, in memory only.
By (PEER . LIST), PEER a name and LIST \"live\", or \"history/SOURCE\" or
\"archived/SOURCE\" for those fetched: a hash table of the list's
sessions, each (PLACE FINGERPRINT JSON), its record as received, by the
text naming it (see `drover-remote--data-text').  By (PEER . clock),
when PEER was last heard from and its clock's offset, as (TIME .
OFFSET).  Plain data, apart from the state of the remote layer: it
outlives a restart of the layer and drover's files loaded anew.")

(defun drover-remote--held-table (name list)
  "Return the table of the sessions of LIST held of the peer NAME, made if needed."
  (or (gethash (cons name list) drover-remote--held)
      (puthash (cons name list) (make-hash-table :test #'equal) drover-remote--held)))

(defun drover-remote--held-forget (name &optional lists)
  "Forget what is held of the peer NAME: all of it, or its LISTS."
  (dolist (key (hash-table-keys drover-remote--held))
    (when (and (equal (car key) name) (or (null lists) (member (cdr key) lists)))
      (remhash key drover-remote--held))))

(defun drover-remote--held-lists (name kind)
  "Return the lists of KIND, \"history\" or \"archived\", held of the peer NAME."
  (let ((lists nil))
    (dolist (key (hash-table-keys drover-remote--held))
      (when (and (equal (car key) name) (stringp (cdr key))
                 (string-prefix-p (concat kind "/") (cdr key)))
        (push (cdr key) lists)))
    lists))

(defun drover-remote--held-count (name lists)
  "Return how many groups to compare the LISTS held of the peer NAME in.
A power of two suiting the longest, `drover-remote--group-default' when
nothing is held."
  (let ((size (apply #'max 0 (mapcar (lambda (list)
                                       (hash-table-count (drover-remote--held-table name list)))
                                     lists))))
    (if (zerop size)
        drover-remote--group-default
      (min drover-remote--group-limit
           (max drover-remote--group-least
                (expt 2 (ceiling (log (max 1 (/ size (float drover-remote--group-size))) 2))))))))

(defun drover-remote--held-sums (name list count)
  "Return the digests of the sessions of LIST held of the peer NAME, to send it.
A string, those of COUNT groups one after another, or empty when none
is held (see `drover-remote--read-digests')."
  (let ((entries nil))
    (maphash (lambda (text entry) (push (cons text entry) entries))
             (drover-remote--held-table name list))
    (if entries (string-join (drover-remote--digests entries count)) "")))

(defun drover-remote--hold (table data)
  "Keep DATA, a record received, in TABLE, one of `drover-remote--held'.
One without a fingerprint, as a peer not comparing sends them, is held
no more.  Return the text naming its session, or nil."
  (when-let* ((text (drover-remote--data-text data)))
    (let ((hash (plist-get data :h)))
      (if (and (stringp hash) (string-match-p "\\`[0-9a-f]\\{12\\}\\'" hash))
          (puthash text (list (drover-remote--place text) hash (spyglass-channel-encode data)) table)
        (remhash text table)))
    text))

(defun drover-remote--hold-groups (table message)
  "Drop from TABLE the sessions gone of the groups MESSAGE lists whole.
They are those of these groups MESSAGE does not list."
  (let ((count (plist-get message :of))
        (numbers (plist-get message :groups)))
    (when (and (natnump count) (<= 1 count drover-remote--group-limit)
               (vectorp numbers) (length> numbers 0))
      (let ((whole (make-bool-vector count nil))
            (listed (make-hash-table :test #'equal)))
        (seq-doseq (number numbers)
          (when (and (natnump number) (< number count)) (aset whole number t)))
        (seq-doseq (data (plist-get message :recs))
          (when-let* ((text (drover-remote--data-text data))) (puthash text t listed)))
        (maphash (lambda (text entry)
                   (when (and (aref whole (drover-remote--group (car entry) count))
                              (not (gethash text listed)))
                     (remhash text table)))
                 table)))))

(defun drover-remote--offset (peer)
  "Return the clock of PEER minus this host's, in seconds, as last known, or 0."
  (let ((connection (drover-remote--peer-connection peer)))
    (or (and connection (spyglass-connection-clock-offset connection))
        (cdr (gethash (cons (drover-remote--peer-name peer) 'clock) drover-remote--held))
        0)))

(defun drover-remote--restore (peer)
  "List the sessions held of PEER while none are, stale until it tells of them.
So they show at once as the remote layer starts anew."
  (let ((table (gethash (cons (drover-remote--peer-name peer) "live") drover-remote--held))
        (records (drover-remote--peer-records peer))
        (heard (car (gethash (cons (drover-remote--peer-name peer) 'clock) drover-remote--held)))
        (offset (drover-remote--offset peer))
        (keys nil))
    (when (and table (> (hash-table-count table) 0) (zerop (hash-table-count records)))
      (setf (drover-remote--peer-stale peer) (or heard (float-time)))
      (unless (drover-remote--peer-heard peer)
        (setf (drover-remote--peer-heard peer) heard))
      (maphash (lambda (_text entry)
                 (when-let* ((data (spyglass-channel-decode (nth 2 entry)))
                             (record (drover-remote-decode-record
                                      data (drover-remote--peer-name peer)
                                      (drover-remote--peer-backend peer) offset)))
                   (drover-remote--note-ops peer (drover-session-id record) data)
                   (setf (drover-session-stale record) (drover-remote--peer-stale peer))
                   (puthash (drover-session-id record) record records)
                   (push (drover-session-id record) keys)))
               table)
      (drover-remote--event peer 'restore "listed the %d sessions held of it" (length keys))
      (drover-remote--report peer keys))))

(defun drover-remote--row (peer list data)
  "Return the session DATA, a record of LIST received from PEER, or nil.
What its owner allows of it is noted, and it is kept decoded, for
`drover-remote--held-rows'."
  (let* ((record (drover-remote-decode-record data (drover-remote--peer-name peer)
                                              (drover-remote--peer-backend peer)
                                              (drover-remote--offset peer)))
         (rows (or (gethash list (drover-remote--peer-rows peer))
                   (puthash list (make-hash-table :test #'equal) (drover-remote--peer-rows peer)))))
    (when record
      (drover-remote--note-ops peer (drover-session-id record) data)
      (when (and (string-prefix-p "archived/" list) (not (drover-session-archived record)))
        (setf (drover-session-archived record) t))
      (puthash (drover-remote--data-text data) (cons (plist-get data :h) record) rows))
    record))

(defun drover-remote--held-rows (peer list)
  "Return the sessions of LIST held of PEER, those decoded before as they were."
  (let ((table (drover-remote--held-table (drover-remote--peer-name peer) list))
        (rows (gethash list (drover-remote--peer-rows peer)))
        (all nil))
    (when rows
      (dolist (text (hash-table-keys rows))
        (unless (gethash text table) (remhash text rows))))
    (maphash (lambda (text entry)
               (pcase-let ((`(,hash . ,record) (and rows (gethash text rows))))
                 (when-let* ((record (if (equal hash (nth 1 entry))
                                         record
                                       (drover-remote--row peer list (spyglass-channel-decode (nth 2 entry))))))
                   (push record all))))
             table)
    (nreverse all)))

;;;; Serving this host's sessions

(defun drover-remote--local-p (record)
  "Return non-nil when RECORD is a session of a backend of this host's own.
A host serves only those: nothing learnt from a peer goes to another
\(see `drover-own-session-p')."
  (drover-own-session-p record))

(defun drover-remote--served (key)
  "Return what this host serves of session KEY, (RECORD . PARENT-KEY), or nil.
Of the records of several backends showing one conversation, the one
listed alone is served (see `drover-index-listed-p')."
  (when-let* ((record (drover-index-session key))
              ((drover-own-session-p record))
              ((drover-index-listed-p key record)))
    (cons record (drover-index-parent key))))

(defun drover-remote--tomb (state key rev)
  "Note in STATE that KEY went at revision REV, dropping the oldest tombstones."
  (puthash key rev (drover-remote--state-tombs state))
  (let ((cell (list (cons key rev)))
        (queue (drover-remote--state-tomb-order state)))
    (if queue
        (progn (setcdr (cdr queue) cell) (setcdr queue cell))
      (setf (drover-remote--state-tomb-order state) (cons cell cell))))
  (cl-incf (drover-remote--state-tomb-count state))
  (while (> (drover-remote--state-tomb-count state) drover-remote-tombstones)
    (let* ((queue (drover-remote--state-tomb-order state))
           (oldest (car (car queue))))
      (setcar queue (cdr (car queue)))
      (unless (car queue) (setf (drover-remote--state-tomb-order state) nil))
      (cl-decf (drover-remote--state-tomb-count state))
      (when (eql (gethash (car oldest) (drover-remote--state-tombs state)) (cdr oldest))
        (remhash (car oldest) (drover-remote--state-tombs state)))
      (setf (drover-remote--state-floor state)
            (max (drover-remote--state-floor state) (cdr oldest))))))

(defun drover-remote--note (state key)
  "Note in STATE what session KEY is now, giving it a revision if it changed.
Return non-nil when it changed: every subscribed peer then has it to
send.  A record changed is one not `eq' to the one noted, unless equal
to it, as a record copied when the index is made anew; or one whose
encoding tells what its slots do not, changed (see
`drover-remote--unrecorded')."
  (let* ((now (drover-remote--served key))
         (sent (gethash key (drover-remote--state-sent state)))
         (unrecorded (and now (drover-remote--unrecorded (car now))))
         (same (and now sent (equal (cdr now) (cdr sent))
                    (equal unrecorded (gethash key (drover-remote--state-unrecorded state)))
                    (or (eq (car now) (car sent))
                        (equal-including-properties (car now) (car sent))))))
    (if now
        (puthash key unrecorded (drover-remote--state-unrecorded state))
      (remhash key (drover-remote--state-unrecorded state)))
    (cond
     (same (puthash key now (drover-remote--state-sent state)) nil)
     ((and (null now) (null sent)) nil)
     (t
      (let ((rev (cl-incf (drover-remote--state-rev state))))
        (if now
            (progn (puthash key now (drover-remote--state-sent state))
                   (puthash key rev (drover-remote--state-revs state))
                   (remhash key (drover-remote--state-tombs state)))
          (remhash key (drover-remote--state-sent state))
          (remhash key (drover-remote--state-revs state))
          (drover-remote--tomb state key rev))
        (maphash (lambda (_connection sub) (puthash key t (drover-remote--sub-dirty sub)))
                 (drover-remote--state-subs state))
        t)))))

(defun drover-remote--sync-all (state)
  "Note in STATE every session of this host as it is now, and those gone."
  (let ((records (drover--index-records (drover-index)))
        (gone nil))
    (maphash (lambda (key _record) (drover-remote--note state key)) records)
    (maphash (lambda (key _) (unless (gethash key records) (push key gone)))
             (drover-remote--state-sent state))
    (dolist (key gone) (drover-remote--note state key))
    (setf (drover-remote--state-unsynced state) nil)))

(defun drover-remote--sync-keys (state keys)
  "Note in STATE the sessions KEYS, and those sharing their conversations."
  (let ((index (drover-index))
        (seen (make-hash-table :test #'equal)))
    (dolist (key keys)
      (unless (gethash key seen)
        (puthash key t seen)
        (drover-remote--note state key)
        ;; Which record of a shared conversation is served may change.
        (when-let* ((record (or (drover-index-session key)
                                (car (gethash key (drover-remote--state-sent state)))))
                    (engine-key (drover-session-engine-key record)))
          (dolist (other (gethash engine-key (drover--index-engines index)))
            (unless (gethash other seen)
              (puthash other t seen)
              (drover-remote--note state other))))))))

(defun drover-remote--owner-sync (state changed)
  "Note in STATE the sessions CHANGED, t for all, and send them to the peers.
Unless no peer is subscribed: they are noted once one is."
  (if (zerop (hash-table-count (drover-remote--state-subs state)))
      (setf (drover-remote--state-unsynced state) t)
    (if (or (eq changed t) (drover-remote--state-unsynced state))
        (drover-remote--sync-all state)
      (drover-remote--sync-keys state changed))
    (maphash (lambda (_connection sub) (drover-remote--schedule-flush sub))
             (drover-remote--state-subs state))))

(defun drover-remote--owner-changed ()
  "Follow the changes of this host's sessions, for the peers subscribed.
For `drover-changed-hook'."
  (drover-with-reporting "remote sessions"
    (when-let* ((state (drover-remote--current)))
      (drover-remote--owner-sync state drover-changed-sessions))))

(declare-function drover-task-id-of "drover-task" (session))

(defun drover-remote--task-of (record)
  "Return the Org ID of the task RECORD, a session of this host, serves, or nil.
As `drover-task-id-of' finds it, known of each record until what tells
tasks changes, once `drover-task' is loaded: no task is known before."
  (when (fboundp 'drover-task-id-of)
    (drover-with-reporting "remote task"
      (drover-remote--plain (drover-task-id-of record)))))

(defun drover-remote--unrecorded (record)
  "Return what the encoding of RECORD tells beyond its slots, as (OPS . TASK).
OPS are the actions of its ops its slots do not tell (see
`drover-remote--unrecorded-ops'), TASK the task it serves (see
`drover-remote--task-of'): either changing, its record the same, has
it sent anew (see `drover-remote--note')."
  (cons (drover-remote--unrecorded-ops record) (drover-remote--task-of record)))

(defconst drover-remote-task-delay 0.5
  "Seconds sessions served wait to be noted anew, their tasks perhaps changed.
Changes coming meanwhile, as first prompts read in a batch, are noted
once.")

(defun drover-remote--tasks-changed ()
  "Note anew the sessions served, soon, their tasks perhaps changed.
For `drover-task-changed-hook': the task of a session changes though its
record does not, as a session is linked to a task by hand."
  (drover-with-reporting "remote tasks"
    (when-let* ((state (drover-remote--current))
                ((not (drover-remote--state-task-timer state))))
      (setf (drover-remote--state-task-timer state)
            (run-at-time drover-remote-task-delay nil
                         (let ((link (drover-link state)))
                           (lambda ()
                             (drover-with-reporting "remote tasks"
                               (let ((state (drover-linked link)))
                                 (setf (drover-remote--state-task-timer state) nil)
                                 (when (eq state (drover-remote--current))
                                   (drover-remote--owner-sync state t)))))))))))

(defun drover-remote--subscribe (state connection peer message)
  "Serve this host's sessions to PEER, subscribed on CONNECTION with MESSAGE.
STATE is the remote layer's.  MESSAGE tells the epoch and revision it
holds: under this epoch, with the tombstones reaching back that far, it
gets the changes since; else a snapshot.  When MESSAGE tells the digests
of what it holds too, its snapshot is of the groups that differ, and it
gets one as well rather than more changes than a message takes, some of
which it may hold, the stream having ended before their last."
  (let ((old nil))
    (maphash (lambda (other sub)
               (when (and (not (eq other connection))
                          (equal (drover-remote--sub-peer sub) (drover-remote--peer-name peer)))
                 (push other old)))
             (drover-remote--state-subs state))
    (dolist (other old) (drover-remote--unsubscribe state other)))
  (drover-remote--unsubscribe state connection)
  (when (or (drover-remote--state-unsynced state)
            (zerop (hash-table-count (drover-remote--state-subs state))))
    (drover-remote--sync-all state))
  (let* ((epoch (plist-get message :epoch))
         (held (plist-get message :rev))
         (digests (drover-remote--read-digests (plist-get message :groups) (plist-get message :sums)))
         (dirty (make-hash-table :test #'equal))
         (reached (and (equal epoch (drover-remote--state-epoch state))
                       (natnump held)
                       (>= held (drover-remote--state-floor state))
                       (<= held (drover-remote--state-rev state))))
         (sub (drover-remote--sub-make :connection connection
                                       :peer (drover-remote--peer-name peer)
                                       :dirty dirty
                                       :hashed (and digests t))))
    (puthash connection sub (drover-remote--state-subs state))
    (when reached
      (dolist (revs (list (drover-remote--state-revs state) (drover-remote--state-tombs state)))
        (maphash (lambda (key rev) (when (> rev held) (puthash key t dirty))) revs)))
    (if (and reached (or (null digests) (<= (hash-table-count dirty) drover-remote-batch)))
        (progn
          (drover-remote--stat sub :resumes)
          (drover-remote--event peer 'serve "serving it from revision %s of this host's epoch %s, to %s"
                                held (drover-remote--state-epoch state) (drover-remote--state-rev state))
          (setf (drover-remote--sub-held sub) held)
          ;; Resynchronized even when nothing changed meanwhile.
          (when (zerop (hash-table-count dirty))
            (drover-remote--start-batch state sub 'up nil)))
      (clrhash dirty)
      (drover-remote--stat sub :snapshots)
      (setf (drover-remote--sub-digests sub) digests)
      (drover-remote--event peer 'serve "serving it %s of %d sessions: it held %s"
                            (if digests "what differs" "a snapshot")
                            (hash-table-count (drover-remote--state-sent state))
                            (cond ((not (stringp epoch)) "nothing")
                                  ((not (equal epoch (drover-remote--state-epoch state)))
                                   (format "epoch %s, this host's being %s" (drover-bound-line epoch 16)
                                           (drover-remote--state-epoch state)))
                                  (reached (format "revision %s, far behind" held))
                                  (t (format "revision %s, out of reach" held))))
      (drover-remote--start-batch state sub (if digests 'sum 'snap)
                                  (hash-table-keys (drover-remote--state-sent state))))
    (drover-remote--schedule-flush sub)))

(defun drover-remote--unsubscribe (state connection)
  "Stop serving the peer subscribed on CONNECTION, if any, in STATE."
  (when-let* ((sub (gethash connection (drover-remote--state-subs state))))
    (when (drover-remote--sub-timer sub)
      (cancel-timer (drover-remote--sub-timer sub)))
    (remhash connection (drover-remote--state-subs state))))

(defun drover-remote--start-batch (state sub kind keys)
  "Start sending SUB a batch of KIND, `snap', `sum' or `up', of the sessions KEYS.
The batch goes to the current revision of STATE.  An update of several
messages goes in the order of the groups its sessions are compared in,
so that the stream ending leaves few of them half sent."
  (when (and (eq kind 'up) (drover-remote--sub-hashed sub) (length> keys drover-remote-batch))
    (setq keys (mapcar #'cdr (sort (mapcar (lambda (key)
                                             (cons (drover-remote--place (format "%s %s" (car key) (cdr key)))
                                                   key))
                                           keys)
                                   #'car-less-than-car))))
  (setf (drover-remote--sub-kind sub) kind
        (drover-remote--sub-keys sub) keys
        (drover-remote--sub-from sub) (drover-remote--sub-held sub)
        (drover-remote--sub-to sub) (drover-remote--state-rev state)
        (drover-remote--sub-first sub) t))

(defun drover-remote--schedule-flush (sub)
  "Send SUB what is due, from a timer."
  (unless (drover-remote--sub-timer sub)
    (let ((link (drover-link sub)))
      (setf (drover-remote--sub-timer sub)
            (run-at-time 0 nil (lambda ()
                                 (let ((sub (drover-linked link)))
                                   (setf (drover-remote--sub-timer sub) nil)
                                   (drover-with-reporting "remote sending"
                                     (drover-remote--flush sub)))))))))

(defun drover-remote--flush (sub)
  "Send SUB what is due, for a slice at most, and come back for the rest.
A batch goes in messages of `drover-remote-batch' records, at most
`drover-remote-window' unacknowledged; the next batch starts once the
last one was acknowledged whole, so that a session changing many times
while the peer lags is sent once."
  (when-let* ((state (drover-remote--current))
              ((eq (gethash (drover-remote--sub-connection sub) (drover-remote--state-subs state)) sub))
              ((spyglass-connection-live-p (drover-remote--sub-connection sub))))
    (let ((start (float-time))
          (collections gcs-done)
          (deadline (+ (float-time) drover-remote-send-slice)))
      (catch 'done
        (while t
          (cond
           ((>= (- (drover-remote--sub-sent sub) (drover-remote--sub-acked sub)) drover-remote-window)
            (throw 'done nil))
           ((drover-remote--sub-kind sub)
            (cond ((eq (drover-remote--sub-kind sub) 'sum) (drover-remote--compare state sub deadline))
                  ((drover-remote--sub-packs sub) (drover-remote--send-pack state sub))
                  (t (drover-remote--send-message state sub deadline)))
            (when (> (float-time) deadline)
              (drover-remote--schedule-flush sub)
              (throw 'done nil)))
           ((and (drover-remote--sub-held sub)
                 (> (hash-table-count (drover-remote--sub-dirty sub)) 0)
                 (= (drover-remote--sub-sent sub) (drover-remote--sub-acked sub)))
            (let ((keys (hash-table-keys (drover-remote--sub-dirty sub))))
              (clrhash (drover-remote--sub-dirty sub))
              (drover-remote--start-batch state sub 'up keys)))
           (t (throw 'done nil)))))
      ;; A garbage collection is Emacs's, whoever allocated: apart.
      (drover-remote--stat-max sub (if (= collections gcs-done) :slice-max :slice-gc-max)
                               (- (float-time) start)))))

(cl-defun drover-remote--compare (state sub deadline)
  "Compare the sessions of SUB's batch with what it holds, until DEADLINE.
Records are read from STATE as they are now.  Once all are, the batch
is a snapshot of the groups that differ (see `drover-remote--differing')."
  (let ((drover--archive-checking (or drover--archive-checking t)))
    (while-let ((key (pop (drover-remote--sub-keys sub))))
      (when-let* ((served (gethash key (drover-remote--state-sent state)))
                  (encoded (drover-remote-encode-record key (car served) (cdr served))))
        (push (drover-remote--summed encoded (car served)) (drover-remote--sub-summed sub)))
      (when (> (float-time) deadline)
        (cl-return-from drover-remote--compare nil))))
  (setf (drover-remote--sub-packs sub)
        (car (drover-remote--differing (drover-remote--sub-summed sub) (drover-remote--sub-digests sub)))
        (drover-remote--sub-kind sub) 'snap
        (drover-remote--sub-summed sub) nil))

(defun drover-remote--send-pack (state sub)
  "Send SUB the next message of its snapshot of the groups that differ.
STATE is the remote layer's."
  (pcase-let ((`(,numbers . ,records) (pop (drover-remote--sub-packs sub))))
    (drover-remote--send-batch state sub records
                               (list :first (if (drover-remote--sub-first sub) t :false)
                                     :of (length (drover-remote--sub-digests sub)) :groups numbers)
                               (null (drover-remote--sub-packs sub)))))

(defun drover-remote--send-message (state sub deadline)
  "Send SUB the next message of its batch, until DEADLINE or a full one.
Records are read from STATE as they are now."
  (let ((records nil) (gone nil) (count 0)
        ;; What each record allows reads drover's archive: its file is
        ;; looked at once a message, not once a record.
        (drover--archive-checking (or drover--archive-checking t)))
    (while (and (drover-remote--sub-keys sub)
                (< count drover-remote-batch)
                (or (zerop count) (< (float-time) deadline)))
      (let* ((key (pop (drover-remote--sub-keys sub)))
             (served (gethash key (drover-remote--state-sent state)))
             (encoded (and served (drover-remote-encode-record key (car served) (cdr served)))))
        (cond (encoded (push (if (drover-remote--sub-hashed sub)
                                 (nth 3 (drover-remote--summed encoded (car served)))
                               encoded)
                             records)
                       (cl-incf count))
              ((not served)
               (when-let* ((id (drover-remote--wire-id (cdr key))))
                 (push (vector (symbol-name (car key)) id) gone))))))
    (drover-remote--send-batch state sub (vconcat (nreverse records))
                               (if (eq (drover-remote--sub-kind sub) 'snap)
                                   (list :first (if (drover-remote--sub-first sub) t :false))
                                 (list :from (drover-remote--sub-from sub)
                                       :gone (vconcat (nreverse gone))))
                               (null (drover-remote--sub-keys sub)))))

(defun drover-remote--send-batch (state sub records members last)
  "Send SUB a message of its batch: RECORDS, a vector, and MEMBERS, a plist.
LAST non-nil ends the batch.  STATE is the remote layer's."
  (let ((message (append (list :t (symbol-name (drover-remote--sub-kind sub))
                               :n (cl-incf (drover-remote--sub-sent sub))
                               :epoch (drover-remote--state-epoch state)
                               :to (drover-remote--sub-to sub)
                               :recs records)
                         members
                         (list :last (if last t :false)))))
    (setf (drover-remote--sub-first sub) nil)
    (drover-remote--stat sub :messages)
    (drover-remote--stat sub :records (length records))
    (spyglass-channel-send (drover-remote--sub-connection sub) drover-remote-channel message)
    (when last
      (setf (drover-remote--sub-held sub) (drover-remote--sub-to sub)
            (drover-remote--sub-digests sub) nil
            (drover-remote--sub-kind sub) nil))))

(defun drover-remote--acked (state connection message)
  "Note in STATE the acknowledgment MESSAGE of the peer on CONNECTION."
  (when-let* ((sub (gethash connection (drover-remote--state-subs state)))
              (n (plist-get message :n))
              ((natnump n)))
    (setf (drover-remote--sub-acked sub) (max (drover-remote--sub-acked sub)
                                              (min n (drover-remote--sub-sent sub))))
    (drover-remote--flush sub)))

;;;; Connections and greetings

(defun drover-remote--send (connection message)
  "Send MESSAGE to CONNECTION's peer on drover's channel."
  (when (spyglass-connection-live-p connection)
    (spyglass-channel-send connection drover-remote-channel message)))

(defun drover-remote-tell-peer (name text)
  "Tell the peer NAME TEXT, a line its user sees, as a message `note'.
Noted in its history too; nothing is told while it is not connected.
For what this host does for a peer and ends later, such as wrapping a
session up (see `drover-wrap-up')."
  (when-let* ((peer (drover-remote--peer name))
              (connection (drover-remote--peer-connection peer))
              (text (drover-bound-line text 300)))
    (drover-remote--event peer 'note "told: %s" text)
    (drover-remote--send connection (list :t "note" :text text))))

(defun drover-remote--hello (connection &optional ask)
  "Greet CONNECTION's peer; with ASK, asking it to greet back."
  (let ((state (drover-remote--current)))
    (when (and ask state)
      (let ((asked (drover-remote--state-asked state)))
        (puthash connection (1+ (gethash connection asked 0)) asked)))
    (drover-remote--send connection
                         (list :t "hello" :v drover-remote-protocol :host drover-host
                               :inst spyglass-instance-id
                               :dialed (if (spyglass-connection-transport connection) t :false)
                               :ask (if ask t :false)
                               :caps (drover-remote--capabilities)
                               :epoch (or (and state (drover-remote--state-epoch state)) :false)))))

(defun drover-remote--bye (connection kind why)
  "Tell CONNECTION's peer that this host goes, of KIND, because of WHY.
KIND is \"restart\" (the remote layer starts anew, greeting again),
\"quit\" (Emacs exits), \"off\" (the mode is turned off) or \"dropped\"
\(this host's configuration dropped the peer)."
  (drover-remote--send connection (list :t "bye" :kind kind :why why)))

(defun drover-remote--refuse (connection why &optional close)
  "Tell CONNECTION's peer that this host refuses it, because of WHY.
With CLOSE, close the connection too, a second later: closed at once,
the peer writing meanwhile would lose what it had not read, the reason."
  (drover-remote--send connection (list :t "refuse" :why why))
  (when close
    (run-at-time 1 nil (lambda ()
                         (drover-with-reporting "remote refusal"
                           (when (spyglass-connection-live-p connection)
                             (spyglass-disconnect connection)))))))

(defun drover-remote--peer-of (state connection)
  "Return the peer CONNECTION greeted as, in STATE, or nil."
  (when-let* ((hello (gethash connection (drover-remote--state-hellos state))))
    (gethash (plist-get hello :peer) (drover-remote--state-peers state))))

(defun drover-remote--dialer-of (state connection)
  "Return the peer CONNECTION was dialed to, in STATE, or nil."
  (seq-find (lambda (peer) (eq (drover-remote--peer-dialed peer) connection))
            (hash-table-values (drover-remote--state-peers state))))

(defconst drover-remote--setup-capabilities '("mirror" "opencode" "push")
  "The capabilities a drover tells only as its host is set up for them.
Whatever its version, a host tells \"mirror\" only while its spyglass
shares terminals, \"opencode\" while it relays an OpenCode service and
\"push\" while it pushes to phones (see `drover-remote--capabilities'):
a peer lacking one is told so, as using it, rather than taken to run an
older drover.")

(defun drover-remote--missing-capabilities (message peer)
  "Return the capabilities of this drover the greeting MESSAGE does not tell.
PEER is the peer it greets as, or nil.  Those of
`drover-remote--setup-capabilities' are not counted.  Nil for a viewer,
a peer owning no sessions, of which this host asks nothing: it tells
only what it reads, as a phone does (see `drover-remote--viewer-p')."
  (let ((caps (and (vectorp (plist-get message :caps)) (append (plist-get message :caps) nil))))
    (unless (or (member "viewer" caps)
                (and peer (plist-get (drover-remote--peer-properties peer) :viewer)))
      (seq-remove (lambda (cap) (or (member cap caps) (member cap drover-remote--setup-capabilities)))
                  drover-remote-capabilities))))

(defun drover-remote--offers-p (peer capability)
  "Return non-nil when PEER's host is set up for CAPABILITY, and says so.
CAPABILITY is one of `drover-remote--setup-capabilities'."
  (and (member capability (drover-remote--peer-caps peer)) t))

(defun drover-remote--on-hello (state connection message)
  "Take the greeting MESSAGE of CONNECTION's peer, in STATE.
A peer owning sessions whose drover tells fewer capabilities than this
one runs an older drover, refused until it is updated: every host
updates from the same drover, so this one asks every capability of the
peers it follows, rather than make do without one."
  (let* ((host (plist-get message :host))
         (version (plist-get message :v))
         (asked (gethash connection (drover-remote--state-asked state) 0))
         (answer (and (> asked 0) (not (eq (plist-get message :ask) t))))
         (dialer (drover-remote--dialer-of state connection))
         (peer (and (stringp host) (drover-remote--find-peer host)))
         (missing (drover-remote--missing-capabilities message peer)))
    (when answer
      (if (> asked 1)
          (puthash connection (1- asked) (drover-remote--state-asked state))
        (remhash connection (drover-remote--state-asked state))))
    (cond
     ((and missing (integerp version) (= version drover-remote-protocol)
           (stringp host) (string-match-p drover-remote--name-regexp host))
      (drover-remote--fail (or dialer peer)
                           (format "%s runs an older drover, without %s%s: update it there"
                                   host (string-join (seq-take missing 3) ", ")
                                   (if (length> missing 3) (format " and %d more" (- (length missing) 3)) "")))
      (drover-remote--refuse connection (format "%s runs a newer drover: update this one" drover-host) t))
     ((and peer (or (null dialer) (eq dialer peer)) (eq connection (drover-remote--peer-connection peer))
           (stringp host) (string-equal-ignore-case host (drover-remote--peer-name peer))
           (integerp version) (= version drover-remote-protocol)
           ;; Not the greeting this host asked for, which may come once
           ;; the connection is kept.
           (not answer))
      ;; Greeted again on the connection kept: its remote layer started
      ;; anew, and serves no subscription of this host's any more.
      ;; Greeted back first: what follows needs the greeting there.
      (when (eq (plist-get message :ask) t)
        (drover-remote--hello connection))
      (drover-remote--greeted peer connection message)
      (drover-remote--event peer 'hello "greeted again: its remote layer restarted, epoch %s"
                            (drover-remote--hello-epoch message))
      (unless (drover-remote--viewer-p peer)
        (drover-remote--resubscribe peer nil)
        (drover-remote--reopen-mirrors peer)))
     ((not (and (integerp version) (= version drover-remote-protocol)))
      (drover-remote--fail dialer (format "%s speaks drover's protocol %s, this host %s"
                                          (drover-bound-line (format "%s" host)) version
                                          drover-remote-protocol))
      (drover-remote--refuse connection (format "protocol %s expected" drover-remote-protocol) t))
     ((not (and (stringp host) (string-match-p drover-remote--name-regexp host)))
      (drover-remote--refuse connection "no host name" t))
     ((drover-host-local-p host)
      (drover-remote--fail dialer (format "%s is this host's name" host))
      (drover-remote--refuse connection (format "%s is this host's name too" host) t))
     ((and dialer (not (eq peer dialer)))
      (drover-remote--fail dialer (format "dialed %s, %s answered" (drover-remote--peer-name dialer) host))
      (drover-remote--refuse connection "not the host dialed" t))
     ((and (null peer) (not drover-remote-accept-unknown))
      (drover-remote--refuse connection (format "%s does not know %s" drover-host host) t))
     (t
      (unless peer
        (setq peer (drover-remote--add-peer state (downcase host)
                                            (list :access drover-remote-accept-unknown) t)))
      (drover-remote--stat peer :hellos)
      ;; JSON's false is `:false', not nil: asked only when told so.
      ;; Greeted back first: what follows needs the greeting there.
      (when (eq (plist-get message :ask) t)
        (drover-remote--hello connection))
      (drover-remote--greeted peer connection message)
      (drover-remote--event peer 'hello "greeted on a connection %s, instance %s, epoch %s"
                            (if dialer "this host dialed" "it dialed")
                            (drover-bound-line (format "%s" (plist-get message :inst)) 16)
                            (drover-remote--hello-epoch message))
      (puthash connection (list :peer (drover-remote--peer-name peer)
                                :inst (plist-get message :inst)
                                :ours (and (spyglass-connection-transport connection) t)
                                :time (float-time))
               (drover-remote--state-hellos state))
      (setf (alist-get connection (drover-remote--peer-candidates peer) nil 'remove) nil)
      (push (cons connection (gethash connection (drover-remote--state-hellos state)))
            (drover-remote--peer-candidates peer))
      ;; Floats: spyglass looks at a connection every half interval,
      ;; which an integer halves to a whole number, 1 to 0, a timer that
      ;; never repeats: a frozen peer then stayed connected for good.
      (let ((heartbeat (drover-remote--heartbeat peer)))
        (spyglass-connection-set-heartbeat connection (float (car heartbeat)) (float (cdr heartbeat))))
      (drover-remote--set-resume peer connection)
      (drover-remote--elect state peer)))))

(defun drover-remote--hello-epoch (message)
  "Return the epoch the greeting MESSAGE tells, on a short line."
  (let ((epoch (plist-get message :epoch)))
    (if (stringp epoch) (drover-bound-line epoch 16) "untold")))

(defun drover-remote--greeted (peer connection message)
  "Take what PEER's greeting MESSAGE on CONNECTION tells of its drover.
Its capabilities, short strings, and this host's access, granted it."
  (let ((caps (plist-get message :caps)))
    (setf (drover-remote--peer-caps peer)
          (and (vectorp caps)
               (seq-filter (lambda (cap) (and (stringp cap) (< (length cap) 32)))
                           (seq-take caps drover-remote-capabilities-limit)))))
  (when (drover-remote--peer-grace peer)
    (cancel-timer (drover-remote--peer-grace peer))
    (setf (drover-remote--peer-grace peer) nil))
  (setf (drover-remote--peer-bye peer) nil)
  (drover-remote--send connection (list :t "grant" :access (symbol-name (drover-remote--access peer)))))

(defun drover-remote--preferred-ours-p (peer)
  "Return non-nil when the connection kept with PEER is the one this host dials.
It is the one dialed by the host whose name sorts first."
  (string< drover-host (drover-remote--peer-name peer)))

(defun drover-remote--elect (state peer)
  "Choose the connection PEER's sessions come through, in STATE.
A connection of another Emacs of the same host, while one is kept, is
refused; of two connections of the same Emacs, the one dialed by the
host whose name sorts first is kept, and this host closes the other if
it dialed it, standing by."
  (let* ((live (seq-filter (lambda (candidate) (spyglass-connection-live-p (car candidate)))
                           (drover-remote--peer-candidates peer)))
         (current (assq (drover-remote--peer-connection peer) live))
         (ours (drover-remote--preferred-ours-p peer))
         (rank (lambda (candidate)
                 (list (if (eq (and (plist-get (cdr candidate) :ours) t) ours) 0 1)
                       (- (plist-get (cdr candidate) :time)))))
         (instance (plist-get (cdr (or current
                                       (car (seq-sort-by (lambda (c) (- (plist-get (cdr c) :time)))
                                                         #'< live))))
                              :inst))
         (same (seq-filter (lambda (c) (equal (plist-get (cdr c) :inst) instance)) live))
         (best (car (seq-sort (lambda (a b)
                                (let ((ra (funcall rank a)) (rb (funcall rank b)))
                                  (or (< (car ra) (car rb))
                                      (and (= (car ra) (car rb)) (< (cadr ra) (cadr rb))))))
                              same))))
    (setf (drover-remote--peer-candidates peer) live)
    (dolist (candidate live)
      (unless (equal (plist-get (cdr candidate) :inst) instance)
        (drover-remote--refuse (car candidate)
                               (format "another Emacs of %s is connected" (drover-remote--peer-name peer)))))
    (when (and best (not (eq (car best) (drover-remote--peer-connection peer))))
      (drover-remote--use state peer (car best)))
    ;; A connection this host dialed that lost: closed, the dialer standing by.
    (let ((dialed (drover-remote--peer-dialed peer)))
      (when (and best dialed (not (eq dialed (car best)))
                 (assq dialed same))
        (drover-remote--event peer 'elect "closed the connection this host dialed: the one it dialed is kept")
        (setf (drover-remote--peer-dialed peer) nil)
        (spyglass-disconnect dialed)))))

(defun drover-remote--use (state peer connection)
  "Have PEER's sessions come through CONNECTION, subscribing there.
STATE is the remote layer's."
  (drover-remote--reset-queue peer)
  (setf (drover-remote--peer-connection peer) connection
        (drover-remote--peer-heard peer) (float-time))
  (drover-remote--set-state peer 'open)
  (when (drover-remote--peer-standby peer)
    (cancel-timer (drover-remote--peer-standby peer))
    (setf (drover-remote--peer-standby peer) nil))
  (when (drover-remote--peer-grace peer)
    (cancel-timer (drover-remote--peer-grace peer))
    (setf (drover-remote--peer-grace peer) nil))
  (if (drover-remote--viewer-p peer)
      (drover-remote--event peer 'sub "kept the connection %s: a viewer, owning no sessions, not subscribed to"
                            (if (spyglass-connection-transport connection) "this host dialed" "it dialed"))
    (drover-remote--stat peer :subscriptions)
    (drover-remote--event peer 'sub "kept the connection %s; subscribed holding epoch %s revision %s"
                          (if (spyglass-connection-transport connection) "this host dialed" "it dialed")
                          (or (drover-remote--peer-epoch peer) "none") (or (drover-remote--peer-rev peer) "none"))
    (drover-remote--send-sub peer connection)
    (drover-remote--resume peer)
    (drover-remote--reopen-mirrors peer)
    (drover-remote--oc-resume peer)
    ;; A connection that granted access while another was kept grants it no more.
    (when (plist-get (gethash connection (drover-remote--state-hellos state)) :granted)
      (drover-remote--follow peer)))
  ;; What no host holding their headings took goes now, to a viewer too:
  ;; the Emacs of a phone holds headings.
  (require 'drover-remote-writes)
  (drover-remote-writes-deliver))

(defun drover-remote--send-sub (peer connection)
  "Subscribe to PEER's sessions on CONNECTION, telling what is held of them.
That is the revision they are at, and their digests, for it to send what
differs."
  (drover-remote--restore peer)
  (let* ((name (drover-remote--peer-name peer))
         (count (drover-remote--held-count name '("live"))))
    (drover-remote--send connection (list :t "sub"
                                          :epoch (drover-remote--peer-epoch peer)
                                          :rev (drover-remote--peer-rev peer)
                                          :groups count
                                          :sums (drover-remote--held-sums name "live" count)))))

(defun drover-remote--follow (peer)
  "Follow what PEER tells as it changes, on the connection kept with it.
Its goals, while this host shows goals, its lists of items, which
views show, and its queue of scheduled prompts while this host's
scheduling has a use for it (see `drover-remote-schedule-follow').  As PEER
grants this host access on that connection, and as a connection it
granted access on before comes to be the one kept: PEER tells changes
on the connection it was asked on, and what was asked on another is
lost with it."
  (unless (drover-remote--viewer-p peer)
    (when (bound-and-true-p drover-goal-mode)
      (require 'drover-remote-goal)
      (drover-remote-goal-follow peer))
    (unless (eq (drover-remote--peer-granted peer) 'none)
      (require 'drover-remote-items)
      (drover-remote-items-follow peer)
      (require 'drover-remote-drafts)
      (drover-remote-drafts-follow peer)
      ;; Its budgets, while this host shows budgets.
      (when (bound-and-true-p drover-budget-mode)
        (require 'drover-remote-budget)
        (drover-remote-budget-follow peer)))
    ;; Its queue, while this host's scheduling has a use for it.
    (when (and (featurep 'drover-schedule)
               (not (eq (drover-remote--peer-granted peer) 'none)))
      (require 'drover-remote-schedule)
      (drover-remote-schedule-follow peer))))

(defun drover-remote--resume (peer)
  "Ask PEER again, connected anew, what a stream ending lost.
The requests whose stream ended before their answer, the details of the
sessions lists showed, and the older and archived sessions while they
are wanted (see `drover-fetch-wanted-p'), whose answers come in several
messages, as when shown."
  (let ((asks (drover-remote--peer-asks peer)))
    (setf (drover-remote--peer-asks peer) nil)
    (pcase-dolist (`(,message ,callback ,deadline ,timer) asks)
      (cancel-timer timer)
      (drover-remote--request peer message callback deadline)))
  (when (car (drover-remote--peer-prefetch peer))
    (drover-remote--prefetch peer nil))
  (let ((backend (drover-remote--peer-backend peer)))
    (when (drover-fetch-wanted-p 'history) (drover-history-fetch backend))
    (when (drover-fetch-wanted-p 'archived) (drover-archived-fetch backend))))

(defvar drover-remote-state-functions nil
  "Functions called with a peer and its state, a symbol, as it changes.
They redraw what tells how the peer stands, such as the host of the
scheduled prompts it told (see `drover-remote-schedule').")

(defun drover-remote--set-state (peer state)
  "Set PEER's STATE, redrawing what tells it when it changes."
  (unless (eq (drover-remote--peer-state peer) state)
    (setf (drover-remote--peer-state peer) state)
    (force-mode-line-update t)
    (drover-run-hook-reporting 'drover-remote-state-functions peer state)))

(defun drover-remote--fail (peer message)
  "Note MESSAGE, an error, as the last of PEER, if any, and in its history.
The last error stays once connected again, with its time, for
`drover-remote-status' to tell what happened."
  (when peer
    (setf (drover-remote--peer-error peer) (drover-bound-line (format "%s" message))
          (drover-remote--peer-error-time peer) (float-time))
    (drover-remote--event peer 'error "%s" (drover-remote--peer-error peer))))

(defvar drover-remote--error-grace 0.5
  "Seconds a stream an error was told on has to end, ending as streams do.")

(defun drover-remote--next-stream (state connection)
  "Note in STATE that a stream of CONNECTION began or ended."
  (puthash connection (1+ (gethash connection (drover-remote--state-streams state) 0))
           (drover-remote--state-streams state)))

(defun drover-remote--spyglass-error (connection message)
  "Follow MESSAGE, an error spyglass reports on CONNECTION, one of drover's.
For `spyglass-error-functions'.  A write failing finds its stream gone,
the peer gone, or drops it, as spyglass drops a stream whose write
failed: the stream's end, which follows, tells it, stale rows and
`drover-remote-status', and the subscription made anew resends what was
lost; it is counted, not reported.  Another error is the peer's last,
which they tell.  One leaving its stream open, past
`drover-remote--error-grace' seconds, is unexpected: it is reported on
one line, once in `drover-error-interval' seconds."
  (drover-with-reporting "remote connection"
    (when-let* ((state (drover-remote--current))
                (connection)
                (peer (or (drover-remote--dialer-of state connection)
                          (drover-remote--peer-of state connection))))
      (let ((line (drover-bound-line (format "%s" message)))
            (stream (gethash connection (drover-remote--state-streams state) 0)))
        (cond
         ((string-prefix-p "Sending failed" line)
          (drover-remote--stat peer :write-failures)
          (drover-remote--event peer 'write "%s" line))
         ;; A mirror's: input its owner refused, a key it does not take.
         ((string-prefix-p drover-remote--share-prefix line)
          (drover-remote--event peer 'mirror "%s" line)
          (when (drover--report-due-p (list "remote mirror" (drover-remote--peer-name peer) line))
            (drover-message "%s: %s" (drover-remote--label peer) line)))
         (t
          (drover-remote--fail peer line)
          (when (spyglass-connection-live-p connection)
            (run-at-time drover-remote--error-grace nil
                         (let ((state-link (drover-link state))
                               (peer-link (drover-link peer)))
                           (lambda ()
                             (drover-with-reporting "remote connection"
                               (let ((state (drover-linked state-link))
                                     (peer (drover-linked peer-link)))
                                 (when (and (eq state (drover-remote--current))
                                            (eql stream (gethash connection (drover-remote--state-streams state) 0))
                                            (spyglass-connection-live-p connection))
                                   (drover-remote--stat peer :unexpected)
                                   (when (drover--report-due-p (list "remote" (drover-remote--peer-name peer) line))
                                     (drover-warn "%s: %s" (drover-remote--label peer) line)))))))))))))))

(defun drover-remote--attach (connection)
  "Greet the peer of CONNECTION, whose stream just opened."
  (drover-with-reporting "remote connection"
    (when-let* ((state (drover-remote--current)))
      (drover-remote--next-stream state connection)
      (remhash connection (drover-remote--state-hellos state))
      (when-let* ((peer (or (drover-remote--dialer-of state connection)
                            (drover-remote--peer-of state connection))))
        (drover-remote--event peer 'open "stream open, a connection %s"
                              (if (spyglass-connection-transport connection) "this host dialed" "it dialed")))
      (drover-remote--hello connection))))

(defun drover-remote--ending (connection)
  "Return how CONNECTION's last stream ended, as spyglass tells it, or nil."
  (and (fboundp 'spyglass-connection-ending)
       (ignore-errors (spyglass-connection-ending connection))))

(defun drover-remote--quitting-p (peer)
  "Return non-nil when PEER said lately that its Emacs quits or its mode stops."
  (pcase (drover-remote--peer-bye peer)
    (`(,kind ,_why ,time) (and (member kind '("quit" "off")) (< (- (float-time) time) 60)))))

(defun drover-remote--detach (connection final)
  "Follow the end of CONNECTION's stream; FINAL when it does not come back."
  (drover-with-reporting "remote connection"
    (drover-remote--oc-unrelay connection)
    (drover-remote--oc-drop connection)
    (drover-remote--search-unserve connection)
    (drover-remote--search-drop connection)
    (drover-remote--clone-drop connection)
    (drover-remote--cv-drop connection)
    (drover-remote--readings-drop connection)
    (when-let* ((state (drover-remote--current)))
      (drover-remote--next-stream state connection)
      (drover-remote--unsubscribe state connection)
      (remhash connection (drover-remote--state-hellos state))
      (dolist (peer (hash-table-values (drover-remote--state-peers state)))
        (setf (drover-remote--peer-candidates peer)
              (assq-delete-all connection (drover-remote--peer-candidates peer)))
        (let ((theirs (and (eq connection (drover-remote--peer-connection peer))
                           (not (spyglass-connection-transport connection)))))
          (when (or (eq connection (drover-remote--peer-connection peer))
                    (eq connection (drover-remote--peer-dialed peer)))
            (let ((ending (drover-remote--ending connection)))
              (drover-remote--event peer 'drop "stream ended (%s)%s%s"
                                    (if (spyglass-connection-transport connection)
                                        "this host dialed" "it dialed")
                                    (if ending (concat ": " ending) "")
                                    (if final ", for good" ""))))
          (when (and final (eq connection (drover-remote--peer-dialed peer)))
            (setf (drover-remote--peer-dialed peer) nil))
          (when (and (eq connection (drover-remote--peer-connection peer))
                     (featurep 'drover-remote-push))
            (drover-remote-push-detached peer))
          (when (eq connection (drover-remote--peer-connection peer))
            (setf (drover-remote--peer-heard peer)
                  (max (or (drover-remote--peer-heard peer) 0)
                       (or (ignore-errors (spyglass-connection-last-recv connection)) 0))
                  (drover-remote--peer-connection peer) nil)
            (drover-remote--reset-queue peer)
            (drover-remote--elect state peer)
            (unless (drover-remote--peer-connection peer)
              (cond
               ;; Nothing of it is listed here to dim.
               ((drover-remote--viewer-p peer) (drover-remote--set-state peer 'waiting))
               ((and theirs (not (drover-remote--quitting-p peer)) (> drover-remote-grace 0))
                (drover-remote--wait-grace peer))
               (t (drover-remote--lost peer)))))
          (when (and (not (drover-remote--peer-connection peer))
                     (not (drover-remote--peer-dialed peer)))
            (drover-remote--stand-by peer (and theirs (not (drover-remote--quitting-p peer))
                                               drover-remote-fallback-delay))))))))

(defun drover-remote--wait-grace (peer)
  "Give PEER, whose connection to this host ended, `drover-remote-grace' seconds.
Meanwhile its sessions stay as they are, the peer reconnecting; past
them, its sessions are dimmed, as `drover-remote--lost' does."
  (drover-remote--set-state peer 'reconnecting)
  (drover-remote--event peer 'grace "waiting %ss for it to connect again" drover-remote-grace)
  (unless (drover-remote--peer-grace peer)
    (setf (drover-remote--peer-grace peer)
          (run-at-time drover-remote-grace nil
                       (let ((link (drover-link peer)))
                         (lambda ()
                           (drover-with-reporting "remote grace"
                             (let ((peer (drover-linked link)))
                               (setf (drover-remote--peer-grace peer) nil)
                               (when (and (drover-remote--current)
                                          (eq peer (drover-remote--peer (drover-remote--peer-name peer)))
                                          (or (not (drover-remote--peer-connection peer))
                                              (equal (car (drover-remote--peer-bye peer)) "restart"))
                                          (not (eq (drover-remote--peer-state peer) 'closed)))
                                 (drover-remote--event peer 'grace "not back after %ss: its sessions dimmed"
                                                       drover-remote-grace)
                                 (drover-remote--lost peer))))))))))

(defun drover-remote--lost (peer)
  "Note that PEER is not connected: its sessions stay, stale."
  (when (drover-remote--peer-grace peer)
    (cancel-timer (drover-remote--peer-grace peer))
    (setf (drover-remote--peer-grace peer) nil))
  (drover-remote--set-state peer (if (drover-remote--peer-dialed peer) 'reconnecting 'waiting))
  (drover-remote--set-stale peer (or (drover-remote--peer-heard peer) (float-time))))

(defun drover-remote--stand-by (peer &optional delay)
  "Dial PEER again once unreachable for DELAY seconds.
DELAY is `drover-remote-standby-delay' by default.  Only a peer this
host dials, and not when its configuration dropped it."
  (when (and (plist-get (drover-remote--peer-properties peer) :dial)
             (not (eq (drover-remote--peer-state peer) 'closed))
             (not (drover-remote--peer-standby peer)))
    (let ((delay (or delay drover-remote-standby-delay)))
      (drover-remote--event peer 'standby "dialing it in %ss unless it connects first" delay)
      (setf (drover-remote--peer-standby peer)
            (run-at-time delay nil
                         (let ((link (drover-link peer)))
                           (lambda ()
                             (drover-with-reporting "remote standby"
                               (let ((peer (drover-linked link)))
                                 (setf (drover-remote--peer-standby peer) nil)
                                 (when (and (drover-remote--current)
                                            (eq peer (drover-remote--peer (drover-remote--peer-name peer)))
                                            (plist-get (drover-remote--peer-properties peer) :dial)
                                            (not (drover-remote--peer-connection peer))
                                            (not (drover-remote--peer-dialed peer)))
                                   (drover-remote--dial peer)))))))))))

(defun drover-remote--reach (peer)
  "Return how this host reaches PEER as configured now, a plist.
\(:local FILE) for a peer on this host, else (:ssh HOST :program
PROGRAM :file FILE :args ARGS), the defaults filled in: all a
transport to it is made of."
  (let ((properties (drover-remote--peer-properties peer)))
    (if-let* ((local (plist-get properties :local)))
        (list :local (expand-file-name local))
      (list :ssh (or (plist-get properties :ssh) (drover-remote--peer-name peer))
            :program (or (plist-get properties :program) drover-remote-ssh-program)
            :file (or (plist-get properties :registration) spyglass-remote-registration-file)
            :args (plist-get properties :args)))))

(defun drover-remote--transport (reach)
  "Return the spyglass transport reaching a peer as REACH says.
REACH is a plist of `drover-remote--reach'."
  (if-let* ((local (plist-get reach :local)))
      (spyglass-file-transport local)
    (spyglass-ssh-transport (plist-get reach :ssh)
                            :program (plist-get reach :program)
                            :file (plist-get reach :file)
                            :args (plist-get reach :args))))

(defun drover-remote--dial (peer)
  "Connect to PEER, unless a connection to it was dialed already."
  (unless (drover-remote--peer-dialed peer)
    (unless (drover-remote--peer-connection peer)
      (drover-remote--set-state peer 'connecting))
    (let ((reach (drover-remote--reach peer)))
      (drover-remote--event peer 'dial "dialing it%s"
                            (if (plist-get reach :local)
                                " on this host"
                              (format " through %s %s" (plist-get reach :program) (plist-get reach :ssh))))
      ;; Its errors come through `drover-remote--spyglass-error'.  Marked,
      ;; so that a layer started anew without this one stopping closes it.
      (let ((connection (spyglass-connect (drover-remote--transport reach)
                                          :name (drover-remote--peer-name peer)
                                          :plist (list :drover-dialed (drover-remote--peer-name peer)))))
        (drover-remote--back-off connection)
        (setf (drover-remote--peer-dialed peer) connection
              (drover-remote--peer-reach peer) reach)))))

(defun drover-remote--redial-if-moved (peer)
  "Close the connection this host dialed to PEER when its configuration moved.
That is when PEER is not dialed any more, or is reached otherwise than
the connection was dialed: the connection keeps its transport, so it
would try the old way for good.  Return non-nil when it was closed."
  (when-let* ((dialed (drover-remote--peer-dialed peer))
              (why (cond ((not (plist-get (drover-remote--peer-properties peer) :dial))
                          "this host does not dial it any more")
                         ((not (equal (drover-remote--reach peer) (drover-remote--peer-reach peer)))
                          "it is reached otherwise now"))))
    (drover-remote--event peer 'dial "closed the connection this host dialed: %s" why)
    (setf (drover-remote--peer-dialed peer) nil)
    (spyglass-disconnect dialed)
    t))

(defun drover-remote--back-off (connection)
  "Have CONNECTION, dialed, wait `drover-remote-backoff' between its attempts.
A spyglass predating delays of a connection's own keeps its own."
  (when (fboundp 'spyglass-connection-set-reconnect-delays)
    (condition-case err
        (spyglass-connection-set-reconnect-delays connection drover-remote-backoff)
      (error (drover-warn "drover-remote-backoff: %s" (drover-error-message err))))))

(defun drover-remote--retry-now (peer why)
  "Have PEER, which this host dials and waits to try again, tried now.
Its delays start over; WHY, a line, goes to its history.  Return
non-nil when it was waiting."
  (when-let* ((dialed (drover-remote--peer-dialed peer))
              ((not (spyglass-connection-live-p dialed)))
              ((fboundp 'spyglass-connection-next-attempt))
              (next (spyglass-connection-next-attempt dialed))
              ((> next 0.5)))
    (drover-remote--event peer 'retry "%s: trying it now rather than in %s" why (drover-remote--duration next))
    (spyglass-reconnect dialed t)
    t))

(defun drover-remote--network ()
  "Return this host's network interfaces and addresses, to compare."
  (ignore-errors (sort (mapcar (lambda (interface) (format "%s" interface)) (network-interface-list t))
                       #'string<)))

(defun drover-remote--look-out ()
  "Try the peers backing off again at once, if the network changed or Emacs slept.
From a timer every `drover-remote-lookout-interval' seconds: timers do
not run while the machine sleeps, so a gap far longer than the interval
tells it woke."
  (drover-with-reporting "remote lookout"
    (when-let* ((state (drover-remote--current)))
      (let* ((now (float-time))
             (last (drover-remote--state-network state))
             (addresses (drover-remote--network))
             (why (cond ((null last) nil)
                        ((> (- now (car last)) (* 3 drover-remote-lookout-interval))
                         (format "this host woke after %s" (drover-remote--duration (- now (car last)))))
                        ((not (equal addresses (cdr last))) "this host's network changed"))))
        (setf (drover-remote--state-network state) (cons now addresses))
        (when why
          (dolist (peer (drover-remote--peers))
            (drover-remote--retry-now peer why)))))))

;;;; Sessions of a peer

(defconst drover-remote--report-limit 200
  "Sessions changed at once past which a peer's are all listed again.
The index takes a session reported changed in tens of microseconds, and
compares all of a backend's listed again in a few milliseconds per
thousand: 2511 sessions of a snapshot took 80 ms one by one, 9 listed.")

(defun drover-remote--report (peer keys)
  "Tell drover that PEER's sessions KEYS changed, owner's keys.
Past `drover-remote--report-limit' sessions waiting for the index, those
of earlier reports included, the peer's sessions are listed again
instead, and its sessions reported one by one forgotten: the records of
a peer differ whenever anything of them changed, so listing them again
finds those."
  (let* ((backend (drover-remote--peer-backend peer))
         (waiting (seq-count (lambda (key) (eq (car-safe key) backend)) drover--changed-keys)))
    (cond
     ((null keys))
     ((or (memq backend drover--changed-backends)
          (> (+ waiting (length keys)) drover-remote--report-limit))
      (setq drover--changed-keys (seq-remove (lambda (key) (eq (car-safe key) backend))
                                             drover--changed-keys))
      (drover-backend-changed backend))
     (t (dolist (key keys)
          (drover-backend-changed backend key))))
    (drover-remote--close-archived-mirrors peer keys)
    (drover-remote--oc-archived peer keys)
    (when (drover-remote--peer-awaited peer)
      (drover-remote--awaited-arrived peer keys))))

(defun drover-remote--set-stale (peer heard)
  "Make PEER's sessions stale, last heard from at HEARD, or fresh for nil."
  (let ((records (drover-remote--peer-records peer))
        (keys nil))
    (unless (eq (and heard t) (and (drover-remote--peer-stale peer) t))
      (setf (drover-remote--peer-stale peer) heard)
      (maphash (lambda (key record)
                 (let ((copy (drover-copy-record record)))
                   (setf (drover-session-stale copy) heard)
                   (puthash key copy records)
                   (push key keys)))
               records)
      (drover-remote--report peer keys))))

(defun drover-remote--reset-queue (peer)
  "Drop what PEER sent and was not applied, and a snapshot in progress."
  (when (drover-remote--peer-worker peer)
    (cancel-timer (drover-remote--peer-worker peer)))
  (setf (drover-remote--peer-worker peer) nil
        (drover-remote--peer-queue peer) nil
        (drover-remote--peer-position peer) 0
        (drover-remote--peer-snapshot peer) nil))

(defun drover-remote--receive (peer message)
  "Queue MESSAGE, a snapshot or an update from PEER, to apply in slices."
  (setf (drover-remote--peer-queue peer) (nconc (drover-remote--peer-queue peer) (list message)))
  (drover-remote--schedule-work peer))

(defun drover-remote--schedule-work (peer)
  "Apply PEER's queue from a timer."
  (unless (drover-remote--peer-worker peer)
    (let ((link (drover-link peer)))
      (setf (drover-remote--peer-worker peer)
            (run-at-time 0 nil (lambda ()
                                 (let ((peer (drover-linked link)))
                                   (setf (drover-remote--peer-worker peer) nil)
                                   (drover-with-reporting "remote sessions"
                                     (drover-remote--work peer)))))))))

(defun drover-remote--resubscribe (peer why)
  "Subscribe to PEER again from what it holds, after WHY, a gap in its updates.
WHY nil: PEER greeted again, its remote layer having started anew."
  (when why
  (drover-remote--stat peer :gaps)
    (drover-remote--fail peer why))
  (drover-remote--reset-queue peer)
  (drover-remote--set-state peer 'open)
  (when-let* ((connection (drover-remote--peer-connection peer)))
    (drover-remote--stat peer :subscriptions)
    (drover-remote--event peer 'sub "subscribed again, holding epoch %s revision %s"
                          (or (drover-remote--peer-epoch peer) "none") (or (drover-remote--peer-rev peer) "none"))
    (drover-remote--send-sub peer connection)))

(defun drover-remote--work (peer)
  "Apply PEER's queue for a slice, `drover-remote-apply-slice' at most.
Records are installed one at a time; a message applied whole is
acknowledged, and its last tells the revision now held: a snapshot's
last drops the sessions it did not list.  A snapshot of the groups that
differ from what is held lists those only: its last drops the sessions
held no more."
  (when (and (drover-remote--current) (drover-remote--peer-connection peer))
    (let* ((start (float-time))
           (collections gcs-done)
           (deadline (+ start drover-remote-apply-slice))
           (connection (drover-remote--peer-connection peer))
           (offset (drover-remote--offset peer))
           (records (drover-remote--peer-records peer))
           (held (drover-remote--held-table (drover-remote--peer-name peer) "live"))
           (changed nil))
      (catch 'done
        (while (drover-remote--peer-queue peer)
          (let* ((message (car (drover-remote--peer-queue peer)))
                 (snap (equal (plist-get message :t) "snap"))
                 (compared (and snap (vectorp (plist-get message :groups))))
                 (recs (plist-get message :recs)))
            (when (zerop (drover-remote--peer-position peer))
              (cond
               ((not (vectorp recs))
                (drover-remote--resubscribe peer "malformed message")
                (throw 'done nil))
               ((and snap (eq (plist-get message :first) t))
                (unless compared (clrhash held))
                (setf (drover-remote--peer-snapshot peer) (make-hash-table :test #'equal)))
               (snap
                (unless (drover-remote--peer-snapshot peer)
                  (drover-remote--resubscribe peer "snapshot without its start")
                  (throw 'done nil)))
               ((not (and (equal (plist-get message :epoch) (drover-remote--peer-epoch peer))
                          (eql (plist-get message :from) (drover-remote--peer-rev peer))))
                (drover-remote--resubscribe peer "update out of sequence")
                (throw 'done nil))))
            (while (< (drover-remote--peer-position peer) (length recs))
              (when (and changed (> (float-time) deadline))
                (throw 'done nil))
              (let* ((data (aref recs (drover-remote--peer-position peer)))
                     (record (drover-remote-decode-record
                              data (drover-remote--peer-name peer) (drover-remote--peer-backend peer)
                              offset)))
                (cl-incf (drover-remote--peer-position peer))
                (drover-remote--hold held data)
                (when record
                  (drover-remote--note-ops peer (drover-session-id record) data)
                  (when (drover-remote--peer-stale peer)
                    (setf (drover-session-stale record) (drover-remote--peer-stale peer)))
                  (let ((key (drover-session-id record)))
                    (when (drover-remote--peer-snapshot peer)
                      (puthash key t (drover-remote--peer-snapshot peer)))
                    (unless (equal-including-properties record (gethash key records))
                      (puthash key record records)
                      (push key changed)))
                  (drover-remote--stat peer :records))))
            ;; The message is applied whole.
            (pop (drover-remote--peer-queue peer))
            (setf (drover-remote--peer-position peer) 0)
            (when compared (drover-remote--hold-groups held message))
            (unless snap
              (seq-doseq (gone (or (plist-get message :gone) []))
                (when-let* ((text (drover-remote--data-text (list :k gone)))) (remhash text held))
                (when-let* ((key (drover-remote--key gone))
                            ((gethash key records)))
                  (remhash key records)
                  (drover-remote--forget-ops peer key)
                  (push key changed))))
            (drover-remote--stat peer :messages)
            (drover-remote--send connection (list :t "ack" :n (plist-get message :n)))
            (when (eq (plist-get message :last) t)
              (when snap
                (let* ((listed (drover-remote--peer-snapshot peer))
                       (came (hash-table-count listed))
                       (gone nil))
                  (maphash (lambda (key _)
                             (unless (if compared
                                         (gethash (format "%s %s" (car key) (cdr key)) held)
                                       (gethash key listed))
                               (push key gone)))
                           records)
                  (dolist (key gone)
                    (remhash key records)
                    (drover-remote--forget-ops peer key)
                    (push key changed))
                  (setf (drover-remote--peer-snapshot peer) nil)
                  (drover-remote--stat peer :snapshots)
                  (drover-remote--event peer 'snapshot "took a snapshot of %d sessions, %s, epoch %s%s"
                                        (hash-table-count records)
                                        (if compared (format "%d of them sent" came) "all sent")
                                        (drover-bound-line (format "%s" (plist-get message :epoch)) 16)
                                        (if (and (drover-remote--peer-epoch peer)
                                                 (not (equal (drover-remote--peer-epoch peer)
                                                             (plist-get message :epoch))))
                                            (format ", its epoch was %s" (drover-remote--peer-epoch peer))
                                          ""))))
              (setf (drover-remote--peer-epoch peer) (plist-get message :epoch)
                    (drover-remote--peer-rev peer) (plist-get message :to))
              (drover-remote--report peer changed)
              (setq changed nil)
              (drover-remote--set-stale peer nil)))))
      (drover-remote--report peer changed)
      (setf (drover-remote--peer-heard peer) (float-time))
      (puthash (cons (drover-remote--peer-name peer) 'clock)
               (cons (drover-remote--peer-heard peer) offset) drover-remote--held)
      (drover-remote--stat-max peer (if (= collections gcs-done) :slice-max :slice-gc-max)
                               (- (float-time) start))
      (drover-remote--stat peer :slices)
      (when (drover-remote--peer-queue peer)
        (drover-remote--schedule-work peer)))))

(defconst drover-remote--actions
  '("interrupt" "mark-seen" "archive" "unarchive" "delete" "rename" "answer" "send" "options"
    "wrap-up" "work-through" "notify" "background-work" "stall-watch" "dismiss" "fork" "compact" "withdraw"
    "summarize" "fit-width")
  "The actions on its sessions a host performs for its peers.")

(defun drover-remote--note-ops (peer key data)
  "Note what the owner allows of its session KEY, as DATA, its record, tells.
That is the actions it performs on it, and which of its options it can
change.  PEER keeps them beside the record; each nil when DATA tells
nothing of it, as an older drover's records."
  (let ((ops (plist-get data :ops))
        (set (plist-get data :set))
        (settable (drover-remote--peer-settable peer)))
    (if (vectorp ops)
        (puthash key (seq-filter (lambda (op) (member op drover-remote--actions)) (seq-take ops 32))
                 (drover-remote--peer-ops peer))
      (remhash key (drover-remote--peer-ops peer)))
    (when settable
      (if (vectorp set)
          (puthash key (delete-dups (delq nil (mapcar (lambda (name)
                                                        (and (stringp name)
                                                             (cdr (assoc name drover-remote--options))))
                                                      (seq-take set 8))))
                   settable)
        (remhash key settable)))))

(defun drover-remote--forget-ops (peer key)
  "Forget what the owner allows of its session KEY, gone from PEER's records."
  (remhash key (drover-remote--peer-ops peer))
  (when-let* ((settable (drover-remote--peer-settable peer)))
    (remhash key settable)))

(defun drover-remote--peer-session (peer key)
  "Return PEER's session of the owner's KEY, or nil."
  (gethash key (drover-remote--peer-records peer)))

(defun drover-remote--request (peer message callback &optional deadline once)
  "Ask PEER MESSAGE, a request, and call CALLBACK with (REPLY ERROR) once.
ERROR is a line when it cannot be asked or fails.  A request whose
stream ends before its answer is asked again once PEER is connected
anew (see `drover-remote--resume'), unless ONCE, until DEADLINE, by
default `drover-remote-request-timeout' seconds from now, past which it
fails: a stream dropped and resumed loses no answer.  Whether PEER may
have taken it all the same, ERROR tells (see `drover-remote--failed')."
  (let ((connection (drover-remote--peer-connection peer))
        (deadline (or deadline (+ (float-time) drover-remote-request-timeout)))
        (link (drover-link peer)))
    (if (not (and connection (spyglass-connection-live-p connection)))
        (funcall callback nil (drover-remote--failed (format "%s is not connected" (drover-remote--label peer))))
      (spyglass-channel-request
       connection drover-remote-channel message
       (lambda (reply error)
         (drover-with-reporting "remote request"
           (let ((peer (drover-linked link)))
             (if (and error (not once)
                      (not (spyglass-connection-live-p connection))
                      (< (float-time) deadline)
                      (eq peer (drover-remote--peer (drover-remote--peer-name peer)))
                      (not (eq (drover-remote--peer-state peer) 'closed)))
                 (drover-remote--ask-later peer message callback deadline)
               ;; Neither late nor cut: PEER answered with it, or was never asked.
               (funcall callback reply (and error (drover-remote--failed
                                                   (drover-bound-line (format "%s" error))
                                                   (not (and (spyglass-connection-live-p connection)
                                                             (< (float-time) deadline))))))))))
       (max 0.1 (- deadline (float-time)))))))

(defun drover-remote--failed (message &optional lost)
  "Return MESSAGE, a line telling why what a peer was asked failed.
Its text property `drover-failure' tells `lost' when LOST, the peer
having maybe done it, its answer alone missing; else `unsent', nothing
done.  An action the peer refused for good has `refused' (see
`drover-remote--send-chunk')."
  (propertize message 'drover-failure (if lost 'lost 'unsent)))

(defun drover-remote--ask-later (peer message callback deadline)
  "Ask PEER MESSAGE again once connected anew, for CALLBACK, until DEADLINE.
Asked once already, PEER may have taken it, whatever comes of asking again."
  (let* ((callback (lambda (reply error)
                     (funcall callback reply (and error (drover-remote--failed error t)))))
         (entry (list message callback deadline nil))
         (link (drover-link peer)))
    (setf (nth 3 entry)
          (run-at-time (max 0 (- deadline (float-time))) nil
                       (lambda ()
                         (drover-with-reporting "remote request"
                           (let ((peer (drover-linked link)))
                             (when (memq entry (drover-remote--peer-asks peer))
                               (setf (drover-remote--peer-asks peer) (delq entry (drover-remote--peer-asks peer)))
                               (funcall callback nil (format "%s did not come back in time"
                                                             (drover-remote--label peer)))))))))
    (setf (drover-remote--peer-asks peer) (append (drover-remote--peer-asks peer) (list entry)))))

(defun drover-remote--drop-asks (peer why)
  "Fail the requests PEER was to be asked again, telling WHY."
  (let ((asks (drover-remote--peer-asks peer)))
    (setf (drover-remote--peer-asks peer) nil)
    (pcase-dolist (`(,_message ,callback ,_deadline ,timer) asks)
      (cancel-timer timer)
      (drover-with-reporting "remote request"
        (funcall callback nil why)))))

(defun drover-remote--wire-key (session)
  "Return the owner's key of SESSION, a session of a peer, as it travels."
  (let ((key (drover-session-id session)))
    (vector (symbol-name (car key)) (cdr key))))

(defun drover-remote--recap (peer session callback)
  "Fetch the recap of SESSION through PEER, and call CALLBACK with it."
  (let ((label (drover-remote--label peer)))
    (drover-remote--request
     peer (list :op "recap" :key (drover-remote--wire-key session))
     (lambda (reply error)
       (let ((recap (and (null error) (plist-get reply :recap))))
         (funcall callback
                  (if (and (consp recap) (keywordp (car recap)))
                      (drover-remote--decode-recap recap)
                    (list :failure (or error (format "%s told no recap" label))))))))))

(defun drover-remote--last-reply (peer session limit callback)
  "Fetch the last reply of SESSION whole through PEER, and call CALLBACK with it.
As `drover-last-reply' tells it, LIMIT characters at most.  PEER is
asked for its recap with the reply whole (the member whole of the
request recap), which it tells with the reply's whole length when it
cut it.  A host of an older drover ignores that and tells its recap:
its reply is then the first lines, told as cut when it ends as one cut
does."
  (let ((label (drover-remote--label peer)))
    (drover-remote--request
     peer (list :op "recap" :key (drover-remote--wire-key session) :whole limit)
     (lambda (reply error)
       (let* ((recap (and (null error) (plist-get reply :recap)))
              (recap (and (consp recap) (keywordp (car recap)) recap))
              (text (plist-get recap :reply))
              (failure (drover-remote--line (plist-get recap :failure))))
         (funcall callback
                  (cond
                   ((null recap) (list :failure (or error (format "%s told no recap" label))))
                   (failure (list :failure failure))
                   ((not (stringp text)) nil)
                   ((eq (plist-get reply :whole) t)
                    (list :reply (string-limit (substring-no-properties text) limit)
                          :length (drover-remote--count (plist-get recap :length))))
                   (t (let ((text (drover-remote--text text)))
                        (list :reply text :cut (string-suffix-p "…" text)))))))))))

(defun drover-remote--decode-files (value)
  "Return VALUE, files a session changed as received, as `drover-recap' tells them.
A list of (FILE ADDITIONS DELETIONS), a hundred at most, each checked."
  (and (vectorp value)
       (delq nil (mapcar (lambda (change)
                           (and (vectorp change) (= (length change) 3)
                                (stringp (aref change 0))
                                (list (drover-remote--line (aref change 0) 1024)
                                      (drover-remote--count (aref change 1))
                                      (drover-remote--count (aref change 2)))))
                         (seq-take value 100)))))

(defun drover-remote--encode-files (files directory)
  "Return FILES, files a session changed, as they travel.
FILES are (FILE ADDITIONS DELETIONS), as `drover-recap' tells them; those
under DIRECTORY, the session's, are named relative to it, here, where
they are: the peer names them as received."
  (vconcat (delq nil (mapcar (lambda (change)
                               (and (consp change) (stringp (car change))
                                    (vector (substring-no-properties
                                             (drover-relative-file-name (car change) directory))
                                            (or (drover-remote--number (nth 1 change)) :false)
                                            (or (drover-remote--number (nth 2 change)) :false))))
                             (and (listp files) (seq-take files 100))))))

(defun drover-remote--decode-recap (recap)
  "Return RECAP, as received, as `drover-recap' tells one."
  (let ((out nil))
    (dolist (key '(:prompt :reply :error))
      (when-let* ((text (drover-remote--text (plist-get recap key))))
        (setq out (plist-put out key text))))
    (when-let* ((failure (drover-remote--line (plist-get recap :failure))))
      (setq out (plist-put out :failure failure)))
    (dolist (key '(:changes :files))
      (when-let* ((files (drover-remote--decode-files (plist-get recap key))))
        (setq out (plist-put out key files))))
    out))

(defun drover-remote--encode-recap (recap &optional directory)
  "Return RECAP, as `drover-recap' tells one, as it travels.
The files changed under DIRECTORY, the session's, are named relative to
it, here, where they are: the peer names them as received."
  (let ((out nil))
    (dolist (key '(:prompt :reply :error :failure))
      (when-let* ((text (drover-remote--plain (plist-get recap key))))
        (setq out (plist-put out key text))))
    (dolist (key '(:changes :files))
      (when-let* ((files (plist-get recap key)))
        (setq out (plist-put out key (drover-remote--encode-files files directory)))))
    out))

;;;; Reviews

(defconst drover-remote--review-limit (* 2 1024 1024)
  "Characters of patches a review sent to a peer holds at most.")

(defconst drover-remote--review-timeout 120
  "Seconds a peer's review of a session waits for the owner's answer.
The owner may read a long conversation whole first.")

(defun drover-remote--review (peer session scope callback)
  "Fetch the changes SESSION made in SCOPE through PEER, for CALLBACK.
CALLBACK gets them as `drover-review-fetch' tells them, the owner
computing them with its own backends."
  (let ((label (drover-remote--label peer)))
    (drover-remote--request
     peer (list :op "review" :key (drover-remote--wire-key session) :scope (symbol-name scope))
     (lambda (reply error)
       (let ((review (and (null error) (plist-get reply :review))))
         (funcall callback
                  (if (and (consp review) (keywordp (car review)))
                      (drover-remote--decode-review review)
                    (list :failure (or error (format "%s told no changes" label)))))))
     (+ (float-time) drover-remote--review-timeout))))

(defun drover-remote--encode-review (review)
  "Return REVIEW, as `drover-review-fetch' tells it, as it travels.
Its patches are cut past `drover-remote--review-limit' characters, the
files after showing their counts, which a note tells."
  (if-let* ((failure (plist-get review :failure)))
      (list :failure (drover-remote--plain failure))
    (let ((room drover-remote--review-limit)
          (cut nil))
      (list :files (vconcat
                    (mapcar (lambda (file)
                              (let ((patch (plist-get file :patch)))
                                (when (and patch (> (length patch) room))
                                  (setq cut (or cut (plist-get file :file)) patch nil room 0))
                                (when patch (setq room (- room (length patch))))
                                (vector (drover-remote--plain (plist-get file :file))
                                        (or (drover-remote--plain (plist-get file :from)) :false)
                                        (symbol-name (plist-get file :status))
                                        (or (drover-remote--number (plist-get file :additions)) :false)
                                        (or (drover-remote--number (plist-get file :deletions)) :false)
                                        (if (plist-get file :binary) t :false)
                                        (or (drover-remote--plain patch) :false))))
                            (plist-get review :files)))
            :base (or (drover-remote--plain (plist-get review :base)) :false)
            :how (or (drover-remote--plain (plist-get review :how)) :false)
            :commits (vconcat (mapcar (lambda (commit) (vector (car commit) (cdr commit)))
                                      (plist-get review :commits)))
            :notes (vconcat (append (plist-get review :notes)
                                    (and cut (list (format "The diff sent is cut past %d MB: from %s on, files show their counts alone"
                                                           (/ drover-remote--review-limit 1024 1024) cut)))))))))

(defun drover-remote--decode-review (review)
  "Return REVIEW, as received, as `drover-review-fetch' tells one.
Every value is checked and bounded: names and notes to lines, patches
to `drover-remote--review-limit' characters in all, files, notes and
commits in number."
  (if-let* ((failure (plist-get review :failure)))
      (list :failure (or (drover-remote--line failure) "failed"))
    (let ((room drover-remote--review-limit)
          (files nil))
      (seq-doseq (file (seq-take (let ((files (plist-get review :files))) (and (vectorp files) files)) 2000))
        (when (and (vectorp file) (= (length file) 7) (stringp (aref file 0)))
          (let ((patch (and (stringp (aref file 6)) (aref file 6))))
            (when (and patch (> (length patch) room))
              (setq patch nil room 0))
            (when patch (setq room (- room (length patch))))
            (push (list :file (drover-remote--line (aref file 0) 1024)
                        :from (drover-remote--line (aref file 1) 1024)
                        :status (cdr (assoc (aref file 2) '(("added" . added) ("deleted" . deleted)
                                                            ("modified" . modified) ("renamed" . renamed))))
                        :additions (drover-remote--count (aref file 3))
                        :deletions (drover-remote--count (aref file 4))
                        :binary (eq (aref file 5) t)
                        :patch patch)
                  files))))
      (list :files (seq-filter (lambda (file) (plist-get file :file)) (nreverse files))
            :base (drover-remote--line (plist-get review :base) 64)
            :how (drover-remote--line (plist-get review :how))
            :commits (delq nil (mapcar (lambda (commit)
                                         (and (vectorp commit) (= (length commit) 2)
                                              (stringp (aref commit 0)) (stringp (aref commit 1))
                                              (cons (drover-remote--line (aref commit 0) 64)
                                                    (or (drover-remote--line (aref commit 1)) ""))))
                                       (seq-take (let ((commits (plist-get review :commits)))
                                                   (and (vectorp commits) commits))
                                                 100)))
            :notes (delq nil (mapcar #'drover-remote--line
                                     (seq-take (let ((notes (plist-get review :notes)))
                                                 (and (vectorp notes) notes))
                                               10)))))))

(defun drover-remote--on-review (served message reply)
  "Tell the changes the session SERVED made, as MESSAGE asks, through REPLY."
  (let ((scope (drover-remote--review-scope (plist-get message :scope))))
    (cond ((not served) (funcall reply nil "no such session here"))
          ((not scope) (funcall reply nil "unknown scope"))
          (t
           (require 'drover-review)
           (drover-review-fetch (car served) scope
                                (lambda (review)
                                  (funcall reply (list :review (drover-remote--encode-review review)))))))))

(defconst drover-remote-file-limit (* 2 1024 1024)
  "Bytes at most of a file a peer reads of one of this host's sessions.
For a review there (request `file', see `drover-review-visit').")

(defconst drover-remote--file-timeout 15
  "Seconds a command waits for a peer to read a file of one of its sessions.")

(defun drover-remote--review-scope (value)
  "Return the scope of a review VALUE, a string received, names, or nil."
  (alist-get value '(("turn" . turn) ("session" . session) ("tree" . tree)) nil nil #'equal))

(defun drover-remote--on-file (key message reply)
  "Answer through REPLY the text of the file MESSAGE names, of session KEY.
MESSAGE's :path names it as a review of the session in :scope names it,
relative to the directory that review names files from (see
`drover-review-root'): a relative name that stays in it, symbolic links
resolved, of a regular file of `drover-remote-file-limit' bytes at most
holding no null byte, decoded as Emacs decodes files."
  (let ((record (and key (drover-remote--owner-record key "file")))
        (scope (drover-remote--review-scope (plist-get message :scope)))
        (path (plist-get message :path)))
    (cond
     ((not record) (funcall reply nil "no such session here"))
     ((not scope) (funcall reply nil "unknown scope"))
     ((not (drover-remote--relative-name-p path 1024)) (funcall reply nil "not a file of its directory"))
     (t
      (require 'drover-review)
      (drover-review-root
       record scope
       (lambda (root &optional why)
         (drover-with-reporting "remote file"
           (let* ((file (and root (expand-file-name path root)))
                  (size (and file (file-attribute-size (file-attributes file)))))
             (cond
              ((not root) (funcall reply nil (or (drover-bound-line why) "no directory")))
              ((not (file-in-directory-p file root)) (funcall reply nil "not a file of its directory"))
              ((not (file-regular-p file)) (funcall reply nil "no such file there now"))
              ((> size drover-remote-file-limit)
               (funcall reply nil (format "larger than %d MB" (/ drover-remote-file-limit 1024 1024))))
              (t
               (with-temp-buffer
                 (insert-file-contents file)
                 (if (search-forward "\0" nil t)
                     (funcall reply nil "a binary file")
                   (funcall reply (list :text (buffer-substring-no-properties (point-min) (point-max))
                                        :size size))))))))))))))

(defun drover-remote--read-file (name session scope file)
  "Return FILE, as a review of SESSION in SCOPE names it, as the peer NAME has it.
For the proxy's :read-file: (:text TEXT), or (:failure MESSAGE).  The
command asking waits for it, `drover-remote--file-timeout' seconds at
most."
  (let* ((peer (drover-remote--peer name))
         (label (if peer (drover-remote--label peer) name)))
    (cond
     ((not peer) (list :failure (format "%s is not a peer" name)))
     ((not (eq (drover-remote--peer-state peer) 'open)) (list :failure (format "%s is not connected" label)))
     (t
      (pcase-let ((`(,reply ,error)
                   (drover-remote--wait peer (list :op "file" :key (drover-remote--wire-key session)
                                                   :scope (symbol-name scope) :path file)
                                        drover-remote--file-timeout)))
        (let ((text (plist-get reply :text)))
          (cond (error (list :failure error))
                ((and (stringp text) (<= (string-bytes text) (* 2 drover-remote-file-limit)))
                 (list :text (substring-no-properties text)))
                (t (list :failure (format "%s sent no text" label))))))))))

(defun drover-remote--file-name (name file)
  "Return FILE, a file name of the peer NAME, as this host reaches it, or nil.
Through TRAMP, the peer's :tramp in `drover-remote-peers', such as
\"/ssh:core:\", put before FILE; nil without it."
  (when-let* ((peer (drover-remote--peer name))
              (tramp (plist-get (drover-remote--peer-properties peer) :tramp))
              ((stringp tramp))
              ((stringp file))
              ((file-name-absolute-p file)))
    (concat tramp file)))

(defun drover-remote--preview (peer session callback)
  "Fetch where SESSION stands through PEER, and call CALLBACK with it or nil."
  (let ((label (drover-remote--label peer)))
    (drover-remote--request
     peer (list :op "preview" :key (drover-remote--wire-key session))
     (lambda (reply error)
       (funcall callback (if error
                             (format "%s: %s" label error)
                           (drover-remote--text (plist-get reply :text))))))))

(defun drover-remote--prefetch (peer sessions &optional kind)
  "Ask PEER to fetch what the records of SESSIONS lack, at most once a second.
KIND is `details', the default, for what its backends fetch, such as
the size of a context, or `changes', for what the sessions changed,
which a peer telling the capability \"changes\" reads (message `chg').
The keys pending are sent together once the second passed."
  (let ((pending (or (car (drover-remote--peer-prefetch peer)) (make-hash-table :test #'equal)))
        (kind (or kind 'details)))
    (dolist (session sessions)
      (let ((kinds (gethash (drover-session-id session) pending)))
        ;; An older drover's pending keys hold t: what it fetches.
        (puthash (drover-session-id session) (cl-adjoin kind (if (listp kinds) kinds '(details)))
                 pending)))
    (unless (cdr (drover-remote--peer-prefetch peer))
      (setf (drover-remote--peer-prefetch peer)
            (cons pending
                  (run-at-time 1 nil
                               (let ((link (drover-link peer)))
                                 (lambda ()
                                   (drover-with-reporting "remote prefetch"
                                     (let* ((peer (drover-linked link))
                                            (pending (car (drover-remote--peer-prefetch peer)))
                                            (connection (drover-remote--peer-connection peer)))
                                       (if (not (and connection (spyglass-connection-live-p connection)))
                                           ;; Asked once connected anew.
                                           (setf (drover-remote--peer-prefetch peer) (cons pending nil))
                                         (setf (drover-remote--peer-prefetch peer) nil)
                                         (drover-remote--send-prefetch connection pending))))))))))
    (setcar (drover-remote--peer-prefetch peer) pending)))

(defun drover-remote--send-prefetch (connection pending)
  "Send CONNECTION's peer the keys of PENDING to fetch, by kind.
PENDING maps the owner's keys to the kinds asked, as
`drover-remote--prefetch' notes them: message `pre' for the details,
`chg' for the changes; 500 keys at most each."
  (let ((details nil)
        (changes nil))
    (maphash (lambda (key kinds)
               (let ((kinds (if (listp kinds) kinds '(details))))
                 (when (memq 'details kinds) (push key details))
                 (when (memq 'changes kinds) (push key changes))))
             pending)
    (cl-flet ((send (type keys)
                (when keys
                  (drover-remote--send
                   connection
                   (list :t type
                         :keys (vconcat (mapcar (lambda (key) (vector (symbol-name (car key)) (cdr key)))
                                                (seq-take keys 500))))))))
      (send "pre" details)
      (send "chg" changes))))

;;;; Acting on a peer's sessions

(defconst drover-remote--operations
  '((:interrupt . "interrupt") (:mark-seen . "mark-seen") (:archive . "archive")
    (:unarchive . "unarchive") (:delete . "delete") (:rename . "rename")
    (:send . "send") (:submit . "send")
    (:requests . "answer") (:answer . "answer") (:apply-options . "options")
    (:wrap-up . "wrap-up") (:set-notify . "notify") (:set-background-work . "background-work")
    (:set-stall-watch . "stall-watch")
    (:dismiss . "dismiss") (:fork . "fork") (:fork-hidden . "fork") (:compact . "compact")
    (:edit-pending . "withdraw") (:summarize . "summarize") (:fit-width . "fit-width"))
  "The operations of a peer's proxy forwarded to the owner, by action.
:respond is not: a request the owner does not answer for its peers is
answered in the session's terminal, which this host mirrors (see
`drover-remote--respond').")

(defconst drover-remote--session-ops '("fork" "compact" "withdraw" "summarize")
  "The actions on its sessions a host performs with \"session-ops\".")

(defun drover-remote--action-phrase (action object)
  "Return what ACTION does to OBJECT, a session or its sessions, a verb phrase.
OBJECT is \"it\" or \"its sessions\", which the phrase ends with."
  (let ((its (if (equal object "it") "its" "their")))
    (pcase action
      ("wrap-up" (format "wrap %s up" object))
      ("work-through" (format "have %s work through %s items" object its))
      ("notify" (format "keep a choice of notifications for %s" object))
      ("background-work" (format "keep a choice of %s work left running for %s" its object))
      ("stall-watch" (format "keep a choice of watching %s for stalls" object))
      ("withdraw" (format "take back the prompts %s unsent" (if (equal object "it") "it holds" "they hold")))
      ("summarize" (format "summarize %s anew" object))
      ("fit-width" (format "set the width of %s terminal%s" its (if (equal object "it") "" "s")))
      (_ (format "%s %s" action object)))))

(defun drover-remote--refusal (peer &optional session action)
  "Return why PEER takes no ACTION on SESSION now, a line, or nil when it does.
Without SESSION and ACTION, why it takes no action at all."
  (cond
   ((not (eq (drover-remote--peer-state peer) 'open))
    (format "%s is not connected" (drover-remote--label peer)))
   ((and action (not (drover-remote--allows-p (or (drover-remote--peer-granted peer) 'read) action)))
    (format "%s grants this host %s access" (drover-remote--label peer)
            (or (drover-remote--peer-granted peer) "read")))
   ((and session action
         (let ((ops (gethash (drover-session-id session) (drover-remote--peer-ops peer) 'unknown)))
           (and (listp ops) (not (member action ops)))))
    (format "%s does not %s" (drover-remote--label peer) (drover-remote--action-phrase action "it")))))

(defun drover-remote--supports (name session operation)
  "Return non-nil when the peer NAME takes OPERATION on SESSION now.
For the proxy's :supports: the operations forwarded need a connected
peer whose drover acts for others, an access allowing them, and the
owner's leave for SESSION; the others, recaps and previews, apply."
  (let ((action (alist-get operation drover-remote--operations)))
    (or (null action)
        (when-let* ((peer (drover-remote--peer name)))
          (not (drover-remote--refusal peer session action))))))

(defun drover-remote--unsupported (name session operation)
  "Return why the peer NAME takes no OPERATION on SESSION, for :unsupported."
  (when-let* ((action (alist-get operation drover-remote--operations)))
    (if-let* ((peer (drover-remote--peer name)))
        (drover-remote--refusal peer session action)
      (format "%s is not a peer" name))))

(defun drover-remote--act (name action session args then else &optional waited)
  "Have the peer NAME perform ACTION on SESSION, with ARGS, a plist.
THEN is called with no argument once the owner did, ELSE with a line
once it refused or failed, telling whether it may have been done all the
same (see `drover-remote--failed'), at most one of them once; for ACTION `send',
THEN gets a line instead when the owner queued the prompt, telling why
it waits, and WAITED, when given, is called with no argument just before
THEN when the owner tells the prompt went while SESSION waited on a
request of the user's.  When the owner tells what ACTION returned for
SESSION (:data, capability \"session-ops\"), THEN gets it as its second
argument, the first that line or nil: the key of a fork, as received,
the text of the prompts withdrawn.  Actions asked together go in few
requests, the next time Emacs is idle: acting on thousands of sessions
costs a few requests."
  (let ((peer (drover-remote--peer name)))
    (if-let* ((refusal (if peer (drover-remote--refusal peer session action) (format "%s is not a peer" name))))
        (funcall else (drover-remote--failed refusal))
      (push (list action (drover-session-id session) args then else waited
                  ;; For the history of the link, which names the sessions of a request.
                  (and (drover-session-title session) (drover-session-display-title session)))
            (drover-remote--peer-outbox peer))
      (unless (drover-remote--peer-flusher peer)
        (setf (drover-remote--peer-flusher peer)
              (run-at-time 0 nil (let ((link (drover-link peer)))
                                   (lambda ()
                                     (drover-with-reporting "remote actions"
                                       (let ((peer (drover-linked link)))
                                         (setf (drover-remote--peer-flusher peer) nil)
                                         (drover-remote--send-actions peer)))))))))))

(defun drover-remote--fail-outbox (peer why)
  "Fail the actions of PEER not sent yet, telling WHY."
  (let ((outbox (drover-remote--peer-outbox peer)))
    (setf (drover-remote--peer-outbox peer) nil)
    (when (drover-remote--peer-flusher peer)
      (cancel-timer (drover-remote--peer-flusher peer))
      (setf (drover-remote--peer-flusher peer) nil))
    (pcase-dolist (`(,_action ,_key ,_args ,_then ,else . ,_) outbox)
      (drover-with-reporting "remote actions"
        (funcall else (drover-remote--failed why))))))

(defun drover-remote--action-id (peer)
  "Return a new identifier of an action asked of PEER, unique across restarts."
  (format "%s-%s-%d" drover-host (substring (or (drover-remote--state-epoch (drover-remote--current)) "x") 0 8)
          (cl-incf (drover-remote--peer-serial peer))))

(defun drover-remote--send-actions (peer)
  "Send PEER the actions of its outbox: one request per action and arguments.
Each carries `drover-remote-action-batch' sessions at most, and an
identifier the owner answers again, rather than act twice, when the
request is asked again after its stream ended."
  (let ((outbox (reverse (drover-remote--peer-outbox peer)))
        (groups nil))
    (setf (drover-remote--peer-outbox peer) nil)
    (dolist (entry outbox)
      (let ((group (assoc (cons (nth 0 entry) (nth 2 entry)) groups)))
        (if group
            (push entry (cdr group))
          (push (list (cons (nth 0 entry) (nth 2 entry)) entry) groups))))
    (pcase-dolist (`((,action . ,args) . ,entries) (nreverse groups))
      (dolist (chunk (seq-partition (nreverse entries) drover-remote-action-batch))
        (drover-remote--send-chunk peer action args chunk)))))

(defun drover-remote--send-chunk (peer action args entries)
  "Ask PEER to perform ACTION with ARGS on the sessions of ENTRIES, of its outbox.
A scheduled prompt, naming its run (:run of ARGS), is asked once: its
queue looks for it before it goes again, where the identifier of an
action asked again tells nothing to a drover restarted meanwhile."
  (let ((id (drover-remote--action-id peer))
        (label (drover-remote--label peer)))
    (drover-remote--stat peer :actions-sent (length entries))
    (drover-remote--note-action peer "asked it to" action id
                                (mapcar (lambda (entry) (cons (nth 1 entry) (nth 6 entry))) entries))
    (drover-remote--request
     peer (append (list :op "act" :id id :action action
                        :keys (vconcat (mapcar (lambda (entry)
                                                 (let ((key (nth 1 entry)))
                                                   (vector (symbol-name (car key)) (cdr key))))
                                               entries)))
                  (and args (list :args args)))
     (lambda (reply error)
       (let ((out (and (null error) (plist-get reply :out)))
             (queued (and (null error) (equal action "send") (plist-get reply :queued)))
             (waits (and (null error) (equal action "send") (plist-get reply :waits)))
             (data (and (null error) (plist-get reply :data)))
             (facts (and (null error) (plist-get reply :fact))))
         (drover-with-reporting "remote actions"
           (when-let* ((peer (drover-remote--peer (drover-remote--peer-name peer))))
             (if error
                 (drover-remote--history-add peer 'act (format "request %s, to %s, failed: %s" id action error)
                                      drover-remote-history-action-line)
               (drover-remote--note-failures
                peer "it did not" action id
                (mapcar (lambda (entry) (drover-remote--session-name (nth 1 entry))) entries)
                (seq-map-indexed (lambda (_entry index)
                                   (let ((outcome (and (vectorp out) (length> out index) (aref out index))))
                                     (cond ((eq outcome t) t)
                                           ((stringp outcome) outcome)
                                           (t "it told no outcome"))))
                                 entries)))))
         (seq-do-indexed
          (lambda (entry index)
            (let* ((outcome (and (vectorp out) (length> out index) (aref out index)))
                   (why (and (vectorp queued) (length> queued index)
                             (drover-remote--line (aref queued index) 300)))
                   ;; What the action returned, checked by whoever takes it.
                   (value (and (vectorp data) (length> data index)
                               (not (eq (aref data index) :false))
                               (aref data index))))
              (when (and (eq outcome t) (functionp (nth 5 entry))
                         (vectorp waits) (length> waits index) (eq (aref waits index) t))
                (drover-with-reporting "remote actions"
                  (funcall (nth 5 entry))))
              (drover-with-reporting "remote actions"
                (cond ((and (eq outcome t) value) (funcall (nth 3 entry) why value))
                      ((and (eq outcome t) why) (funcall (nth 3 entry) why))
                      ((eq outcome t) (funcall (nth 3 entry)))
                      (error (funcall (nth 4 entry)
                                      (propertize (format "%s: %s" label error)
                                                  'drover-failure (get-text-property 0 'drover-failure error))))
                      ((stringp outcome)
                       (funcall (nth 4 entry)
                                (propertize (or (drover-bound-line outcome) "failed")
                                            'drover-failure
                                            (pcase (and (vectorp facts) (length> facts index) (aref facts index))
                                              ("unsent" 'unsent)
                                              ("refused" 'refused)
                                              (_ 'lost)))))
                      (t (funcall (nth 4 entry)
                                  (drover-remote--failed (format "%s told no outcome" label) t)))))))
          entries)))
     (+ (float-time) drover-remote-action-timeout)
     (and (plist-get args :run) t))))

(defun drover-remote--confirming (name action)
  "Return the operation of the peer NAME's proxy performing ACTION, a string.
It takes a session, THEN and ELSE, as the operations that confirm do."
  (lambda (session &optional then else)
    (drover-remote--act name action session nil (or then #'ignore)
                        (or else (lambda (message)
                                   (drover-warn "Could not %s %s: %s" action
                                                (drover-session-display-title session) message))))))

(defun drover-remote--rename (name session title)
  "Have the peer NAME rename SESSION to TITLE."
  (drover-remote--act name "rename" session (list :title (drover-bound-line title)) #'ignore
                      (lambda (message)
                        (drover-warn "Could not rename %s: %s" (drover-session-display-title session) message))))

(defun drover-remote--send-prompt (name session text token &optional attachments)
  "Have the peer NAME submit TEXT as a prompt of SESSION, for the proxy's :send.
The owner submits it through its backend, as it delivers a scheduled
prompt, or queues it while the session cannot take it, which is told.
ATTACHMENTS, the prompt's, each (BACKEND . DATA), carry their files
there, which its backend takes as its own attachments or names in the
text (see `drover-remote--attachment-args').  TOKEN, of
`drover-pending-check', tells the owner what to do with the requests
SESSION waits on: dismiss them first, or queue the prompt behind them.
SESSION has its turn only once the owner took the prompt, unless the
owner tells it went while SESSION waited on a request of the user's,
which the prompt waits behind (see `drover-hold-handed-off')."
  (let ((title (drover-session-display-title session))
        (label (drover-host-label name))
        (release (drover-hold-handed-off session))
        (pending (drover-pending-choice token)))
    (if (> (length text) drover-remote-prompt-limit)
        (progn
          (funcall release nil)
          (drover-warn "The prompt for %s is longer than %d characters, which go to another host at most; it is in the kill ring"
                       title drover-remote-prompt-limit))
      (let ((waited nil))
        (drover-remote--act name "send" session
                            (append (list :text (substring-no-properties text))
                                    (and pending (list :pending (symbol-name pending)))
                                    (and drover-sending-user-prompt (list :user t))
                                    (drover-remote--attachment-args name attachments title))
                            (lambda (&optional queued value)
                              (funcall release (not waited))
                              (cond
                               (waited
                                (drover-message "%s on %s waits on a request: the prompt goes once it is settled"
                                                title label))
                               (queued
                                (drover-message "%s on %s queued the prompt: %s" title label queued))
                               (t (drover-message "%s took the prompt" title)))
                              (drover-remote--tell-prompt-data title value))
                            (lambda (message)
                              (funcall release nil)
                              (drover-warn "%s did not take the prompt: %s; it is in the kill ring"
                                           title message))
                            (lambda () (setq waited t)))))))

(defun drover-remote--tell-prompt-data (title value)
  "Tell what a prompt of this host's user did on its session TITLE there.
VALUE is what its owner answered (capability \"send-user\"): the
drafts it approved, and those it named asking for more, which it did not."
  (when (plistp value)
    (cl-flet ((numbers (field)
                (let ((given (plist-get value field)))
                  (and (vectorp given)
                       (seq-take (seq-filter #'natnump (append given nil)) 16)))))
      (require 'drover-drafts)
      (let ((done (list :approved (numbers :approved) :nearly (numbers :nearly) :plans (numbers :plans))))
        (pcase-dolist (`(,noun . ,numbers) (drover-drafts-prompt-groups done :approved))
          (drover-message "%s%s %s of %s approved" noun (if (cdr numbers) "s" "")
                          (mapconcat (lambda (number) (format "#%d" number)) numbers " and ") title))
        (dolist (line (drover-drafts-nearly-lines done title))
          (drover-message "%s" line))))))

;;;;; Files a prompt carries

(defun drover-remote--attachment-name (name taken)
  "Return NAME, of a file attached, as the name it goes by, none of TAKEN.
One component, of no character a file name cannot hold on some host,
200 characters at most; one already taken gets a number first."
  (let* ((base (replace-regexp-in-string "[][\\/:*?\"<>|[:cntrl:]]" "_"
                                         (file-name-nondirectory (or name ""))))
         (base (if (member (string-trim base) '("" "." "..")) "attachment"
                 (drover-bound-line (string-trim base) 200)))
         (candidate base)
         (count 1))
    (while (member candidate taken)
      (setq candidate (format "%d-%s" (cl-incf count) base)))
    candidate))

(defun drover-remote--encode-attachments (attachments)
  "Return the files ATTACHMENTS attach, as a prompt carries them to a peer.
ATTACHMENTS, each (BACKEND . DATA), as the prompt's labels carry them.
A cons (FILES . LEFT): FILES, a vector of [NAME BASE64], the files of
this host their backends' :attachment-file tell, or their contents,
`drover-remote-attachment-count' of them at most, of
`drover-remote-attachment-limit' bytes in all; LEFT, how many of
ATTACHMENTS could not go so, attaching no such file or past the limits."
  (let ((room drover-remote-attachment-limit)
        (files nil)
        (names nil)
        (left 0))
    (dolist (attachment attachments)
      (let* ((function (drover-backend-property (car attachment) :attachment-file))
             (file (and (functionp function)
                        (drover-with-reporting "remote attachments"
                          (funcall function (cdr attachment)))))
             (data (let ((data (plist-get file :data)))
                     (and (stringp data)
                          (if (multibyte-string-p data) (encode-coding-string data 'utf-8) data))))
             (path (and (stringp (plist-get file :file)) (plist-get file :file)))
             (size (cond (data (length data))
                         ((and path (file-regular-p path)) (file-attribute-size (file-attributes path))))))
        (if (not (and size (<= size room) (length< files drover-remote-attachment-count)))
            (cl-incf left)
          (let ((bytes (or data (with-temp-buffer
                                  (set-buffer-multibyte nil)
                                  (insert-file-contents-literally path)
                                  (buffer-string))))
                (name (drover-remote--attachment-name (or (plist-get file :name) path) names)))
            (setq room (- room (length bytes)))
            (push name names)
            (push (vector name (base64-encode-string bytes t)) files)))))
    (cons (vconcat (nreverse files)) left)))

(defun drover-remote--attachment-args (name attachments title)
  "Return the arguments carrying the files of ATTACHMENTS to the peer NAME.
\(:files FILES), as `drover-remote--encode-attachments' makes FILES, or
nil.  Those that cannot go are told, as going to TITLE, a session's
title or what starts, as their labels in the text alone."
  (when (and attachments (drover-remote--peer name))
    (let* ((encoded (drover-remote--encode-attachments attachments))
           (left (cdr encoded)))
      (when (> left 0)
        (drover-warn "%d attachment%s went to %s as text only: no file of this host, or past %d files or %d MB"
                     left (if (= left 1) "" "s") title
                     drover-remote-attachment-count (/ drover-remote-attachment-limit 1024 1024)))
      (and (length> (car encoded) 0)
           (list :files (car encoded))))))

(defun drover-remote--check-files (value &optional count limit)
  "Return VALUE, the files of a prompt a peer sent, checked, or a line why not.
A list of (NAME . BYTES), NAME a file name of one component, all
distinct, COUNT of them at most, of LIMIT bytes in all: by default
`drover-remote-attachment-count' and `drover-remote-attachment-limit',
those of a prompt's files."
  (let ((count (or count drover-remote-attachment-count))
        (limit (or limit drover-remote-attachment-limit)))
    (if (not (and (vectorp value) (<= 1 (length value) count)))
        (format "no files, or more than %d" count)
      (let ((room limit)
            (files nil))
        (catch 'refused
          (seq-doseq (file value)
            (let* ((pair (and (vectorp file) (length= file 2)))
                   (name (and pair (aref file 0)))
                   (bytes (and pair (stringp (aref file 1))
                               (<= (length (aref file 1)) (* 2 limit))
                               (ignore-errors (base64-decode-string (aref file 1))))))
              (cond
               ((not (and (drover-remote--relative-name-p name 201) (not (string-search "/" name))
                          (not (assoc name files))))
                (throw 'refused "a file of no name, or of a name taken"))
               ((not bytes) (throw 'refused "a file not in base64"))
               ((length> bytes room)
                (throw 'refused (format "files of more than %d MB" (/ limit 1024 1024)))))
              (setq room (- room (length bytes)))
              (push (cons name bytes) files)))
          (nreverse files))))))

(defun drover-remote--attachments-directory ()
  "Return the directory where the files the prompts of peers carried are kept."
  (expand-file-name "remote-attachments/" drover-state-directory))

(defun drover-remote--keep-files (peer id files)
  "Write FILES, of a prompt PEER sent in request ID, and return where they went.
FILES as `drover-remote--check-files' returns them, in a directory of
their own under `drover-remote--attachments-directory', by peer and
request.  Return their absolute names, in order, or a line telling why
they could not be written.  Those older than
`drover-remote-attachment-days' go meanwhile."
  (drover-remote--sweep-attachments)
  (let ((directory (file-name-as-directory
                    (expand-file-name
                     (if (string-match-p "\\`[A-Za-z0-9][A-Za-z0-9._-]*\\'" id) id (md5 id))
                     (expand-file-name (drover-remote--peer-name peer) (drover-remote--attachments-directory))))))
    (condition-case err
        (progn
          (make-directory directory t)
          (mapcar (lambda (file)
                    (let ((path (expand-file-name (car file) directory))
                          (coding-system-for-write 'no-conversion))
                      (write-region (cdr file) nil path nil 'silent)
                      path))
                  files))
      (error (format "the files were not written: %s" (drover-error-message err))))))

(defun drover-remote--sweep-attachments ()
  "Delete the files of peers' prompts older than `drover-remote-attachment-days'.
Each request's directory goes whole once older than that."
  (let ((root (drover-remote--attachments-directory))
        (before (- (float-time) (* 86400 drover-remote-attachment-days))))
    (when (file-directory-p root)
      (dolist (peer (directory-files root t "\\`[^.]"))
        (when (file-directory-p peer)
          (dolist (request (directory-files peer t "\\`[^.]"))
            (when (and (file-directory-p request)
                       (< (float-time (file-attribute-modification-time (file-attributes request))) before))
              (drover-with-reporting "remote attachments"
                (delete-directory request t)))))))))

(defun drover-remote--args-keeping-files (peer id args)
  "Return ARGS, a prompt's arguments PEER sent in request ID, its files written.
Their :files, checked, give way to :paths, where they went (see
`drover-remote--keep-files'); a line tells why they could not be."
  (let ((paths (drover-remote--keep-files peer id (plist-get args :files))))
    (if (stringp paths)
        paths
      (append (list :paths paths)
              (cl-loop for (key value) on args by #'cddr unless (eq key :files) nconc (list key value))))))

(defun drover-remote--prompt-of (record text paths &optional queued)
  "Return TEXT and the files of PATHS as the backend of RECORD takes them.
A cons (TEXT . ATTACHMENTS): the files go as its attachments, made by
its :attach-file, unless QUEUED, a prompt kept as text; those that do
not are named at the end of TEXT, for its agent to read."
  (let ((attach (and (not queued) (drover-backend-property record :attach-file)))
        (attachments nil)
        (named nil))
    (dolist (path paths)
      (let ((data (and (functionp attach)
                       (drover-with-reporting "remote attachments"
                         (funcall attach record path (file-name-nondirectory path))))))
        (if data (push data attachments) (push path named))))
    (cons (if named
              (concat text "\n\nFiles attached to this prompt:\n"
                      (mapconcat (lambda (path) (format "- `%s`\n" path)) (nreverse named) ""))
            text)
          (nreverse attachments))))

(defun drover-remote--submit (name session text then else)
  "Have the peer NAME submit TEXT as a prompt of SESSION, then call THEN, or ELSE.
For the proxy's :submit: the owner submits it through its backend, as it
delivers a scheduled prompt, and THEN is called once it did, with a line
telling why the prompt waits when the owner queued it instead, ELSE with
a line once it refused or failed, and what is known of the prompt, as a
backend's :submit tells it: `refused' for good, or t, not sent.  A
scheduled prompt goes with its run, the text property `drover-run' of
TEXT, by which the owner tells whether it got it."
  (if (> (length text) drover-remote-prompt-limit)
      (funcall else (format "the prompt is longer than %d characters, which go to another host at most"
                            drover-remote-prompt-limit)
               'refused)
    (drover-remote--act name "send" session
                        (append (list :text (substring-no-properties text))
                                (when-let* ((run (and (not (string-empty-p text))
                                                      (get-text-property 0 'drover-run text))))
                                  (list :run (substring-no-properties run))))
                        then
                        (lambda (message)
                          (apply else message (pcase (get-text-property 0 'drover-failure message)
                                                ('unsent (list t))
                                                ('refused (list 'refused))))))))

(defun drover-remote--apply-options-there (name session options then &optional else)
  "Have the peer NAME apply OPTIONS to SESSION, then call THEN once.
For the proxy's :apply-options: OPTIONS, explicit and filtered for
SESSION already, go as the action `options', a model as the peer named
it, [PROVIDER, ID].  ELSE receives a refusal or failure string.  Without
ELSE, a failure is reported and THEN runs for legacy callers."
  (let* ((agent (plist-get options :agent))
         (model (plist-get options :model))
         (variant (plist-get options :variant))
         (args (append
                (and (stringp agent) (not (string-empty-p agent))
                     (list :agent (substring-no-properties (drover-bound-line agent 200))))
                (and (drover-model-p model) (drover-model-id model)
                     (list :model (vector (or (drover-model-provider-id model) :false)
                                          (substring-no-properties (drover-model-id model)))))
                (and variant (symbolp variant) (list :variant (symbol-name variant))))))
    (if (null args)
        (funcall then)
      (drover-remote--act name "options" session args
                          (lambda (&rest _) (funcall then))
                          (lambda (message)
                            (if else (funcall else message)
                              (drover-warn "%s did not apply the options: %s"
                                           (drover-session-display-title session) message)
                              (funcall then)))))))

(defun drover-remote--settable-there (name session)
  "Return which of :agent, :model and :variant the peer NAME can change of SESSION.
For the proxy's :settable, as the owner's record told; all three when
it told nothing, as an older drover's records."
  (let ((settable (when-let* ((peer (drover-remote--peer name)))
                    (drover-remote--peer-settable peer))))
    (if settable
        (gethash (drover-session-id session) settable '(:agent :model :variant))
      '(:agent :model :variant))))

(defun drover-remote--fetch-requests (name session callback)
  "Fetch from the peer NAME what the pending requests of SESSION ask.
For the proxy's :requests: CALLBACK gets them, as the owner's backend
tells them, checked and bounded, or (:failure MESSAGE).  Nothing waits."
  (let ((peer (drover-remote--peer name)))
    (if-let* ((refusal (if peer (drover-remote--refusal peer session "answer") (format "%s is not a peer" name))))
        (funcall callback (list :failure refusal))
      (drover-remote--request
       peer (list :op "requests" :key (drover-remote--wire-key session))
       (lambda (reply error)
         (funcall callback (if error
                               (list :failure error)
                             (drover-remote--decode-requests (plist-get reply :requests)))))))))

(defun drover-remote--answer-request (name session id answer then else)
  "Have the peer NAME answer the request ID of SESSION with ANSWER.
For the proxy's :answer, ANSWER as the backends' :answer takes it; THEN
is called once the owner answered, ELSE with a line."
  (let ((args (cond
               ((plist-get answer :dismiss) (list :request id :dismiss t))
               ((plist-get answer :decision) (list :request id :decision (plist-get answer :decision)))
               (t (list :request id
                        :answer (vconcat (mapcar (lambda (pair) (vector (car pair) (cdr pair)))
                                                 (plist-get answer :answer))))))))
    (drover-remote--act name "answer" session args then else)))

(defun drover-remote--fork (name session then else)
  "Have the peer NAME fork SESSION in no window, then give THEN the fork.
For the proxy's :fork-hidden: the owner forks SESSION through its own
backend and tells the fork's key, whose record THEN gets once the
owner's records bring it (see `drover-remote--await-record'); ELSE gets
a line, at most one of them once.  What follows a fork here, such as
opening it (`drover-fork-shown') or an agent's prompt to it, is what
follows a fork of this host's."
  (drover-remote--act name "fork" session nil
                      (lambda (&optional _why data)
                        (let ((peer (drover-remote--peer name))
                              (key (drover-remote--key data)))
                          (cond ((not peer) (funcall else (format "%s is not a peer" name)))
                                ((not key)
                                 (funcall else (format "%s told no fork" (drover-remote--label peer))))
                                (t (drover-remote--await-record peer key then else)))))
                      else))

(defun drover-remote--await-record (peer key then else)
  "Call THEN with PEER's record of the owner's session KEY, once there is one.
At once when PEER holds it, else as the owner's records bring it (see
`drover-remote--report'); ELSE gets a line when they have not within
`drover-remote-request-timeout' seconds, or once PEER closes."
  (if-let* ((record (drover-remote--peer-session peer key)))
      (funcall then record)
    (let ((entry (list key then else nil))
          (link (drover-link peer)))
      (setf (nth 3 entry)
            (run-at-time drover-remote-request-timeout nil
                         (lambda ()
                           (drover-with-reporting "remote records"
                             (when-let* ((peer (drover-linked link))
                                         ((memq entry (drover-remote--peer-awaited peer))))
                               (setf (drover-remote--peer-awaited peer)
                                     (delq entry (drover-remote--peer-awaited peer)))
                               (funcall else (format "%s did not send the session's record in %ds"
                                                     (drover-remote--label peer)
                                                     drover-remote-request-timeout)))))))
      (push entry (drover-remote--peer-awaited peer)))))

(defun drover-remote--awaited-arrived (peer keys)
  "Give those awaiting them the records PEER now holds of KEYS, owner's keys."
  (dolist (entry (drover-remote--peer-awaited peer))
    (when-let* (((member (car entry) keys))
                (record (drover-remote--peer-session peer (car entry))))
      (setf (drover-remote--peer-awaited peer) (delq entry (drover-remote--peer-awaited peer)))
      (cancel-timer (nth 3 entry))
      (drover-with-reporting "remote records"
        (funcall (nth 1 entry) record)))))

(defun drover-remote--fail-awaited (peer why)
  "Fail the records PEER awaits, telling WHY."
  (let ((awaited (drover-remote--peer-awaited peer)))
    (setf (drover-remote--peer-awaited peer) nil)
    (dolist (entry awaited)
      (cancel-timer (nth 3 entry))
      (drover-with-reporting "remote records"
        (funcall (nth 2 entry) why)))))

(defun drover-remote--compact (name session)
  "Have the peer NAME compact the conversation of SESSION.
For the proxy's :compact."
  (let ((title (drover-session-display-title session)))
    (funcall (drover-remote--confirming name "compact") session
             (lambda (&rest _)
               (drover-message "%s compacts the conversation of %s" (drover-host-label name) title)))))

(defun drover-remote--set-width (name session columns)
  "Have the peer NAME give the terminal of SESSION COLUMNS columns.
For the proxy's :fit-width."
  (let ((title (drover-session-display-title session)))
    (drover-remote--act name "fit-width" session (list :columns columns)
                        (lambda (&rest _)
                          (drover-message "The terminal of %s on %s: %d columns" title
                                          (drover-host-label name) columns))
                        (lambda (message)
                          (drover-warn "Could not fit the terminal of %s: %s" title message)))))

(defun drover-remote--pending-there (name session)
  "Return 1 when the peer NAME tells SESSION holds prompts unsent, else 0.
For the proxy's :pending-prompts: the owner offers to take them back
\(the record's :ops hold \"withdraw\") only while it holds some, and
tells not how many."
  (if-let* ((peer (drover-remote--peer name))
            ((member "withdraw" (gethash (drover-session-id session) (drover-remote--peer-ops peer)))))
      1
    0))

(defun drover-remote--edit-pending (name session)
  "Have the peer NAME take back the prompts SESSION holds unsent, to edit here.
For the proxy's :edit-pending: the owner withdraws them all, nothing
there asking which, and tells their text, which goes to drover's
prompt, set to go to SESSION, as a prompt withdrawn here goes (see
`drover-prompt-edit-for')."
  (let ((title (drover-session-display-title session))
        (label (drover-host-label name)))
    (drover-remote--act name "withdraw" session nil
                        (lambda (&optional _why text)
                          (if (not (and (stringp text) (not (string-empty-p text))))
                              (drover-message "%s on %s held no prompt unsent" title label)
                            (require 'drover-prompt)
                            (drover-prompt-edit-for session (string-limit text drover-remote-prompt-limit))
                            (when (length> text drover-remote-prompt-limit)
                              (drover-warn "The prompts taken back from %s are longer than %d characters: only those came"
                                           title drover-remote-prompt-limit))))
                        (lambda (message)
                          (drover-warn "Could not take back the prompts of %s: %s" title message)))))

(defun drover-remote--silence (peer)
  "Return how long PEER has been silent, in seconds, when it seems frozen.
Nil while it is not.  A peer answers the pings spyglass sends once it
has been silent its heartbeat interval (see `drover-remote--heartbeat'),
looked at every half interval: silent twice the interval, it is
stopped, busy for long, or frozen in a question, though its connection
is dropped only past the heartbeat's timeout.  Silent while this Emacs
could hear it, as spyglass counts it (`spyglass-connection-silence'):
right after a command kept Emacs, the peer's answer waits unread, and
the wait for it gave up at once."
  (when-let* ((connection (drover-remote--peer-connection peer))
              ((spyglass-connection-live-p connection))
              (silent (ignore-errors
                        (if (fboundp 'spyglass-connection-silence)
                            (spyglass-connection-silence connection)
                          (- (float-time) (spyglass-connection-last-recv connection))))))
    (and (> silent (* 2 (car (drover-remote--heartbeat peer)))) silent)))

(defun drover-remote--await (peer done timeout)
  "Wait in a command until DONE, a function of no argument, returns non-nil.
Emacs reads processes and runs timers meanwhile.  Return t once DONE
did, else why the wait stopped, a line: TIMEOUT seconds passed; PEER,
which DONE waits for, fell silent (see `drover-remote--silence'), as a
peer frozen in a question stays until its connection is dropped; or a
key was typed, which stops the wait without quitting, the key read
next.  Past a second, the echo area tells what it waits for."
  (let* ((start (float-time))
         (deadline (+ start timeout))
         (label (drover-remote--label peer))
         (told nil)
         (why nil)
         (done-p nil))
    (while (not (or (setq done-p (funcall done)) why))
      (setq why (cond ((>= (float-time) deadline)
                       (format "%s did not answer in %ss" label timeout))
                      ((when-let* ((silent (drover-remote--silence peer)))
                         (format "%s has not been heard from for %ds" label (round silent))))
                      ((input-pending-p) (format "stopped waiting for %s" label))))
      (unless why
        (when (and (not told) (> (- (float-time) start) 1))
          (setq told t)
          (let ((message-log-max nil))
            (message "Waiting for %s... (any key stops waiting)" label)))
        (accept-process-output nil 0.02)))
    (when told
      (let ((message-log-max nil))
        (message nil)))
    (if done-p t why)))

(defun drover-remote--wait (peer message timeout)
  "Ask PEER MESSAGE and wait for its answer, TIMEOUT seconds at most.
Return (REPLY ERROR).  Only for a command that must answer from it:
Emacs reads processes and runs timers meanwhile, and the wait stops
early when PEER falls silent or a key is typed (see
`drover-remote--await')."
  (let ((answer nil))
    (drover-remote--request peer message (lambda (reply error) (setq answer (list reply error)))
                            (+ (float-time) timeout) t)
    (let ((outcome (drover-remote--await peer (lambda () answer) timeout)))
      (or answer (list nil outcome)))))

(defun drover-remote--decode-body (body told)
  "Return BODY, a question's body received, and its length TOLD, as (BODY . WHOLE).
BODY is bounded as this host bounds bodies (see
`drover-bound-question-body'); WHOLE is the length of the whole body,
the larger of TOLD, the length its owner tells when it cut it, and of
BODY as received when this host cut it again, or nil when nothing was
cut.  Nil when BODY is not a string or is blank."
  (when-let* ((bounded (drover-bound-question-body body)))
    (let ((told (and (natnump told) (length< (car bounded) told) told)))
      (cons (car bounded)
            (if (and told (cdr bounded)) (max told (cdr bounded)) (or told (cdr bounded)))))))

(defun drover-remote--decode-field (field)
  "Return FIELD, of a question received, checked and bounded, or nil.
A field of an older owner tells neither :description nor :body: its
:title is then its header, else its question."
  (when-let* (((and (consp field) (keywordp (car field))))
              (key (drover-remote--line (plist-get field :key) 64)))
    (let* ((title (or (drover-remote--line (plist-get field :title)) key))
           (description (let ((text (drover-remote--text (plist-get field :description))))
                          (and text (not (string-blank-p text)) (string-trim text))))
           (body (drover-remote--decode-body (plist-get field :body) (plist-get field :body-cut)))
           (options (plist-get field :options)))
      (list :key key
            :type (let ((type (plist-get field :type)))
                    (if (member type '("string" "multiselect" "boolean" "number" "integer"))
                        type "string"))
            :title title
            :description (and description (not (equal description title)) description)
            :body (car body)
            :body-cut (cdr body)
            :options (and (vectorp options)
                          (seq-keep (lambda (item) (drover-remote--line item 200)) (seq-take options 50)))
            :custom (eq (plist-get field :custom) t)))))

(defun drover-remote--decode-requests (data)
  "Return the requests DATA, received, tells, checked and bounded, oldest first."
  (cl-flet ((strings (value limit)
              (and (vectorp value)
                   (delq nil (mapcar (lambda (item) (drover-remote--line item 200)) (seq-take value limit))))))
    (and (vectorp data)
         (delq nil
               (mapcar (lambda (request)
                         (when-let* (((and (consp request) (keywordp (car request))))
                                     (id (drover-remote--line (plist-get request :id) 200)))
                           (list :id id
                                 :kind (if (equal (plist-get request :kind) "permission") 'permission 'question)
                                 :title (or (drover-remote--line (plist-get request :title)) "Request")
                                 :detail (drover-remote--text (plist-get request :detail))
                                 :choices (seq-filter (lambda (choice) (member choice '("once" "always" "reject")))
                                                      (strings (plist-get request :choices) 3))
                                 :fields (delq nil
                                               (mapcar #'drover-remote--decode-field
                                                       (seq-take (or (and (vectorp (plist-get request :fields))
                                                                          (plist-get request :fields))
                                                                     [])
                                                                 20))))))
                       (seq-take data 20))))))

(defun drover-remote--encode-requests (requests)
  "Return REQUESTS, as a backend's :requests tells them, as they travel.
A field's :description, :body and :body-cut travel only when it has
them: an older peer reads none of them."
  (vconcat
   (mapcar (lambda (request)
             (list :id (format "%s" (plist-get request :id))
                   :kind (symbol-name (or (plist-get request :kind) 'question))
                   :title (or (drover-remote--plain (plist-get request :title)) "")
                   :detail (or (drover-remote--plain (plist-get request :detail)) :false)
                   :choices (vconcat (plist-get request :choices))
                   :fields (vconcat (mapcar (lambda (field)
                                              (append
                                               (list :key (or (plist-get field :key) "")
                                                     :type (or (plist-get field :type) "string")
                                                     :title (or (drover-remote--plain (plist-get field :title)) ""))
                                               (when-let* ((description (drover-remote--plain (plist-get field :description))))
                                                 (list :description description))
                                               (when-let* ((body (drover-remote--plain (plist-get field :body))))
                                                 (list :body body))
                                               (when (natnump (plist-get field :body-cut))
                                                 (list :body-cut (plist-get field :body-cut)))
                                               (list :options (vconcat (plist-get field :options))
                                                     :custom (if (plist-get field :custom) t :false))))
                                            (plist-get request :fields)))))
           (seq-take (seq-filter #'consp requests) 20))))

(declare-function opencode-question-from-field "opencode-question" (field))
(declare-function opencode-question-initial-state "opencode-question" (question))
(declare-function opencode-question-answer "opencode-question" (questions states))
(declare-function opencode-question-show "opencode-question" (&rest arguments))
(declare-function opencode-respond-session "opencode-requests" (id &optional other-window in-place))
(declare-function opencode-command-keys "opencode-common" (command &optional keymap))

(defvar drover-remote--questions (make-hash-table :test #'equal)
  "What is chosen in the questions of peers' sessions answered here, by request.
Each is the state the question panel keeps, by (PEER-NAME KEY ID): a
question put away shows again where it was.")

(defun drover-remote--read-decision (request host)
  "Read the decision on the permission REQUEST, of a session of HOST.
Return it as the action \"answer\" sends it: (:request ID :decision
CHOICE).  The minibuffer reads it, its prompt telling the request's
detail."
  (let ((title (format "%s (%s)" (plist-get request :title) host)))
    (list :request (plist-get request :id)
          :decision (completing-read (format-prompt (concat title (and (plist-get request :detail)
                                                                       (concat "\n" (drover-bound-lines (plist-get request :detail) 6) "\n")))
                                                    "once")
                                     (or (plist-get request :choices) '("once" "always" "reject"))
                                     nil t nil nil "once"))))

(defun drover-remote--field-question (field)
  "Return FIELD, of a question another host tells, as opencode.el's panel asks it.
Its options are their labels, which its owner takes as its answer; a
body its owner cut says so at its end."
  (opencode-question-from-field
   (list (cons 'key (plist-get field :key))
         (cons 'type (plist-get field :type))
         (cons 'title (plist-get field :title))
         (cons 'description (plist-get field :description))
         (cons 'body (when-let* ((body (plist-get field :body)))
                       (concat body
                               (when-let* ((whole (plist-get field :body-cut)))
                                 (format "\n\n*The rest of the body is cut: it has %d characters in all.*"
                                         whole)))))
         (cons 'custom (plist-get field :custom))
         (cons 'options (mapcar (lambda (label) (list (cons 'value label) (cons 'label label)))
                                (plist-get field :options))))))

(defun drover-remote--send-answer (name session answer &optional dismissal)
  "Have the peer NAME give ANSWER to the request of SESSION it names.
ANSWER is (:request ID ...) as the action \"answer\" sends it.  An answer
hands SESSION its turn back; a DISMISSAL, which ANSWER then is, does not."
  (let ((title (drover-session-display-title session))
        (label (if-let* ((peer (drover-remote--peer name))) (drover-remote--label peer) name)))
    (drover-remote--act name "answer" session answer
                        (lambda ()
                          (drover-message "%s %s on %s" (if dismissal "Dismissed the request of" "Answered")
                                          title label)
                          (unless dismissal
                            (drover-note-handed-off session 'answer 'drover)))
                        (lambda (message) (drover-warn "Could not answer %s: %s" title message)))))

(defun drover-remote--ask-question (name session request host)
  "Ask the question REQUEST, of SESSION of the peer NAME on HOST, here.
It shows in opencode.el's question panel, as a question of a session
of this host shows, named by SESSION and HOST; put away, it shows again
where it was the next time it is answered.  Its answer, or its
dismissal, goes to the owner, which gives it through its backend."
  (require 'opencode-question)
  (let* ((questions (mapcar #'drover-remote--field-question (plist-get request :fields)))
         (id (plist-get request :id))
         (slot (list name (drover-session-id session) id))
         (state (or (gethash slot drover-remote--questions)
                    (puthash slot (list :answers (vconcat (mapcar #'opencode-question-initial-state questions))
                                        :index 0)
                             drover-remote--questions)))
         (title (drover-session-display-title session))
         (kind (plist-get request :title)))
    (cl-flet ((done (answer &optional dismissal)
                (remhash slot drover-remote--questions)
                (drover-with-reporting "remote answer"
                  (drover-remote--send-answer name session answer dismissal))))
      (opencode-question-show
       :questions questions :state state
       :heading (concat (propertize title 'face 'bold) (propertize (concat "  " host) 'face 'shadow)
                        (unless (member kind '("Question" "Questions"))
                          (concat "\n" (propertize kind 'face 'bold))))
       :submit (lambda ()
                 (done (list :request id
                             :answer (vconcat (mapcar (lambda (pair) (vector (symbol-name (car pair)) (cdr pair)))
                                                      (opencode-question-answer questions (plist-get state :answers)))))))
       :dismiss (lambda () (done (list :request id :dismiss t) t))
       :closed (lambda ()
                 (drover-message "Question of %s put away; %s answers it"
                                 title (opencode-command-keys 'drover-respond)))))))

(defun drover-remote--respond (name session)
  "Answer the oldest request of SESSION, a session of the peer NAME, here.
For the proxy's :respond.  An OpenCode session is answered as one of
this host's, in opencode.el's question panel or permission menu,
through its owner's service, which the owner relays (see
`drover-remote--answer-opencode').  The request of another session, or
of an owner relaying no OpenCode service, comes from its owner as data,
waited for a few seconds: a question shows in the same panel, a
permission is read in the minibuffer, and the owner gives the answer
through its backend, its records then telling the request answered (see
`drover-remote--answer-here').  A request the owner does not answer for
its peers, as a terminal's, is answered in the session's buffer here,
its terminal's mirror, which opens (see `drover-open')."
  (let* ((peer (or (drover-remote--peer name) (user-error "%s is not a peer" name)))
         (label (drover-remote--label peer)))
    (when-let* ((refusal (drover-remote--refusal peer)))
      (user-error "%s" refusal))
    (cond
     ((and (eq (drover-session-origin session) 'opencode)
           (not (drover-remote--why-no-opencode peer)))
      ;; The relay posts the answer: what the access granted allows, not the owner's backend.
      (when-let* ((refusal (drover-remote--refusal peer nil "answer")))
        (user-error "%s" refusal))
      (drover-remote--answer-opencode peer session))
     ((drover-remote--refusal peer session "answer")
      (drover-open session)
      (drover-message "Answer %s in its terminal; %s answers it for no other host"
                      (drover-session-display-title session) label))
     (t (drover-remote--answer-here name peer session)))))

(defun drover-remote--answer-opencode (peer session)
  "Answer in place the oldest request of SESSION, an OpenCode session of PEER.
opencode.el answers it as it answers a session of this host's, through
PEER's service, which PEER relays: SESSION's buffer, opened hidden first
if need be (see `drover-remote--oc-ensure'), loads what the session
waits on, and the answer goes from it.  A subagent's request comes
first when the session has none of its own."
  (require 'opencode-requests)
  (let ((id (cdr (drover-session-id session))))
    (drover-remote--oc-ensure peer session
                              (lambda (_buffer) (opencode-respond-session id nil t)))))

(defun drover-remote--answer-here (name peer session)
  "Answer here the oldest request of SESSION, of the peer NAME, as told.
PEER is NAME's, which tells what the request asks, waited for 10
seconds at most.  A question is then asked in opencode.el's question
panel (see `drover-remote--ask-question'), a permission in the
minibuffer, and the owner gives the answer (see
`drover-remote--respond')."
  (let ((label (drover-remote--label peer)))
    (pcase-let ((`(,reply ,error) (drover-remote--wait
                                   peer (list :op "requests" :key (drover-remote--wire-key session)) 10)))
      (when error
        (user-error "%s: %s" label error))
      (let ((requests (drover-remote--decode-requests (plist-get reply :requests))))
        (unless requests
          (user-error "%s has no request pending on %s" (drover-session-display-title session) label))
        ;; What is chosen in a question no longer asked goes.
        (let ((key (drover-session-id session))
              (ids (mapcar (lambda (request) (plist-get request :id)) requests)))
          (dolist (slot (hash-table-keys drover-remote--questions))
            (when (and (equal (car slot) name) (equal (cadr slot) key) (not (member (caddr slot) ids)))
              (remhash slot drover-remote--questions))))
        (let ((request (car requests)))
          (if (eq (plist-get request :kind) 'permission)
              (drover-remote--send-answer name session (drover-remote--read-decision request label))
            (drover-remote--ask-question name session request label)))))))

;;;; Performing a peer's actions

(defconst drover-remote--id-regexp "\\`[A-Za-z0-9._-]\\{1,96\\}\\'"
  "What the identifier of an action a peer asks may be.")

(defun drover-remote--refuse-action (peer action why)
  "Note that this host refused PEER's ACTION because of WHY; return WHY.
A refusal is told once per `drover-error-interval' by peer and action."
  (drover-remote--event peer 'refused "refused to %s: %s" action why)
  (when (drover--report-due-p (list "remote refusal" (drover-remote--peer-name peer) action))
    (drover-warn "Refused %s's request to %s: %s" (drover-remote--label peer) action why))
  why)

(defun drover-remote--check-options (args required)
  "Return the options ARGS of an action carry, checked: (:agent :model :variant).
:model is (PROVIDER . ID), PROVIDER nil for a model known by its bare
identifier.  A string tells why they do not fit; with REQUIRED, when
none is given."
  (let ((agent (plist-get args :agent))
        (model (plist-get args :model))
        (variant (plist-get args :variant)))
    (cond
     ((not (or (memq agent '(nil :false)) (drover-remote--line agent 200)))
      "an agent of no known shape")
     ((not (or (memq model '(nil :false))
               (and (vectorp model) (= (length model) 2)
                    (or (eq (aref model 0) :false) (drover-remote--line (aref model 0) 200))
                    (drover-remote--line (aref model 1) 200))))
      "a model of no known shape")
     ((not (or (memq variant '(nil :false)) (drover-remote--symbol variant)))
      "a variant of no known shape")
     ((and required (memq agent '(nil :false)) (memq model '(nil :false)) (memq variant '(nil :false)))
      "no options")
     (t (list :agent (and (stringp agent) (drover-remote--line agent 200))
              :model (and (vectorp model)
                          (cons (and (stringp (aref model 0)) (drover-remote--line (aref model 0) 200))
                                (drover-remote--line (aref model 1) 200)))
              :variant (and (stringp variant) (drover-remote--symbol variant)))))))

(defun drover-remote--check-args (action args)
  "Return ARGS of ACTION, received, checked and bounded, as a plist.
A string tells why they do not fit."
  (let ((args (and (consp args) (keywordp (car args)) args)))
    (pcase action
      ("rename" (let ((title (drover-remote--line (plist-get args :title))))
                  (if title (list :title title) "no title")))
      ((or "notify" "background-work" "stall-watch")
       (if (memq (plist-get args :on) '(t :false))
           (list :on (eq (plist-get args :on) t))
         "neither on nor off"))
      ("send" (let ((text (plist-get args :text))
                    (options (drover-remote--check-options args nil))
                    (pending (plist-get args :pending))
                    (files (and (not (memq (plist-get args :files) '(nil :false)))
                                (drover-remote--check-files (plist-get args :files)))))
                (cond
                 ((not (and (stringp text) (not (string-blank-p text))
                            (<= (length text) drover-remote-prompt-limit)))
                  "no prompt, or one too long")
                 ((stringp options) options)
                 ((not (member pending '(nil :false "dismiss" "queue")))
                  "no known way past the requests the session waits on")
                 ((stringp files) files)
                 ((not (or (memq (plist-get args :run) '(nil :false))
                           (and (stringp (plist-get args :run))
                                (string-match-p drover-remote--id-regexp (plist-get args :run)))))
                  "a run of no known shape")
                 ;; A peer holding no instruction, as a phone, has its lines /handoff replaced here.
                 (t (append (list :text (if (eq (plist-get args :handoff) t)
                                            (progn (require 'drover-remote-handoff)
                                                   (drover-remote-handoff-expand text))
                                          text))
                            (and (stringp pending) (list :pending (intern pending)))
                            (and files (list :files files))
                            (and (stringp (plist-get args :run)) (list :run (plist-get args :run)))
                            ;; The peer's user wrote it: it counts as typed here.
                            (and (eq (plist-get args :user) t) (list :user t))
                            options)))))
      ("options" (drover-remote--check-options args t))
      ("fit-width" (let ((columns (plist-get args :columns)))
                     (if (and (natnump columns) (<= 10 columns 1000))
                         (list :columns columns)
                       "no width, or one of no terminal")))
      ("fork" (let ((title (plist-get args :title)))
                (cond ((memq title '(nil :false)) nil)
                      ((drover-remote--line title) (list :title (drover-remote--line title)))
                      (t "a title of no known shape"))))
      ("answer"
       (let ((request (drover-remote--line (plist-get args :request) 200))
             (decision (plist-get args :decision))
             (answer (plist-get args :answer)))
         (cond
          ((not request) "no request")
          ((plist-get args :dismiss) (list :request request :dismiss t))
          ((member decision '("once" "always" "reject")) (list :request request :decision decision))
          ((vectorp answer)
           (list :request request
                 :answer (delq nil
                               (mapcar (lambda (pair)
                                         (and (vectorp pair) (= (length pair) 2)
                                              (stringp (aref pair 0)) (<= (length (aref pair 0)) 64)
                                              (let ((value (aref pair 1)))
                                                (cond
                                                 ((stringp value) (cons (aref pair 0) (drover-bound-text value 20 4096)))
                                                 ((and (vectorp value) (seq-every-p #'stringp value))
                                                  (cons (aref pair 0)
                                                        (vconcat (mapcar (lambda (text) (drover-bound-text text 20 4096))
                                                                         (seq-take value 50)))))
                                                 ((or (memq value '(t :false)) (drover-remote--number value))
                                                  (cons (aref pair 0) value))))))
                                       (seq-take answer 20)))))
          (t "no answer"))))
      (_ nil))))

(defun drover-remote--on-act (state peer message reply)
  "Perform the action MESSAGE asks for PEER, answering through REPLY, in STATE.
The answer is (:out OUTCOMES), one per session asked, t or a line,
:queued for prompts queued, and :data for what the action returned
\(see `drover-remote--finish-task').  An action whose identifier this
host performs or performed already is answered with its outcome rather
than performed twice."
  (let* ((id (plist-get message :id))
         (action (plist-get message :action))
         (keys (plist-get message :keys))
         (args (drover-remote--check-args action (plist-get message :args)))
         (outcomes (drover-remote--state-outcomes state))
         (known (and (stringp id) (gethash id outcomes))))
    (cond
     ((not (and (stringp id) (string-match-p drover-remote--id-regexp id)))
      (funcall reply nil "no identifier"))
     ((not (member action drover-remote--actions))
      (funcall reply nil (drover-remote--refuse-action peer (drover-bound-line (format "%s" action) 20)
                                                       "unknown action")))
     ((not (and (vectorp keys) (<= 1 (length keys) drover-remote-action-batch)))
      (funcall reply nil "no sessions, or too many"))
     ((not (drover-remote--allows-p (drover-remote--access peer) action))
      (funcall reply nil (drover-remote--refuse-action
                          peer action (format "%s has %s access" (drover-remote--label peer)
                                              (drover-remote--access peer)))))
     ((stringp args) (funcall reply nil (drover-remote--refuse-action peer action args)))
     ((and known (car known))
      ;; An outcome kept by an older drover is its vector alone.
      (funcall reply (if (vectorp (cdr known)) (list :out (cdr known)) (cdr known))))
     (known (setcdr known (cons reply (cdr known))))
     ;; The files a prompt carries are written once, for all its sessions.
     ((and (plist-get args :files)
           (stringp (setq args (drover-remote--args-keeping-files peer id args))))
      (funcall reply nil (drover-remote--refuse-action peer action args)))
     (t
      (drover-remote--begin-outcome state id reply)
      (drover-remote--stat peer :actions-done (length keys))
      ;; Named now: a session deleted has no title once the action is done.
      (drover-remote--note-action
       peer "asked to" action id
       (mapcar (lambda (wire)
                 (let* ((key (drover-remote--key wire))
                        (record (and key (drover-remote--owner-record key action))))
                   (cons key (and record (drover-session-title record) (drover-session-display-title record)))))
               keys))
      (setf (drover-remote--state-tasks state)
            (append (drover-remote--state-tasks state)
                    (list (list :id id :action action :args args
                                :peer (drover-remote--peer-name peer)
                                :keys (vconcat (mapcar #'drover-remote--key keys))
                                :out (make-vector (length keys) nil)
                                :queued (make-vector (length keys) nil)
                                :waits (make-vector (length keys) nil)
                                :data (make-vector (length keys) nil)
                                :facts (make-vector (length keys) nil)
                                :pending (make-vector (length keys) nil)
                                :next 0 :left (length keys)
                                :deadline (+ (float-time) drover-remote-action-timeout)))))
      (drover-remote--run-soon state)))))

(defun drover-remote--begin-outcome (state id reply)
  "Note in STATE that the request ID, a peer's, is being performed for REPLY.
Its outcome is kept once done, for the last `drover-remote-outcomes'
requests, those still being performed kept until done."
  (let ((outcomes (drover-remote--state-outcomes state)))
    (puthash id (list nil reply) outcomes)
    (push id (drover-remote--state-outcome-order state))
    (let ((order (drover-remote--state-outcome-order state)))
      (when (> (length order) drover-remote-outcomes)
        (let ((old (nthcdr drover-remote-outcomes order)))
          (setcdr (nthcdr (1- drover-remote-outcomes) order) nil)
          (dolist (gone old)
            (when (car (gethash gone outcomes))
              (remhash gone outcomes))))))))

(defun drover-remote--queue-prompt (record args peer-name)
  "Queue the prompt ARGS carry for RECORD, when it cannot take it now.
For a peer PEER-NAME sending it, ARGS holding :text and its options.  A
session whose buffer cannot take a prompt now without touching what its
input holds (its backend's :blocker) gets it from this host's queue of
prompts (`drover-schedule'), saved there, once it can take it; never
lost.  A turn running holds nothing back: its front end queues or
steers the prompt, as it does a prompt sent here.  Return (queued .
WHY) when queued, WHY a line telling why it waits and until when, which
the answer to the peer carries (capability \"queued\"); a string saying
why when it must wait but cannot be queued, its conversation not known
yet; nil
when the session takes it now, or drover-schedule is not there."
  (let ((blocker (and (drover-session-buffer record)
                      (functionp (drover-backend-property record :blocker))
                      (drover-with-reporting "remote send"
                        (drover-backend-call record :blocker)))))
    (when (and (stringp blocker) (require 'drover-schedule nil t))
      (let ((blocker (or (drover-bound-line blocker 200) "it is busy")))
        (if (drover-remote--keep-prompt record args peer-name blocker)
            (cons 'queued
                  (format "it cannot take a prompt now (%s): the prompt goes once it can" blocker))
          (format "%s, and its conversation is not known yet to queue the prompt" blocker))))))

(defun drover-remote--keep-prompt (record args peer-name why &optional sent-at)
  "Keep the prompt ARGS carry for RECORD in this host's queue, and return it.
ARGS and PEER-NAME are as for `drover-remote--queue-prompt', WHY a line
telling why it does not go now.  SENT-AT, when it may have gone, is when
it began to be sent: the queue then looks for it in its conversation
first.  It keeps the run the peer named, by which the peer asks for it
\(see `drover-remote-schedule-received').  Return nil when the queue
cannot hold it: the conversation is not known yet, or, with SENT-AT,
nothing reads it."
  (require 'drover-links)
  (require 'drover-schedule)
  (when-let* ((peer (and peer-name (drover-remote--peer peer-name)))
              (conversation (drover-links-conversation record))
              (target (drover-remote--schedule-target record conversation args peer))
              ((or (not sent-at) (drover-schedule--reader target))))
    (prog1 (drover-quietly
             (apply #'drover-schedule-deliver target (plist-get args :text)
                    :origin (format "sent from %s" (drover-remote--label peer))
                    (append (and (plist-get args :run) (list :run (plist-get args :run)))
                            (and sent-at (list :run-at sent-at :uncertain (float-time))))))
      (drover-remote--event peer 'act "queued its prompt for %s: %s"
                            (drover-session-display-title record) why))))

(defun drover-remote--run-soon (state)
  "Perform the actions of STATE's tasks from a timer."
  (unless (drover-remote--state-runner state)
    (setf (drover-remote--state-runner state)
          (run-at-time 0 nil (let ((link (drover-link state)))
                               (lambda ()
                                 (drover-with-reporting "remote actions"
                                   (let ((state (drover-linked link)))
                                     (setf (drover-remote--state-runner state) nil)
                                     (when (eq state (drover-remote--current))
                                       (drover-remote--run state))))))))))

(defun drover-remote--owner-record (key action)
  "Return this host's record of its session KEY for ACTION, or nil.
A session listed, else one of the older or archived sessions fetched,
else drover's own archive; for restoring or deleting, a record of the
backend's own archive is made from KEY, the backends acting by
identifier; for sending a prompt, or the options before it, or reading
its conversation (\"cv\"), an archived session this host sent its peers
\(see `drover-remote--served-archived')."
  (when-let* ((key)
              (backend (car key))
              ((memq backend (drover-backends)))
              ((not (drover-backend-property backend :remote))))
    (or (drover-index-session key)
        (seq-find (lambda (record) (equal (drover-session-key record) key))
                  (append (drover--fetched-sessions 'history) (drover--fetched-sessions 'archived)))
        (and (member action '("send" "options" "cv"))
             (drover-remote--served-archived key))
        (and (member action '("unarchive" "delete"))
             (or (seq-find (lambda (record) (equal (drover-session-key record) key))
                           (let ((drover--archived nil)) (drover-archived-sessions)))
                 (drover-session-create :backend backend :id (cdr key)
                                        :archived (and (equal action "unarchive") t)))))))

(defun drover-remote--perform (action args record settle)
  "Perform ACTION with ARGS on RECORD, this host's, then call SETTLE.
SETTLE takes t, or nil and a line, or `queued' and a line telling why a
prompt sent waits, queued; for a prompt, a third argument, non-nil when
RECORD waited on a request of the user's as it went, which the prompt
then waits behind; for an action returning something, as a fork its
key, a fourth argument, what goes to the peer as the session's :data;
for a failure, a fifth, \"unsent\" when nothing was sent for sure, or
\"refused\" when nothing ever will.  Nothing shows a window nor asks."
  (cl-flet ((then () (funcall settle t))
            (done (data) (funcall settle t nil nil data))
            (else (message) (funcall settle nil (or (drover-bound-line (format "%s" message)) "refused"))))
    (pcase action
      ((or "interrupt" "mark-seen" "dismiss")
       (let ((operation (intern (concat ":" action))))
         (if (drover-supports-p record operation)
             (drover--call-confirming record operation #'then #'else)
           (else (format "cannot %s it" action)))))
      ("archive"
       (if (drover-session-archived-p record)
           (then)
         (drover--archive-step record (lambda (ok &optional value)
                                        (if (not ok)
                                            (else value)
                                          (drover--archive-finish record value)
                                          (then))))))
      ("unarchive"
       (if (not (drover-session-archived-p record))
           (then)
         (drover--unarchive-step record (lambda (ok &optional value) (if ok (then) (else value))))))
      ("delete" (drover--delete-step record (lambda (ok &optional value) (if ok (then) (else value)))))
      ("rename" (drover-backend-call record :rename (plist-get args :title)) (then))
      ("notify" (drover-set-notify record (plist-get args :on)) (then))
      ("background-work" (drover-set-background-work record (plist-get args :on)) (then))
      ("stall-watch" (drover-set-stall-watch record (plist-get args :on)) (then))
      ("send"
       (if (and (eq (plist-get args :pending) 'dismiss) (drover-pending-p record))
           ;; The requests go first, so that the prompt does not wait behind them.
           (drover-dismiss-requests record
                                    (lambda () (drover-remote--perform-send args record settle nil))
                                    #'else)
         ;; Read before sending: the prompt goes behind the request.
         (drover-remote--perform-send args record settle (drover-pending-p record))))
      ("wrap-up"
       (condition-case err
           (progn (drover-wrap-up-session record drover-remote--acting-peer)
                  (then))
         (error (else (drover-error-message err)))))
      ("work-through"
       (condition-case err
           (progn (require 'drover-remote-schedule)
                  (done (vconcat (drover-remote-schedule-work-through record drover-remote--acting-peer))))
         (error (else (drover-error-message err)))))
      ("options"
       (if (not (drover-supports-p record :apply-options))
           (funcall settle nil "its options are set on its host" nil nil "refused")
         (let ((began (float-time)))
           (drover-remote--apply-options record args
                                         (lambda (ok &optional message)
                                           (if ok (then)
                                             (funcall settle nil (or (drover-bound-line message) "refused") nil nil
                                                      (drover-remote--options-fact message began))))))))
      ("fork"
       (if-let* ((why (drover-fork-refusal record)))
           (else why)
         (drover-backend-call
          record :fork-hidden
          (lambda (fork)
            (condition-case err
                (let ((key (drover-session-key fork)))
                  (when-let* ((title (plist-get args :title))
                              ((drover-supports-p fork :rename)))
                    (drover-backend-call fork :rename title))
                  (if-let* ((id (drover-remote--wire-id (cdr key))))
                      (done (vector (symbol-name (car key)) id))
                    (else "it forked, but the fork's key cannot go to another host")))
              (error (else (drover-error-message err)))))
          #'else)))
      ("compact"
       (if (not (drover-supports-p record :compact))
           (else "it compacts no conversation for another host")
         (save-window-excursion
           (drover-backend-call record :compact))
         (then)))
      ("fit-width"
       (if (not (drover-supports-p record :fit-width))
           (else "its terminal keeps no width of its own")
         (condition-case err
             (progn (drover-backend-call record :fit-width (plist-get args :columns))
                    (then))
           (error (else (drover-error-message err))))))
      ("withdraw"
       (if (not (drover-supports-p record :withdraw-pending))
           (else "its front end takes back no prompt for another host")
         (drover-backend-call record :withdraw-pending
                              (lambda (texts)
                                (let ((texts (mapcar #'substring-no-properties (seq-filter #'stringp texts))))
                                  (done (and texts (string-join texts "\n\n")))))
                              #'else)))
      ("summarize"
       (if-let* ((why (if (featurep 'drover-summary)
                          (drover-summary-refusal record t)
                        "it summarizes no session")))
           (else why)
         (drover-summarize (list record) t)
         (then)))
      ("answer"
       (if (not (and (drover-supports-p record :answer)))
           (else "its requests are answered on its host")
         (drover-backend-call record :answer (plist-get args :request)
                              (cond ((plist-get args :dismiss) (list :dismiss t))
                                    ((plist-get args :decision) (list :decision (plist-get args :decision)))
                                    (t (list :answer (plist-get args :answer))))
                              #'then #'else)))
      (_ (else "unknown action")))))

(defun drover-remote--options-fact (message began)
  "Return the fact of the failure MESSAGE of options applied since BEGAN.
As `drover-remote--perform' tells it: \"unsent\" when they were not
refused but lost, as MESSAGE's text property `drover-failure' or the
time they took tells (see `drover-schedule--switch-outcome')."
  (if (or (and (stringp message) (not (string-empty-p message))
               (memq (get-text-property 0 'drover-failure message) '(unsent lost)))
          (>= (- (float-time) began) drover-step-timeout))
      "unsent"
    "refused"))

(defun drover-remote--perform-send (args record settle waits)
  "Submit the prompt ARGS carry to RECORD, this host's, then call SETTLE.
As `drover-remote--perform' sends one, SETTLE told WAITS, non-nil when
the prompt goes while RECORD waits on a request of the user's, which it
then waits behind.  Its options apply first; a session that cannot take
it now has it queued (see `drover-remote--queue-prompt'), and one that
cannot apply is told in place of sending.  A prompt that did not go, for
a cause that may pass, or may have gone, is queued too: the queue sends
it again once it knows it did not go (see `drover-schedule--settle').
A prompt the peer's user wrote (:user) counts as typed here (see
`drover-note-user-prompt'), as it goes or is queued: what it did, such
as the drafts it approved, goes back to the peer as the session's data."
  (cl-flet ((else (message &optional fact)
              (funcall settle nil (or (drover-bound-line (format "%s" message)) "refused") nil nil fact))
            (users () (and (plist-get args :user)
                           (drover-remote--user-prompt-data
                            (drover-note-user-prompt (drover--conversation-key record) (plist-get args :text))))))
    (let* ((options (or (plist-get args :agent) (plist-get args :model) (plist-get args :variant)))
           (data nil)
           (sent (lambda (&rest _) (funcall settle t nil waits data)))
           (closed (and (drover-session-archived-p record)
                        (not (drover-archived-takes-prompt-p record :submit))))
           ;; Its files go as its backend's attachments, or named in the text.
           (prompt (drover-remote--prompt-of record (plist-get args :text) (plist-get args :paths)))
           (kept (append (list :text (car (drover-remote--prompt-of record (plist-get args :text)
                                                                    (plist-get args :paths) t)))
                         args))
           (peer-name drover-remote--acting-peer)
           (still drover-remote--acting-still)
           (began (float-time))
           ;; Its turn running, the prompt waits for it to end, in this
           ;; host's queue of prompts, saved: never typed over a turn nor lost.
           (queued (and (drover-supports-p record :submit) (not closed)
                        (drover-remote--queue-prompt record kept peer-name)))
           (failed (lambda (message &optional fact &rest _)
                     (cond
                      ((eq fact 'refused) (else message "refused"))
                      ;; Past its deadline, the peer was told it failed, and decides.
                      ((and (funcall still)
                            ;; Looked for as sent: files its front end attached are not in its text.
                            (or fact (null (cdr prompt)))
                            (drover-remote--keep-prompt record kept peer-name message (and (not fact) began)))
                       (funcall settle 'queued
                                (format (if fact "it did not go (%s): it goes again once it can"
                                          "it may have gone (%s): it goes again unless its conversation got it")
                                        (drover-bound-line (format "%s" message) 200))
                                waits data))
                      (t (else message (and fact "unsent"))))))
           (submit (lambda ()
                     (if-let* ((why (condition-case err
                                        (progn (drover-unarchive-to-send record) nil)
                                      (user-error (drover-error-message err)))))
                         (else why "refused")
                       (apply #'drover-backend-call record :submit
                              (if-let* ((run (plist-get args :run)))
                                  (propertize (car prompt) 'drover-run run)
                                (car prompt))
                              sent failed
                              (and (cdr prompt) (list (cdr prompt))))))))
      (cond
       ((not (drover-supports-p record :submit))
        (else "it takes no prompt from another host" "unsent"))
       (closed (else "it is archived, and its front end takes no prompt without its buffer" "unsent"))
       ((stringp queued) (else queued "unsent"))
       (queued
        (setq data (users))
        (funcall settle 'queued (cdr queued) waits data))
       ((not options)
        (setq data (users))
        (funcall submit))
       ;; Its options first, as the prompt applies them before sending; one
       ;; that does not apply keeps the prompt from going.
       (t
        (drover-remote--apply-options record args
                                      (lambda (ok &optional message)
                                        (if (not ok) (else message (drover-remote--options-fact message began))
                                          (setq data (users))
                                          (funcall submit)))))))))

(defun drover-remote--user-prompt-data (done)
  "Return what a prompt of the peer's user did here, DONE, as it travels, or nil.
DONE is as `drover-note-user-prompt' returns it: the drafts the prompt
approved and those it named without approving them, by number, and
which of them are plans."
  (let ((approved (plist-get done :approved))
        (nearly (plist-get done :nearly)))
    (when (or approved nearly)
      (append (list :approved (vconcat approved) :nearly (vconcat nearly))
              (and (plist-get done :plans) (list :plans (vconcat (plist-get done :plans))))))))

(defun drover-remote--run (state)
  "Perform for a slice the actions of STATE's tasks, and come back for the rest.
Operations whose backends answer later are `drover-bulk-requests' in
flight at most, the next sent as answers come; a task is answered once
all its sessions settled, or failed past its deadline."
  (let ((deadline (+ (float-time) drover-remote-send-slice))
        (link (drover-link state)))
    (catch 'done
      (dolist (task (copy-sequence (drover-remote--state-tasks state)))
        (when (> (float-time) (plist-get task :deadline))
          (dotimes (index (length (plist-get task :out)))
            (when (aref (plist-get task :pending) index)
              (aset (plist-get task :pending) index nil)
              (cl-decf (drover-remote--state-flight state)))
            (unless (aref (plist-get task :out) index)
              (aset (plist-get task :out) index "its backend did not answer in time")))
          (plist-put task :left 0)
          (plist-put task :next (length (plist-get task :keys))))
        (while (and (< (plist-get task :next) (length (plist-get task :keys)))
                    (< (drover-remote--state-flight state) (max 1 drover-bulk-requests)))
          (when (> (float-time) deadline)
            (throw 'done nil))
          (let* ((index (plist-get task :next))
                 (key (aref (plist-get task :keys) index))
                 (record (drover-remote--owner-record key (plist-get task :action))))
            (plist-put task :next (1+ index))
            (cl-incf (drover-remote--state-flight state))
            (aset (plist-get task :pending) index t)
            (let ((settle (lambda (ok &optional message waits data fact)
                            (when (aref (plist-get task :pending) index)
                              (aset (plist-get task :pending) index nil)
                              (let ((state (drover-linked link)))
                                (cl-decf (drover-remote--state-flight state))
                                (unless (aref (plist-get task :out) index)
                                  (aset (plist-get task :out) index (if ok t (or message "failed")))
                                  (when-let* (((eq ok 'queued))
                                              (queued (plist-get task :queued)))
                                    (aset queued index (or message "queued")))
                                  (when-let* (((and ok waits))
                                              (told (plist-get task :waits)))
                                    (aset told index t))
                                  (when-let* (((and ok data))
                                              (returned (plist-get task :data)))
                                    (aset returned index data))
                                  (when-let* (((and (not ok) fact))
                                              (facts (plist-get task :facts)))
                                    (aset facts index fact))
                                  (plist-put task :left (1- (plist-get task :left))))
                                (when (eq state (drover-remote--current))
                                  (drover-remote--run-soon state)))))))
              (if (not record)
                  (funcall settle nil "no such session here" nil nil "unsent")
                (condition-case err
                    (let ((drover-remote--acting-peer (plist-get task :peer))
                          (drover-remote--acting-still (lambda () (aref (plist-get task :pending) index))))
                      (drover-quietly
                        (drover-remote--perform (plist-get task :action) (plist-get task :args) record settle)))
                  (error (funcall settle nil (drover-error-message err))))))))
        (when (<= (plist-get task :left) 0)
          (drover-remote--finish-task state task))))
    ;; Back at once only when the slice ran out, a request free to go:
    ;; with all in flight, each answer brings the runner back.  A timer
    ;; due again and again keeps Emacs from reading any process, the
    ;; very answers awaited among them (see `wait_reading_process_output').
    (when (and (< (drover-remote--state-flight state) (max 1 drover-bulk-requests))
               (seq-some (lambda (task) (< (plist-get task :next) (length (plist-get task :keys))))
                         (drover-remote--state-tasks state)))
      (drover-remote--run-soon state))
    ;; Answers late fail at their deadline.
    (when (and (drover-remote--state-tasks state) (not (drover-remote--state-watch state)))
      (setf (drover-remote--state-watch state)
            (run-at-time (max 0.1 (- (apply #'min (mapcar (lambda (task) (plist-get task :deadline))
                                                          (drover-remote--state-tasks state)))
                                     (float-time)))
                         nil (lambda ()
                               (drover-with-reporting "remote actions"
                                 (let ((state (drover-linked link)))
                                   (setf (drover-remote--state-watch state) nil)
                                   (when (and (eq state (drover-remote--current))
                                              (drover-remote--state-tasks state))
                                     (drover-remote--run state))))))))))

(defun drover-remote--apply-options (record args settle)
  "Apply the options ARGS carry to RECORD, this host's, then call SETTLE.
ARGS hold :agent, :model, (PROVIDER . ID), and :variant.  Explicit
choices are validated against the owner's offerings.  SETTLE takes t,
or nil and a line telling why a choice could not apply,
once its backend applied them; nothing shows a window nor asks."
  (let* ((engine (drover-session-engine record))
         (asked (plist-get args :model))
         (model (and asked engine (drover-remote--told-model engine (car asked) (cdr asked))))
         (runs (or (null model) (drover-model-id-for model engine)))
         (settled nil))
    (cl-flet ((settle (ok &optional message)
                (unless settled
                  (setq settled t)
                  (funcall settle ok message))))
      (if (not (drover-supports-p record :apply-options))
          (settle nil "its options are set on its host")
        (condition-case err
            (save-window-excursion
              (drover-quietly
                (require 'drover-prompt)
                (drover-backend-call
                 record :apply-options
                 (drover-prompt-options-for record
                                            (list :agent (plist-get args :agent) :model model
                                                  :variant (plist-get args :variant)))
                 ;; Its word that they apply is enough: what :options tells may
                 ;; be the last turn's, as a Claude terminal's transcript does.
                 (lambda ()
                   (drover-with-reporting "remote options"
                     (if (and asked (not runs))
                         (settle nil (format "%s cannot run %s" engine (cdr asked)))
                       (settle t))))
                 (lambda (reason) (settle nil reason)))))
          (error (settle nil (drover-error-message err))))))))

(defun drover-remote--on-opts (peer key reply)
  "Tell PEER, through REPLY, what session KEY runs and what it may run instead.
Its agent, model and variant now, which of them it may change, and its
engine's agents, models and defaults in its directory, as `catalogs'
tells them."
  (let ((record (drover-remote--owner-record key "options")))
    (cond
     ((not (drover-remote--allows-p (drover-remote--access peer) "options"))
      (funcall reply nil (drover-remote--refuse-action peer "read options"
                                                       (format "%s has %s access" (drover-remote--label peer)
                                                               (drover-remote--access peer)))))
     ((not record) (funcall reply nil "no such session here"))
     ((not (drover-session-engine record)) (funcall reply nil "its engine is not known"))
     (t
      (let* ((engine (drover-session-engine record))
             (directory (or (drover-session-directory record) (expand-file-name "~/")))
             (now (and (drover-supports-p record :options)
                       (drover-with-reporting "remote options" (drover-backend-call record :options))))
             (settable (drover-remote--settable record))
             (model (plist-get now :model))
             (variant (plist-get now :variant)))
        (drover-remote--engine-defaults
         (list engine) directory
         (lambda (answers)
           (funcall reply
                    (list :e (symbol-name engine)
                          :d directory
                          :cur (list :a (or (drover-remote--plain (drover-session-agent record)) :false)
                                     :m (if (drover-model-p model) (drover-remote--tell-model engine model) :false)
                                     :v (if (and variant (symbolp variant)) (symbol-name variant) :false))
                          :set (vconcat (delq nil (mapcar (lambda (option)
                                                            (and (memq option '(:agent :model :variant))
                                                                 (substring (symbol-name option) 1)))
                                                          settable)))
                          :cat (drover-with-reporting "remote options"
                                 (drover-remote--engine-catalog engine directory
                                                                (cdr (assq engine answers)))))))))))))

(defvar drover-remote-conversation-functions nil
  "Functions called with a peer and a `cvd' or `cve' message it sent.
A view of a conversation of the peer it follows (request `cvs') takes
its entries there, as they are appended, and its end.")

(defconst drover-remote-cv-streams 4
  "Conversations at most one connection follows: a fifth stops the oldest.")

(defconst drover-remote-cv-streams-total 16
  "Conversations at most this host follows for its peers.")

(defconst drover-remote-cv-piece (* 256 1024)
  "Bytes at most of the entries of one message of a conversation followed.")

(defvar drover-remote--cv-streams (make-hash-table :test #'eq :weakness 'key)
  "Conversations followed for peers, by connection.
Each value is a list of (ID . STOP), newest first.")

(defun drover-remote--on-cv (connection key message reply)
  "Answer through REPLY a page of what was said in session KEY, as MESSAGE asks.
MESSAGE's :before, the start of the first line of a page told before,
and :n, how many entries.  A session whose engine records nothing
drover reads answers an error beginning with \"none:\".  The reading
stops once nobody on CONNECTION waits for it (see
`drover-remote--read-for')."
  (require 'drover-conversation)
  (let ((record (and key (drover-remote--owner-record key "cv")))
        (before (plist-get message :before))
        (count (plist-get message :n)))
    (cond
     ((not record) (funcall reply nil "no such session here"))
     ((not (drover-conversation-readable-p record))
      (funcall reply nil "none: its engine records nothing drover reads"))
     (t
      (drover-remote--read-for
       connection message
       (lambda (answer)
         (drover-conversation-page
          record (and (natnump before) before) (and (natnump count) count)
          (lambda (page)
            (if-let* ((failure (plist-get page :failure)))
                (funcall answer nil (concat "none: " (drover-bound-line failure)))
              (funcall answer (append page (list :eng (symbol-name (drover-session-engine record)))))))))
       reply)))))

(defun drover-remote--cv-send (connection id entries to)
  "Send CONNECTION's peer ENTRIES of the conversation it follows as ID, up to TO.
In pieces of `drover-remote-cv-piece' bytes at most, the last telling
TO, where the next line begins."
  (let ((piece nil) (bytes 0))
    (cl-flet ((flush (last)
                (when (or piece last)
                  (drover-remote--send connection
                                       (list :t "cvd" :id id :e (vconcat (nreverse piece))
                                             :to (if last to :false)))
                  (setq piece nil bytes 0))))
      (dolist (entry entries)
        (let ((size (length (json-serialize entry :null-object nil :false-object :false))))
          (when (and piece (> (+ bytes size) drover-remote-cv-piece))
            (flush nil))
          (push entry piece)
          (setq bytes (+ bytes size))))
      (flush t))))

(defun drover-remote--on-cvs (peer connection key message reply)
  "Follow session KEY's conversation for PEER on CONNECTION, as MESSAGE asks.
MESSAGE's :id names the stream, :from is where the lines to send begin,
:g the generation of the file a page told.  REPLY answers at once; the
entries appended come in `cvd' messages, and the stream's end in `cve',
as when the file is replaced."
  (require 'drover-conversation)
  (let* ((id (plist-get message :id))
         (from (plist-get message :from))
         (generation (plist-get message :g))
         (record (and key (drover-remote--owner-record key "cv")))
         (streams (gethash connection drover-remote--cv-streams))
         (total (apply #'+ (mapcar #'length (hash-table-values drover-remote--cv-streams)))))
    (cond
     ((not (and (stringp id) (string-match-p drover-remote--id-regexp id)))
      (funcall reply nil "no identifier"))
     ((not (natnump from)) (funcall reply nil "no offset"))
     ((not record) (funcall reply nil "no such session here"))
     ((not (drover-conversation-readable-p record))
      (funcall reply nil "none: its engine records nothing drover reads"))
     ((and (>= total drover-remote-cv-streams-total) (null streams))
      (funcall reply nil (drover-remote--refuse-action peer "follow a conversation" "this host follows as many as it may")))
     (t
      (when (>= (length streams) drover-remote-cv-streams)
        (drover-remote--cv-stop connection (car (car (last streams))) "a newer one is followed"))
      (let* ((link (drover-link connection))
             (stop (drover-conversation-follow
                    record from (and (stringp generation) generation)
                    (lambda (event)
                      (drover-with-reporting "remote conversation"
                        (let ((connection (drover-linked link)))
                          (when (and connection (spyglass-connection-live-p connection))
                            (if-let* ((why (plist-get event :reset)))
                                (progn
                                  (drover-remote--cv-forget connection id)
                                  (drover-remote--send connection (list :t "cve" :id id :why why :reset t)))
                              (drover-remote--cv-send connection id (plist-get event :entries)
                                                      (plist-get event :to))))))))))
        (puthash connection (cons (cons id stop) (gethash connection drover-remote--cv-streams))
                 drover-remote--cv-streams)
        (funcall reply (list :ok t :sz (or (file-attribute-size
                                            (file-attributes (or (drover-conversation-file record) "")))
                                           0))))))))

(defun drover-remote--cv-forget (connection id)
  "Forget the stream ID of CONNECTION, without stopping it."
  (puthash connection (assoc-delete-all id (gethash connection drover-remote--cv-streams))
           drover-remote--cv-streams))

(defun drover-remote--cv-stop (connection id why)
  "Stop following the conversation ID for CONNECTION's peer; tell it WHY, if any."
  (when-let* ((entry (assoc id (gethash connection drover-remote--cv-streams))))
    (drover-remote--cv-forget connection id)
    (funcall (cdr entry))
    (when (and why (spyglass-connection-live-p connection))
      (drover-remote--send connection (list :t "cve" :id id :why why :reset :false)))))

(defun drover-remote--cv-drop (connection)
  "Stop following the conversations of CONNECTION, whose stream ended."
  (dolist (entry (gethash connection drover-remote--cv-streams))
    (funcall (cdr entry)))
  (remhash connection drover-remote--cv-streams))

(defvar drover-remote-jobs-functions nil
  "Functions called with a peer and a `jobs' message it sent.
A view of the peer's queue of scheduled prompts it follows (request
`jobs' with :follow) takes them there as they change.")

(defun drover-remote--schedule-target (record conversation options peer &optional by)
  "Return where a prompt PEER schedules for RECORD goes, for `drover-schedule'.
CONVERSATION is RECORD's (see `drover-links-conversation'); OPTIONS hold
:agent, :model, (PROVIDER . ID), and :variant, as a peer tells them;
BY, who asked on PEER, such as an agent, or nil.  The prompt resumes
the session in no window when it has none."
  (let* ((engine (drover-session-engine record))
         (asked (plist-get options :model))
         (model (and asked engine (drover-remote--told-model engine (car asked) (cdr asked)))))
    (list :link (drover-links-link conversation)
          :backend (drover-session-backend record)
          :directory (or (drover-session-directory record) (expand-file-name "~/"))
          :title (or (drover-session-title record) (format "%s" (cdr (drover-session-id record))))
          :options (and (or (plist-get options :agent) model (plist-get options :variant))
                        (list :agent (plist-get options :agent) :model model
                              :variant (and model (plist-get options :variant))))
          :by (if by
                  (format "%s on %s" by (drover-remote--peer-name peer))
                (drover-remote--peer-name peer))
          :hidden t)))

(defconst drover-remote-dirs-limit 300
  "Directories at most a host tells a peer its sessions ran in.")

(defun drover-remote--on-dirs (peer message reply)
  "Tell PEER, through REPLY, the directories this host's sessions ran in.
Newest first, MESSAGE's :n at most, with their projects, when a session
ran there last and how many: the directories of its sessions listed,
of the older and archived ones fetched, and the projects project.el
knows.  No file names, nothing of what they hold."
  (if-let* ((why (drover-remote--new-allowed peer "list directories")))
      (funcall reply nil why)
    (let ((limit (min drover-remote-dirs-limit (or (drover-remote--count (plist-get message :n))
                                                   drover-remote-dirs-limit)))
          (table (make-hash-table :test #'equal)))
      (dolist (record (append (drover-index-sessions)
                              (drover--fetched-sessions 'history) (drover--fetched-sessions 'archived)))
        (when-let* (((drover-remote--local-p record))
                    (directory (drover-session-directory record))
                    ((stringp directory))
                    ((file-name-absolute-p directory)))
          (let* ((key (file-name-as-directory directory))
                 (entry (gethash key table))
                 (time (or (drover-session-updated record) (drover-session-created record) 0)))
            (puthash key (list (or (car entry) (drover-session-project record))
                               (max (or (cadr entry) 0) time)
                               (1+ (or (caddr entry) 0)))
                     table))))
      (when (and (featurep 'project) (fboundp 'project-known-project-roots))
        (dolist (root (seq-take (ignore-errors (project-known-project-roots)) 1000))
          (when (and (stringp root) (file-name-absolute-p (expand-file-name root)))
            (let ((key (file-name-as-directory (expand-file-name root))))
              (unless (gethash key table)
                (puthash key (list nil 0 0) table))))))
      (funcall reply
               (list :dirs
                     (vconcat
                      (mapcar (pcase-lambda (`(,directory ,project ,time ,count))
                                (list :d (drover-remote--plain directory)
                                      :n (or (drover-remote--plain (and (stringp project) project))
                                             (file-name-nondirectory (directory-file-name directory)))
                                      :t (or (drover-remote--number time) 0)
                                      :c count))
                              (seq-take (sort (mapcar (lambda (key) (cons key (gethash key table)))
                                                      (hash-table-keys table))
                                              (lambda (a b) (> (nth 2 a) (nth 2 b))))
                                        limit))))))))

(defun drover-remote--finish-task (state task)
  "Answer TASK, done, to whoever asked it, and keep its outcome in STATE.
The answer is (:out OUTCOMES), and :queued, a line or false by session,
when a prompt sent waits in this host's queue rather than went in,
:waits, true or false by session, when a prompt went while its session
waited on a request of the user's, :data, what the action returned or
false by session, when it returned something, and :fact, by session,
what a failure is sure of, or false.  With them, the run of the
scheduled prompt it sent (:run), by which the peer asks for it later."
  (setf (drover-remote--state-tasks state) (delq task (drover-remote--state-tasks state)))
  (let* ((out (vconcat (mapcar (lambda (outcome) (or outcome "failed")) (plist-get task :out))))
         (queued (plist-get task :queued))
         (waits (plist-get task :waits))
         (data (plist-get task :data))
         (facts (plist-get task :facts))
         (answer (append (list :out out)
                         (when-let* ((run (plist-get (plist-get task :args) :run)))
                           (list :run run))
                         (and (vectorp facts) (seq-some #'identity facts)
                              (list :fact (vconcat (mapcar (lambda (fact) (or fact :false)) facts))))
                         (and (vectorp queued) (seq-some #'identity queued)
                              (list :queued (vconcat (mapcar (lambda (why) (or why :false)) queued))))
                         (and (vectorp waits) (seq-some #'identity waits)
                              (list :waits (vconcat (mapcar (lambda (waited) (if waited t :false)) waits))))
                         (and (vectorp data) (seq-some #'identity data)
                              (list :data (vconcat (mapcar (lambda (value) (or value :false)) data))))))
         (entry (gethash (plist-get task :id) (drover-remote--state-outcomes state)))
         (replies (cdr entry)))
    (drover-remote--note-failures (drover-remote--peer (plist-get task :peer)) "did not"
                                  (plist-get task :action) (plist-get task :id)
                                  (mapcar #'drover-remote--session-name (plist-get task :keys))
                                  (append out nil))
    (puthash (plist-get task :id) (cons t answer) (drover-remote--state-outcomes state))
    (dolist (reply replies)
      (drover-with-reporting "remote actions"
        (funcall reply answer)))))

(defun drover-remote--on-requests (peer key reply)
  "Answer through REPLY what the pending requests of session KEY ask, for PEER."
  (let ((record (drover-remote--owner-record key "answer")))
    (cond
     ((not (drover-remote--allows-p (drover-remote--access peer) "answer"))
      (funcall reply nil (drover-remote--refuse-action peer "answer"
                                                       (format "%s has %s access" (drover-remote--label peer)
                                                               (drover-remote--access peer)))))
     ((not record) (funcall reply nil "no such session here"))
     ((not (drover-supports-p record :requests)) (funcall reply nil "its requests are answered on its host"))
     (t (drover-backend-call record :requests
                             (lambda (requests)
                               (drover-with-reporting "remote requests"
                                 (if (eq (car-safe requests) :failure)
                                     (funcall reply nil (drover-bound-line (format "%s" (cadr requests))))
                                   (funcall reply (list :requests (drover-remote--encode-requests requests)))))))))))

;;;; Sharing terminals with peers

(defun drover-remote--mirrors-p ()
  "Return non-nil when spyglass shares terminals with some peers only.
Its shares for some peers and delays of a connection's own came
together: drover mirrors terminals only with them."
  (and (fboundp 'spyglass-connection-next-attempt) (fboundp 'spyglass-share)))

(defun drover-remote--terminal (record)
  "Return the terminal or shell of RECORD's conversation, as (BUFFER . KIND).
KIND is \"shell\" for a comint buffer, as agent-shell's, \"terminal\"
otherwise.  The buffer is RECORD's, or that of another record of its
conversation, as the terminal of a front end resuming a conversation an
engine records; only of a backend whose buffers run their agents
\(:runs-in-buffer): an OpenCode session's buffer shows a service's
session, which a mirror would not serve.  Nil when none."
  (let* ((engine-key (drover-session-engine-key record))
         (others (and engine-key
                      (delq nil (mapcar #'drover-index-session
                                        (gethash engine-key (drover--index-engines (drover-index))))))))
    (seq-some (lambda (candidate)
                (when-let* (((drover-backend-property candidate :runs-in-buffer))
                            (buffer (drover-session-buffer candidate)))
                  (cons buffer (if (with-current-buffer buffer (derived-mode-p 'comint-mode))
                                   "shell" "terminal"))))
              (cons record others))))

(defun drover-remote--resumable-p (record)
  "Return non-nil when RECORD's conversation may be resumed here in a front end.
A conversation an engine records, Claude Code's or Codex's, which a
front end resumes as opening it here does; not one archived."
  (when-let* ((engine (drover-session-engine record)))
    (and (drover-session-engine-id record)
         (not (drover-session-archived-p record))
         (drover-supports-p record :open)
         (or (drover-resumer-front-ends engine)
             (seq-some (lambda (entry) (memq engine (cddr entry))) drover--front-end-backends))
         t)))

(defun drover-remote--share-id (key)
  "Return the identifier this host shares the terminal of session KEY under."
  (format "%s%s/%s" drover-remote--share-prefix (car key) (cdr key)))

(defun drover-remote--share-viewer (id connection)
  "Return the name of CONNECTION's peer, when it asked to mirror the share ID.
The peer is known by the connection it asked on, which keeps its
streams, or by its greeting there: spyglass's mirrors, resuming as a
stream comes back, ask before the peers greet each other again."
  (when-let* ((state (drover-remote--current))
              (entry (gethash id (drover-remote--state-shares state))))
    (or (cdr (seq-find (lambda (viewer) (eq (drover-linked (car viewer)) connection))
                       (plist-get entry :viewers)))
        (when-let* ((peer (drover-remote--peer-of state connection))
                    ((rassoc (drover-remote--peer-name peer) (plist-get entry :viewers))))
          (drover-remote--peer-name peer)))))

(defun drover-remote--share-visible-p (id connection)
  "Return non-nil when CONNECTION's peer may see and open the share ID.
A peer that asked for it, by its connection or its greeting there (see
`drover-remote--share-viewer'), or, for a share a remote layer before
this one made, the Emacs instances that mirrored it then, which open it
again as their streams come back, before greeting this layer."
  (or (drover-remote--share-viewer id connection)
      (when-let* ((state (drover-remote--current))
                  (entry (gethash id (drover-remote--state-shares state)))
                  (instance (ignore-errors (spyglass-connection-peer-id connection))))
        (member instance (plist-get entry :instances)))))

(defun drover-remote--share-instances (share)
  "Return the instances of the Emacs subscribed to SHARE, connected or not.
From the keys of its subscriptions, INSTANCE/ID."
  (delete-dups (mapcar (lambda (key) (if (string-match "/[^/]*\\'" key) (substring key 0 (match-beginning 0)) key))
                       (spyglass-share-viewers share))))

(defun drover-remote--adopt-shares (state)
  "Have STATE, a remote layer made anew, keep the terminals shared before it.
Their buffers live and their viewers subscribed, as a remote layer
restarting or reloading leaves them: each is shared on as this layer
shares, visible to the instances mirroring it, whose access applies
once they greet it, and unshared as this layer unshares; a share of a
buffer gone is dropped."
  (when (fboundp 'spyglass-shares)
    (dolist (share (spyglass-shares))
      (let ((id (spyglass-share-id share)))
        (when (string-prefix-p drover-remote--share-prefix id)
          (let* ((rest (substring id (length drover-remote--share-prefix)))
                 (slash (string-search "/" rest))
                 (backend (and slash (drover-remote--symbol (substring rest 0 slash))))
                 (key (and backend (cons backend (substring rest (1+ slash)))))
                 (buffer (spyglass-share-buffer share)))
            (if (not (and key (buffer-live-p buffer)))
                (spyglass-unshare share)
              (puthash id (list :buffer buffer :key key
                                :title (when-let* ((record (drover-index-session key)))
                                         (drover-remote--plain (drover-session-display-title record)))
                                :viewers nil
                                :instances (drover-remote--share-instances share))
                       (drover-remote--state-shares state))
              (drover-remote--reshare buffer id)
              (unless (spyglass-share-viewers share)
                (drover-remote--unshare-later state id)))))))))

(defun drover-remote--reshare (buffer id)
  "Share BUFFER under ID as this remote layer shares terminals with peers."
  (spyglass-share buffer :id id
                  :peers (lambda (connection) (and (drover-remote--share-visible-p id connection) t))
                  :read-only (lambda (connection) (drover-remote--share-refuses-p id connection))
                  :input #'drover-remote--share-input
                  :size-policy 'owner)
  (when (with-current-buffer buffer (derived-mode-p 'comint-mode))
    (drover-remote--shell-keys buffer)))

(defun drover-remote--share-refuses-p (id connection)
  "Return non-nil when the share ID takes no input from CONNECTION's peer.
A peer of `read' access watches; `act' and `full' type, as configured
now.  A peer an earlier remote layer shared it with is known once it
greeted this one."
  (let* ((name (or (drover-remote--share-viewer id connection)
                   (when-let* (((drover-remote--share-visible-p id connection))
                               (state (drover-remote--current))
                               (peer (drover-remote--peer-of state connection)))
                     (drover-remote--peer-name peer))))
         (peer (and name (drover-remote--peer name))))
    (not (and peer (drover-remote--allows-p (drover-remote--access peer) "type")))))

(defun drover-remote--share (state peer connection key buffer)
  "Share BUFFER, the terminal of this host's session KEY, with PEER on CONNECTION.
STATE is the remote layer's.  Return the share's identifier.  The share
is visible to the peers that asked alone, takes their input as their
access allows, and is sized by the viewer's window while no window of
this host shows it, else by this host's (spyglass's `owner' policy).
A buffer someone else shared is left as it is."
  (let* ((existing (spyglass-share-of buffer))
         (id (if existing (spyglass-share-id existing) (drover-remote--share-id key)))
         (shares (drover-remote--state-shares state))
         (entry (gethash id shares))
         (name (drover-remote--peer-name peer)))
    (if (and existing (not entry))
        id
      ;; A share of that name left on another buffer is a stale one of drover's.
      (when-let* ((other (seq-find (lambda (share) (equal (spyglass-share-id share) id)) (spyglass-shares)))
                  ((not (eq other existing))))
        (spyglass-unshare other))
      (let ((viewers (seq-remove (lambda (viewer)
                                   (let ((other (drover-linked (car viewer))))
                                     (or (eq other connection)
                                         (eq (spyglass-connection-state other) 'closed))))
                                 (plist-get entry :viewers))))
        (puthash id (list :buffer buffer :key key
                          :title (or (when-let* ((record (drover-index-session key)))
                                       (drover-remote--plain (drover-session-display-title record)))
                                     (plist-get entry :title))
                          :viewers (cons (cons (drover-link connection) name) viewers)
                          :instances (plist-get entry :instances)
                          :timer (plist-get entry :timer))
                 shares)
        (drover-remote--reshare buffer id)
        (unless (spyglass-share-viewers (spyglass-share-of buffer))
          (drover-remote--unshare-later state id))
        id))))

(defconst drover-remote--shell-keys
  '(("RET" . "RET") ("<return>" . "RET") ("M-RET" . "M-RET") ("M-<return>" . "M-RET"))
  "Keys a peer's mirror of a shell sends, and the shell's keys they stand for.
The shell's own command for each runs, as its owner's key would: RET
submits through a front end's own command, such as agent-shell's
`agent-shell-submit', which `comint-send-input' alone does not.  The
arrows up and down recall the input history, as spyglass's comint
input does: the owner's own history keys may be bound to anything else,
as a configuration moving between links binds them.")

(defun drover-remote--shell-keys (buffer)
  "Let peers' mirrors of BUFFER, a shell, run its own commands for its keys.
Its bindings of `drover-remote--shell-keys', as they are now, and the
interrupt a mirror sends, interrupting its session as drover's interrupt
does, without asking (`drover-remote--shell-interrupt'); see
`spyglass-key-commands'."
  (with-current-buffer buffer
    (setq-local spyglass-key-commands
                (cons (cons "C-c" #'drover-remote--shell-interrupt)
                      (delq nil (mapcar (lambda (entry)
                                          (let ((command (save-excursion
                                                           (goto-char (point-max))
                                                           (key-binding (kbd (cdr entry))))))
                                            (and (commandp command) (symbolp command)
                                                 (cons (car entry) command))))
                                        drover-remote--shell-keys))))))

(defun drover-remote--shell-interrupt ()
  "Interrupt the session of the current buffer, a shell, for a peer's mirror.
Through its backend, as drover's interrupt does, without asking; else
through the shell's own command interrupting, comint's by default."
  (let ((session (drover-buffer-session (current-buffer))))
    (if (and session (drover-supports-p session :interrupt))
        (drover--call-confirming session :interrupt #'ignore
                                 (lambda (message)
                                   (drover-message "Could not interrupt %s: %s"
                                                   (drover-session-display-title session) message)))
      (let ((command (key-binding (kbd "C-c C-c"))))
        (if (commandp command)
            (call-interactively command)
          (comint-interrupt-subjob))))))

(defun drover-remote--share-input (kind value)
  "Apply a peer's input of KIND and VALUE in the current buffer, shared with it.
As the buffer's input function, or spyglass's default, applies it, no
window of this host's taken meanwhile.  The peer whose user typed it,
known by the connection it came on (`spyglass-input-connection'), is
`drover-input-peer' meanwhile, and `drover-peer-input-functions' are told
of it first: a turn the input hands the session is told to that peer,
whose mirror is where the user acted, not here."
  (let ((drover-input-peer (drover-remote--input-peer)))
    (when drover-input-peer
      (drover-run-hook-reporting 'drover-peer-input-functions kind value))
    (drover-quietly
      (funcall (or spyglass-input-function #'spyglass-default-input) kind value))))

(defun drover-remote--input-peer ()
  "Return the name of the peer whose input applies to the current buffer, or nil.
The viewer of its share on the connection the input came on."
  (when-let* ((connection (bound-and-true-p spyglass-input-connection))
              (share (spyglass-share-of (current-buffer))))
    (drover-remote--share-viewer (spyglass-share-id share) connection)))

(defun drover-remote--relay-handed-off (name session how)
  "Tell the peer NAME that SESSION, this host's, has its turn, given as HOW.
For `drover-handed-off-relay-function': the peer's user gave it, typing
in its mirror of SESSION's buffer, so that the peer buries its mirror as
it buries a buffer of its own."
  (when-let* ((peer (drover-remote--peer name))
              (connection (drover-remote--peer-connection peer)))
    (drover-remote--event peer 'mirror "handed %s its turn, typed there" (drover-session-display-title session))
    (drover-remote--send connection (list :t "handed"
                                          :key (vector (symbol-name (drover-session-backend session))
                                                       (drover-session-id session))
                                          :how (symbol-name how)))))

(defun drover-remote--on-handed (peer message)
  "Note the handoff PEER tells in MESSAGE, given in a mirror of PEER's session.
The user typed it here, in the mirror, which goes with the session's
buffers here (see `drover-note-handed-off')."
  (when-let* ((key (drover-remote--key (plist-get message :key)))
              (how (pcase (plist-get message :how) ("prompt" 'prompt) ("answer" 'answer)))
              (session (drover-remote--peer-session peer key)))
    (drover-note-handed-off session how 'front-end)))

(defun drover-remote--unsent (buffer text)
  "Tell the peers mirroring BUFFER the TEXT it held unsent as it closes.
For `drover-unsent-functions': a user typing in a mirror typed there,
and finds it in the kill ring there, as archiving here puts it in this
host's."
  (drover-with-reporting "remote unsent"
    (when-let* ((state (drover-remote--current)))
      (maphash (lambda (_id entry)
                 (when (eq (plist-get entry :buffer) buffer)
                   (let ((key (plist-get entry :key))
                         (sent nil))
                     (pcase-dolist (`(,link . ,name) (plist-get entry :viewers))
                       (let ((connection (drover-linked link))
                             (peer (drover-remote--peer name)))
                         (when (and peer connection (not (member name sent))
                                    (spyglass-connection-live-p connection))
                           (push name sent)
                           (drover-remote--send
                            connection
                            (list :t "unsent" :key (vector (symbol-name (car key)) (cdr key))
                                  :title (or (plist-get entry :title) "")
                                  :text (substring-no-properties
                                         text 0 (min (length text) drover-remote-prompt-limit))))))))))
               (drover-remote--state-shares state)))))

(defun drover-remote--on-unsent (peer message)
  "Keep in the kill ring what a buffer of PEER's mirrored here held unsent.
MESSAGE tells it, as that buffer closed there, as archiving closes it."
  (let* ((text (plist-get message :text))
         (key (drover-remote--key (plist-get message :key)))
         (record (and key (drover-remote--peer-session peer key)))
         (title (or (and record (drover-bound-line (drover-session-display-title record) 80))
                    (let ((title (drover-remote--line (plist-get message :title) 80)))
                      (and title (not (string-empty-p title)) title))
                    "its session")))
    (when (and (stringp text) (not (string-blank-p text)))
      (drover-keep-unsent (list (substring text 0 (min (length text) drover-remote-prompt-limit))))
      (drover-remote--event peer 'mirror "kept in the kill ring the unsent input of %s" title)
      (drover-message "%s: the unsent input of %s is in the kill ring" (drover-remote--label peer) title))))

(defun drover-remote--unshare-later (state id)
  "Unshare ID, a terminal STATE shares, once no peer mirrored it for a while.
See `drover-remote-unshare-delay'."
  (when-let* ((entry (gethash id (drover-remote--state-shares state))))
    (when (plist-get entry :timer)
      (cancel-timer (plist-get entry :timer)))
    (puthash id (plist-put (copy-sequence entry) :timer
                           (run-at-time drover-remote-unshare-delay nil
                                        (lambda ()
                                          (drover-with-reporting "remote sharing"
                                            (drover-remote--unshare-idle id)))))
             (drover-remote--state-shares state))))

(defun drover-remote--unshare-idle (id)
  "Unshare ID, a terminal this host shares, unless a peer mirrors it."
  (when-let* ((state (drover-remote--current))
              (entry (gethash id (drover-remote--state-shares state))))
    (puthash id (plist-put (copy-sequence entry) :timer nil) (drover-remote--state-shares state))
    (let* ((buffer (plist-get entry :buffer))
           (share (and (buffer-live-p buffer) (spyglass-share-of buffer))))
      (cond ((not (and share (equal (spyglass-share-id share) id)))
             (remhash id (drover-remote--state-shares state)))
            ((not (spyglass-share-viewers share))
             (spyglass-unshare share))))))

(defun drover-remote--share-event (share event _data)
  "Follow EVENT of SHARE, if this host shares it with peers.
For `spyglass-share-state-functions': a terminal no peer mirrors any
more is unshared a while later, one a peer mirrors again stays."
  (drover-with-reporting "remote sharing"
    (when-let* ((state (drover-remote--current))
                (id (spyglass-share-id share))
                (entry (gethash id (drover-remote--state-shares state))))
      (pcase event
        ('subscribed
         (when (plist-get entry :timer)
           (cancel-timer (plist-get entry :timer))
           (puthash id (plist-put (copy-sequence entry) :timer nil) (drover-remote--state-shares state))))
        ('unsubscribed
         (unless (spyglass-share-viewers share)
           (drover-remote--unshare-later state id)))
        ('unshared
         (when (plist-get entry :timer)
           (cancel-timer (plist-get entry :timer)))
         (when (buffer-live-p (plist-get entry :buffer))
           (with-current-buffer (plist-get entry :buffer)
             (kill-local-variable 'spyglass-key-commands)))
         (remhash id (drover-remote--state-shares state)))))))

(defun drover-remote--unshare-all (&optional state)
  "Unshare the terminals this host shares with peers, STATE's and any left.
Those left are shares of a remote layer made anew without stopping, as
reloading a drover whose structures changed does."
  (when state
    (maphash (lambda (_id entry)
               (when (plist-get entry :timer) (cancel-timer (plist-get entry :timer))))
             (drover-remote--state-shares state)))
  (when (fboundp 'spyglass-shares)
    (dolist (share (spyglass-shares))
      (when (string-prefix-p drover-remote--share-prefix (spyglass-share-id share))
        (spyglass-unshare share)))))

(defun drover-remote--mirror-answer (state peer connection key terminal)
  "Share TERMINAL, (BUFFER . KIND) of session KEY, with PEER on CONNECTION.
STATE is the remote layer's.  Return the answer to the peer's request:
the share's identifier, its kind, and whether the peer may type."
  (let ((id (drover-remote--share state peer connection key (car terminal))))
    (drover-remote--event peer 'share "sharing the %s %s" (cdr terminal) (buffer-name (car terminal)))
    (list :share id :kind (cdr terminal)
          :input (if (drover-remote--allows-p (drover-remote--access peer) "type") t :false))))

(defun drover-remote--finish-outcome (state id answer)
  "Answer ANSWER to whoever asked the request ID, done, and keep it in STATE."
  (let ((entry (gethash id (drover-remote--state-outcomes state))))
    (unless (car entry)
      (puthash id (cons t answer) (drover-remote--state-outcomes state))
      (dolist (reply (cdr entry))
        (drover-with-reporting "remote mirror"
          (funcall reply answer))))))

(defun drover-remote--on-mirror (state peer connection message reply)
  "Answer PEER's request MESSAGE on CONNECTION to mirror a session's terminal.
STATE is the remote layer's; REPLY gets the answer: the share to open,
else why there is none (:none) and whether it may be resumed.  With
:resume, a conversation without a terminal is resumed in its front end
first, as opening it here would, without a window, for a peer that may
act on it; the request's identifier has it resumed once, asked again
after a stream ended."
  (let* ((key (drover-remote--key (plist-get message :key)))
         (id (plist-get message :id))
         (record (and key (car (drover-remote--served key))))
         (terminal (and record (drover-remote--terminal record)))
         (known (and (stringp id) (gethash id (drover-remote--state-outcomes state)))))
    (cond
     ((not record) (funcall reply nil "no such session here"))
     (terminal (funcall reply (drover-remote--mirror-answer state peer connection key terminal)))
     ((and known (car known)) (funcall reply (cdr known)))
     (known (setcdr known (cons reply (cdr known))))
     ((not (eq (plist-get message :resume) t))
      (funcall reply (list :none "it has no terminal here"
                           :resumable (if (drover-remote--resumable-p record) t :false))))
     ((not (drover-remote--allows-p (drover-remote--access peer) "resume"))
      (funcall reply nil (drover-remote--refuse-action
                          peer "resume" (format "%s has %s access" (drover-remote--label peer)
                                                (drover-remote--access peer)))))
     ((not (drover-remote--resumable-p record))
      (funcall reply (list :none "it has no terminal here, and no front end resumes it" :resumable :false)))
     ((not (and (stringp id) (string-match-p drover-remote--id-regexp id)))
      (funcall reply nil "no identifier"))
     (t
      (drover-remote--begin-outcome state id reply)
      (drover-remote--resume-terminal state peer connection key record id)))))

(defun drover-remote--resume-terminal (state peer connection key record id)
  "Resume RECORD, session KEY, in its front end, then share its terminal.
For PEER on CONNECTION, which asked it under the identifier ID, STATE's
outcome answered once its terminal shows, or past
`drover-remote-resume-timeout' seconds.  It is opened as here, from a
timer rather than the stream's filter, without a window: a terminal
needing one for its peer goes to spyglass's parking frame."
  (drover-remote--event peer 'resume "resuming %s, to share its terminal"
                        (drover-session-display-title record))
  (let ((state-link (drover-link state))
        (peer-link (drover-link peer))
        (connection-link (drover-link connection))
        (deadline (+ (float-time) drover-remote-resume-timeout))
        (done nil))
    (cl-labels ((finish (answer)
                  (unless done
                    (setq done t)
                    (drover-remote--finish-outcome (drover-linked state-link) id answer)))
                (poll ()
                  (drover-with-reporting "remote resume"
                    (let ((state (drover-linked state-link)))
                      (cond
                       ((or done (not (eq state (drover-remote--current))))
                        (setq done t))
                       ((drover-remote--terminal (or (drover-index-session key) record))
                        (finish (drover-remote--mirror-answer
                                 state (drover-linked peer-link) (drover-linked connection-link) key
                                 (drover-remote--terminal (or (drover-index-session key) record)))))
                       ((> (float-time) deadline)
                        (finish (list :none "its front end showed no terminal in time" :resumable t)))
                       (t (run-at-time 0.2 nil #'poll)))))))
      (run-at-time 0 nil
                   (lambda ()
                     (drover-with-reporting "remote resume"
                       (condition-case err
                           (save-window-excursion
                             (save-current-buffer
                               (drover-quietly
                                 (drover-backend-call record :open nil))))
                         (error (finish (list :none (drover-error-message err) :resumable :false))))
                       (poll)))))))

;;;; Older and archived sessions

(defun drover-remote--serve-archived (source records)
  "Note RECORDS as the archived sessions of SOURCE this host sends its peers.
SOURCE is \"drover\", for drover's own archive, or a backend's name.
Its records replace those it answered before: a peer offering one sends
a prompt to it, which this host takes whether or not its own lists
fetched the archived sessions (see `drover-remote--served-archived')."
  (when-let* ((state (drover-remote--current)))
    (let ((table (make-hash-table :test #'equal :size (max 1 (length records)))))
      (dolist (record records)
        (puthash (drover-session-key record) record table))
      (puthash source table (drover-remote--state-served state)))))

(defun drover-remote--served-archived (key)
  "Return the record of archived session KEY this host last sent its peers, or nil."
  (when-let* ((state (drover-remote--current)))
    (catch 'found
      (maphash (lambda (_source table)
                 (when-let* ((record (gethash key table)))
                   (throw 'found record)))
               (drover-remote--state-served state))
      nil)))

(defun drover-remote--fetch-sources (kind)
  "Return who answers a peer's fetch of KIND here, \"history\" or \"archived\".
A list of names: \"drover\" for its own archive, \"aged\" for the
sessions it set aside, then the backends keeping them."
  (let ((operation (if (equal kind "history") :history :archived)))
    (cons (if (equal kind "archived") "drover" "aged")
          (seq-keep (lambda (backend)
                      (and (functionp (drover-backend-property backend operation))
                           (not (drover-backend-property backend :remote))
                           (symbol-name backend)))
                    (drover-backends)))))

(defun drover-remote--serve-fetch (connection kind generation &optional count held)
  "Send CONNECTION's peer the sessions of KIND, \"history\" or \"archived\".
Each backend of this host keeping them answers when it can, possibly
more than once, and each answer goes as it comes, in messages of
`drover-remote-batch' records, under GENERATION, the peer's; archived,
drover's own archive answers first, as source \"drover\"; older, the
sessions aged past `drover-history-days' here, as source \"aged\".

A peer telling COUNT compares what it holds, HELD, a vector of [SOURCE
SUMS], in that many groups (see `drover-remote--read-digests'): each
answer is of the groups that differ from what it holds by then."
  (let ((operation (if (equal kind "history") :history :archived))
        (digests (make-hash-table :test #'equal)))
    (seq-doseq (entry (and (vectorp held) held))
      (when (and (vectorp entry) (length= entry 2) (stringp (aref entry 0)))
        (puthash (aref entry 0) (drover-remote--read-digests count (aref entry 1)) digests)))
    (cl-flet ((send (source sessions)
                (let* ((drover--archive-checking (or drover--archive-checking t))
                       (records (seq-filter #'drover-remote--local-p sessions))
                       (compared (or (gethash source digests) (drover-remote--read-digests count nil)))
                       (packs
                        (if compared
                            (pcase-let ((`(,packs . ,now)
                                         (drover-remote--differing
                                          (seq-keep (lambda (record)
                                                      (let ((record (drover--bound-record record)))
                                                        (when-let* ((encoded (drover-remote-encode-record
                                                                              (drover-session-key record) record)))
                                                          (drover-remote--summed encoded record))))
                                                    records)
                                          compared)))
                              (puthash source now digests)
                              packs)
                          (mapcar (lambda (chunk)
                                    (cons nil
                                          (vconcat (seq-keep (lambda (record)
                                                               (drover-remote-encode-record
                                                                (drover-session-key record)
                                                                (drover--bound-record record)))
                                                             chunk))))
                                  (or (seq-partition records drover-remote-batch) (list nil)))))
                       (last (1- (length packs))))
                  (when (equal kind "archived")
                    (drover-remote--serve-archived source records))
                  (seq-do-indexed
                   (lambda (pack index)
                     (drover-remote--send
                      connection
                      (append (list :t "fetched" :kind kind :gen generation :source source
                                    :first (if (zerop index) t :false) :last (if (= index last) t :false)
                                    :recs (cdr pack))
                              (and compared (list :of (length compared) :groups (car pack))))))
                   packs))))
      (when (equal kind "archived")
        ;; Without what this host's lists fetched, which their backends answer.
        (let ((drover--archived nil))
          (send "drover" (drover-archived-sessions))))
      ;; What this host set aside, its backends listing them live.
      (when (equal kind "history")
        (send "aged" (drover--aged-sessions)))
      (dolist (backend (drover-backends))
        (let ((function (drover-backend-property backend operation)))
          (when (and (functionp function) (not (drover-backend-property backend :remote)))
            (drover-with-reporting "remote fetch"
              (funcall function
                       (lambda (sessions)
                         (drover-with-reporting "remote fetch"
                           (when (spyglass-connection-live-p connection)
                             (send (symbol-name backend)
                                   (mapcar #'drover--bound-record
                                           (if (equal kind "archived")
                                               (mapcar (lambda (session)
                                                         (if (drover-session-archived session)
                                                             session
                                                           (let ((copy (drover-copy-record session)))
                                                             (setf (drover-session-archived copy) t)
                                                             copy)))
                                                       sessions)
                                             sessions))))))))))))))

(defun drover-remote--fetch (peer kind callback)
  "Ask PEER for its sessions of KIND, \"history\" or \"archived\", for CALLBACK.
CALLBACK, a backend's :history or :archived, is called with all of them
received so far each time an answer of the owner's comes.  PEER is told
the digests of those held, by source, for it to send what differs."
  (let* ((entry (assoc kind (drover-remote--peer-fetches peer)))
         (generation (1+ (or (nth 1 entry) 0)))
         (name (drover-remote--peer-name peer))
         (lists (drover-remote--held-lists name kind))
         (count (drover-remote--held-count name lists)))
    (setf (alist-get kind (drover-remote--peer-fetches peer) nil nil #'equal)
          (list generation callback (make-hash-table :test #'equal)))
    ;; Not asked again as such: a peer connected anew is asked for what
    ;; lists show, all of it (see `drover-remote--resume').
    (drover-remote--request peer (list :op "fetch" :kind kind :gen generation :groups count
                                       :held (vconcat
                                              (mapcar (lambda (list)
                                                        (vector (substring list (1+ (length kind)))
                                                                (drover-remote--held-sums name list count)))
                                                      lists)))
                            (let ((link (drover-link peer)))
                              (lambda (reply error)
                                (if error
                                    (drover-remote--fail (drover-linked link)
                                                         (format "fetching %s: %s" kind error))
                                  ;; What it has no backend for any more goes.
                                  (when-let* ((sources (plist-get reply :sources))
                                              ((vectorp sources))
                                              (gone (seq-remove
                                                     (lambda (list)
                                                       (seq-contains-p sources (substring list (1+ (length kind)))))
                                                     (drover-remote--held-lists name kind))))
                                    (drover-remote--held-forget name gone)))))
                            nil t)))

(defun drover-remote--fetched (peer message)
  "Take MESSAGE, older or archived sessions PEER sent: call back with all."
  (pcase-let* ((kind (plist-get message :kind))
               (`(,generation ,callback ,table) (cdr (assoc kind (drover-remote--peer-fetches peer)))))
    (when (and callback (eql generation (plist-get message :gen)) (stringp (plist-get message :source)))
      (let* ((source (plist-get message :source))
             (list (concat kind "/" source))
             (compared (vectorp (plist-get message :groups)))
             (first (eq (plist-get message :first) t))
             (last (eq (plist-get message :last) t))
             (recs (or (plist-get message :recs) []))
             (held (drover-remote--held-table (drover-remote--peer-name peer) list)))
        (when (and first (not compared))
          (clrhash held)
          (remhash list (drover-remote--peer-rows peer)))
        (let ((records (seq-keep (lambda (data)
                                   (drover-remote--hold held data)
                                   (drover-remote--row peer list data))
                                 (if compared recs (seq-take recs drover-remote-batch)))))
          (cond ((not compared)
                 (puthash source (if first records (append (gethash source table) records)) table))
                (t (drover-remote--hold-groups held message)
                   (when last
                     (puthash source (drover-remote--held-rows peer list) table)))))
        (when last
          (let ((seen (make-hash-table :test #'equal))
                (all nil))
            (maphash (lambda (_source records)
                       (dolist (record records)
                         (unless (gethash (drover-session-id record) seen)
                           (puthash (drover-session-id record) t seen)
                           (push record all))))
                     table)
            (funcall callback (nreverse all))))))))

;;;; Searching what was said

(defcustom drover-remote-search-timeout 60
  "Seconds a peer searches what was said in its sessions for this host, at most.
Past them it stops, its matches so far kept, and this host stops
waiting for it."
  :type 'number
  :group 'drover-remote)

(defconst drover-remote-search-keys 20000
  "Sessions of a peer at most a search here names there.
The search of what was said in a peer's sessions searches those the
search offers here, named by their keys: the first ones, in the list's
order, past this many.")

(defconst drover-remote-search-limit 200
  "Matches at most a peer sends for one search.")

(defconst drover-remote-search-runs 2
  "Searches at most a peer runs at once for this host.
One for the minibuffer's search, one for `drover-search-text': a third
stops the oldest.")

(defconst drover-remote-search-snippet 240
  "Characters at most of the snippet of a match a peer sends.")

(defvar drover-remote--searches (make-hash-table :test #'equal)
  "The searches of peers' sessions running here, by identifier.
Each a plist: :peer, its name, :connection, a link to the connection
asked, :callback, the backend's callback, and :timer, giving up.")

(defvar drover-remote--searching (make-hash-table :test #'eq :weakness 'key)
  "The searches this host runs for its peers, by connection, then identifier.
Each a plist: :sources, the backends searching and their cancelling
functions, an alist, :left, the matches still taken, :failed, the
backends that failed, as (LABEL . MESSAGE), :timer, ending it,
:start, when it began, and :peer, the peer's name.")

(defvar drover-remote--search-serial 0
  "The number of the last search of a peer's sessions asked here.")

;;;;; Here, searching a peer's sessions

(defun drover-remote--search (name query scope callback)
  "Search what was said in the sessions of the peer NAME for QUERY, for CALLBACK.
The proxy's :search: the peer runs its own backends' searches, scoped
to its sessions SCOPE's search offers here (see :sessions in
`drover-register-backend'), named by their keys, and to the older and
archived ones when they show, and sends its matches as they come.
Return the function telling it to stop; nil, searching nothing, when
the peer is not connected, owns no sessions, or the search offers none
of its sessions.  QUERY is read as `drover-query-parse' tells."
  (when-let* ((peer (drover-remote--peer name))
              ((eq (drover-remote--peer-state peer) 'open))
              ((not (drover-remote--viewer-p peer)))
              (connection (drover-remote--peer-connection peer))
              (offered (plist-get scope :sessions))
              ((functionp offered))
              (sessions (seq-take (funcall offered (drover-remote--peer-backend peer))
                                  drover-remote-search-keys)))
    (let* ((id (format "%s-%s-%d" drover-host
                       (substring (or (drover-remote--state-epoch (drover-remote--current)) "x") 0 8)
                       (cl-incf drover-remote--search-serial)))
           (engines (make-hash-table :test #'equal))
           (project (plist-get (plist-get scope :filter) :project)))
      (dolist (session sessions)
        (when-let* ((engine (drover-session-engine session))
                    (engine-id (drover-remote--wire-id (drover-session-engine-id session))))
          (puthash (vector (symbol-name engine) engine-id) t engines)))
      (puthash id (list :peer name :connection (drover-link connection) :callback callback
                        :timer (run-at-time (+ drover-remote-search-timeout 5) nil
                                            #'drover-remote--search-expired id))
               drover-remote--searches)
      (drover-remote--stat peer :searches)
      (drover-remote--request
       peer (list :op "search" :id id
                  :q (substring query 0 (min (length query) 256))
                  :keys (vconcat (delq nil (mapcar (lambda (session)
                                                     (let ((key (drover-session-id session)))
                                                       (when-let* ((wire (drover-remote--wire-id (cdr key))))
                                                         (vector (symbol-name (car key)) wire))))
                                                   sessions)))
                  :engines (vconcat (hash-table-keys engines))
                  :history (if (plist-get scope :history) t :false)
                  :archived (if (plist-get scope :archived) t :false)
                  :project (if (stringp project) project :false)
                  :limit (min drover-remote-search-limit
                              (or (plist-get scope :limit) drover-remote-search-limit)))
       (lambda (_reply error)
         (when error
           (drover-remote--search-end id (list :failure error))))
       nil t)
      (lambda () (drover-remote--search-cancel id)))))

(defun drover-remote--search-end (id result)
  "End the search ID of a peer's sessions here, giving its callback RESULT.
RESULT is `done' or (:failure MESSAGE); nothing when it ended already."
  (when-let* ((entry (gethash id drover-remote--searches)))
    (remhash id drover-remote--searches)
    (when (timerp (plist-get entry :timer))
      (cancel-timer (plist-get entry :timer)))
    (drover-with-reporting "remote search"
      (funcall (plist-get entry :callback) result))))

(defun drover-remote--search-expired (id)
  "Give up the search ID of a peer's sessions, whose peer did not finish it."
  (drover-with-reporting "remote search"
    (when-let* ((entry (gethash id drover-remote--searches)))
      (drover-remote--search-tell-stop id entry)
      (drover-remote--search-end id (list :failure "it did not finish in time")))))

(defun drover-remote--search-tell-stop (id entry)
  "Tell the peer of ENTRY, the search ID, to stop it, if still connected."
  (let ((connection (drover-linked (plist-get entry :connection))))
    (when (and connection (spyglass-connection-live-p connection))
      (drover-remote--send connection (list :t "src" :id id)))))

(defun drover-remote--search-cancel (id)
  "Stop the search ID of a peer's sessions: its callback is not called again."
  (drover-with-reporting "remote search"
    (when-let* ((entry (gethash id drover-remote--searches)))
      (remhash id drover-remote--searches)
      (when (timerp (plist-get entry :timer))
        (cancel-timer (plist-get entry :timer)))
      (drover-remote--search-tell-stop id entry))))

(defun drover-remote--decode-match (data name backend)
  "Return the match DATA of the peer NAME, received, for drover's search, or nil.
It names a session of BACKEND, the peer's proxy, by the owner's key, or
a conversation of the peer by its engine and identifier; its snippet
and position are bounded."
  (when (and (consp data) (keywordp (car data)))
    (let ((snippet (or (drover-remote--line (plist-get data :s) drover-remote-search-snippet) ""))
          (position (let ((position (plist-get data :p)))
                      (cond ((integerp position) position)
                            ((stringp position) (drover-remote--line position 128))))))
      (if-let* ((key (drover-remote--key (plist-get data :k))))
          (list :key (cons backend key) :snippet snippet :position position)
        (when-let* ((engine (drover-remote--symbol (plist-get data :e)))
                    (id (drover-remote--id (plist-get data :i))))
          (list :engine engine :id id :host name :snippet snippet :position position))))))

(defun drover-remote--on-search-matches (peer message)
  "Give the search MESSAGE names the matches PEER found."
  (when-let* ((id (plist-get message :id))
              (entry (and (stringp id) (gethash id drover-remote--searches)))
              ((equal (plist-get entry :peer) (drover-remote--peer-name peer))))
    (let* ((matches (plist-get message :m))
           (decoded (and (vectorp matches)
                         (delq nil (mapcar (lambda (data)
                                             (drover-remote--decode-match
                                              data (drover-remote--peer-name peer)
                                              (drover-remote--peer-backend peer)))
                                           (seq-take matches drover-remote-search-limit))))))
      (when decoded
        (drover-remote--stat peer :search-matches (length decoded))
        (drover-with-reporting "remote search"
          (funcall (plist-get entry :callback) decoded))))))

(defun drover-remote--on-search-end (peer message)
  "End the search MESSAGE names, as PEER finished it, or failed it."
  (when-let* ((id (plist-get message :id))
              (entry (and (stringp id) (gethash id drover-remote--searches)))
              ((equal (plist-get entry :peer) (drover-remote--peer-name peer))))
    ;; The search names the peer, its backend, before why.
    (let ((why (drover-remote--line (plist-get message :err))))
      (drover-remote--search-end id (if why (list :failure why) 'done)))))

(defun drover-remote--search-drop (connection)
  "Fail the searches of peers' sessions asked on CONNECTION, whose stream ended."
  (let ((ended nil))
    (maphash (lambda (id entry)
               (when (eq (drover-linked (plist-get entry :connection)) connection)
                 (push (cons id entry) ended)))
             drover-remote--searches)
    (pcase-dolist (`(,id . ,entry) ended)
      (drover-remote--search-end
       id (list :failure (format "the link to %s ended"
                                 (or (when-let* ((peer (drover-remote--peer (plist-get entry :peer))))
                                       (drover-remote--label peer))
                                     (plist-get entry :peer))))))))

;;;;; There, searching this host's sessions for a peer

(defun drover-remote--search-sources ()
  "Return the backends of this host's own searching what was said."
  (seq-filter (lambda (backend)
                (and (functionp (drover-backend-property backend :search))
                     (not (drover-backend-property backend :remote))))
              (drover-backends)))

(defun drover-remote--wire-match (match)
  "Return MATCH, of a backend of this host's, as it travels, or nil.
It names its session by its key, or by its engine and identifier."
  (when (listp match)
    (let* ((key (plist-get match :key))
           (wire-id (and (consp key) (symbolp (car key)) (drover-remote--wire-id (cdr key))))
           (engine (plist-get match :engine))
           (id (drover-remote--wire-id (plist-get match :id)))
           (snippet (drover-remote--plain (plist-get match :snippet)))
           (position (let ((position (plist-get match :position)))
                       (cond ((integerp position) (drover-remote--number position))
                             ((stringp position) (substring-no-properties (drover-bound-line position 128))))))
           (rest (append (list :s (or (and snippet (drover-bound-line snippet drover-remote-search-snippet)) ""))
                         (and position (list :p position)))))
      (cond (wire-id (append (list :k (vector (symbol-name (car key)) wire-id)) rest))
            ((and engine (symbolp engine) id) (append (list :e (symbol-name engine) :i id) rest))))))

(defun drover-remote--search-wanted (message)
  "Return the :wanted of a search of this host's sessions MESSAGE asks.
It wants the sessions the peer's search offers there, named by their
keys and their engines' identifiers, as MESSAGE lists them."
  (let ((keys (make-hash-table :test #'equal))
        (engines (make-hash-table :test #'equal)))
    (seq-doseq (wire (seq-take (or (plist-get message :keys) []) drover-remote-search-keys))
      (when-let* ((key (drover-remote--key wire)))
        (puthash key t keys)))
    (seq-doseq (wire (seq-take (or (plist-get message :engines) []) drover-remote-search-keys))
      (when-let* ((key (drover-remote--key wire)))
        (puthash key t engines)))
    (lambda (match)
      (let ((key (plist-get match :key))
            (engine (plist-get match :engine))
            (id (plist-get match :id)))
        (or (and (consp key) (gethash key keys) t)
            (and engine id (gethash (cons engine id) engines) t))))))

(defun drover-remote--on-search (peer connection message reply)
  "Search this host's sessions for PEER, on CONNECTION, as MESSAGE asks.
REPLY answers at once; the matches follow, in messages \"srm\", then
its end, \"sre\".  Each backend of this host's searching what was said
searches the sessions MESSAGE names, and the older and archived ones
when it says they show there, at most `drover-remote-search-timeout'
seconds, `drover-remote-search-limit' matches in all."
  (let ((id (plist-get message :id))
        (query (plist-get message :q)))
    (cond
     ((not (and (stringp id) (string-match-p drover-remote--id-regexp id)))
      (funcall reply nil "malformed search"))
     ((not (and (stringp query) (not (string-blank-p query))))
      (funcall reply nil "nothing to search for"))
     (t
      (let* ((query (substring-no-properties query 0 (min (length query) 256)))
             (table (or (gethash connection drover-remote--searching)
                        (puthash connection (make-hash-table :test #'equal) drover-remote--searching)))
             (limit (let ((limit (plist-get message :limit)))
                      (if (natnump limit) (min limit drover-remote-search-limit) drover-remote-search-limit)))
             (project (drover-remote--line (plist-get message :project)))
             (scope (list :filter (and project (list :project project))
                          :history (eq (plist-get message :history) t)
                          :archived (eq (plist-get message :archived) t)
                          :limit limit
                          :wanted (drover-remote--search-wanted message)))
             (link (drover-link connection))
             (run (list :sources nil :left limit :failed nil :start (float-time)
                        :peer (drover-remote--peer-name peer))))
        ;; The oldest give way, told so.
        (let ((runs (sort (hash-table-keys table)
                          :key (lambda (id) (plist-get (gethash id table) :start)))))
          (while (>= (length runs) drover-remote-search-runs)
            (let ((old (pop runs)))
              (drover-remote--search-stop-run connection old "replaced")
              (drover-remote--send connection (list :t "sre" :id old :err "another search replaced it")))))
        (puthash id run table)
        (drover-remote--stat peer :searches-served)
        (funcall reply (list :ok t))
        (plist-put run :timer (run-at-time drover-remote-search-timeout nil
                                           (lambda ()
                                             (drover-with-reporting "remote search"
                                               (when-let* ((connection (drover-linked link)))
                                                 (drover-remote--search-finish connection id))))))
        (dolist (backend (drover-remote--search-sources))
          ;; Listed first, so that a backend answering at once, before it
          ;; returns, ends its part.
          (let ((source (list backend)))
            (plist-put run :sources (cons source (plist-get run :sources)))
            (let ((cancel (condition-case err
                              (funcall (drover-backend-property backend :search) query scope
                                       (drover-remote--search-receiver connection id backend))
                            (error (drover-remote--search-failed
                                    run backend (drover-error-message err))
                                   nil))))
              (cond ((not (memq source (plist-get run :sources)))
                     (when (functionp cancel)
                       (drover-with-reporting "remote search" (funcall cancel))))
                    ((functionp cancel) (setcdr source cancel))
                    (t (plist-put run :sources (delq source (plist-get run :sources))))))))
        (drover-remote--search-maybe-finish connection id))))))

(defun drover-remote--search-failed (run backend message)
  "Note in RUN that BACKEND failed to search, telling MESSAGE, and drop it."
  (plist-put run :failed (cons (cons (drover-backend-label backend)
                                     (or (drover-bound-line (format "%s" message) drover-error-length) "failed"))
                               (plist-get run :failed)))
  (plist-put run :sources (assq-delete-all backend (plist-get run :sources))))

(defun drover-remote--search-receiver (connection id backend)
  "Return the function BACKEND reports to, searching for the peer of CONNECTION.
The search is ID; what comes once it ended is dropped."
  (let ((link (drover-link connection)))
    (lambda (result)
      (drover-with-reporting "remote search"
        (when-let* ((connection (drover-linked link))
                    (table (gethash connection drover-remote--searching))
                    (run (gethash id table)))
          (cond
           ((eq result 'done)
            (plist-put run :sources (assq-delete-all backend (plist-get run :sources)))
            (drover-remote--search-maybe-finish connection id))
           ((and (consp result) (eq (car result) :failure))
            (drover-remote--search-failed run backend (cadr result))
            (drover-remote--search-maybe-finish connection id))
           ((listp result)
            (let ((matches nil))
              (dolist (match result)
                (when (> (plist-get run :left) 0)
                  (when-let* ((wire (drover-remote--wire-match match)))
                    (plist-put run :left (1- (plist-get run :left)))
                    (push wire matches))))
              (when (and matches (spyglass-connection-live-p connection))
                (drover-remote--send connection (list :t "srm" :id id :m (vconcat (nreverse matches)))))
              (when (<= (plist-get run :left) 0)
                (drover-remote--search-finish connection id))))))))))

(defun drover-remote--search-maybe-finish (connection id)
  "End the search ID of the peer of CONNECTION once no backend searches."
  (when-let* ((table (gethash connection drover-remote--searching))
              (run (gethash id table)))
    (unless (plist-get run :sources)
      (drover-remote--search-finish connection id))))

(defun drover-remote--search-stop-run (connection id why)
  "Stop the search ID run for the peer of CONNECTION, its backends too.
WHY, a symbol's name or nil, is noted in the peer's measures."
  (when-let* ((table (gethash connection drover-remote--searching))
              (run (gethash id table)))
    (remhash id table)
    (when (timerp (plist-get run :timer))
      (cancel-timer (plist-get run :timer)))
    (pcase-dolist (`(,backend . ,cancel) (plist-get run :sources))
      (when (functionp cancel)
        (drover-with-reporting (format "search of %s" backend)
          (funcall cancel))))
    (plist-put run :sources nil)
    (when-let* ((peer (drover-remote--peer (plist-get run :peer))))
      (drover-remote--stat-max peer :search-max (- (float-time) (plist-get run :start)))
      (when why
        (drover-remote--stat peer :searches-stopped)))
    run))

(defun drover-remote--search-finish (connection id)
  "End the search ID run for the peer of CONNECTION, telling it how it went."
  (when-let* ((run (drover-remote--search-stop-run connection id nil)))
    (when (spyglass-connection-live-p connection)
      (drover-remote--send connection
                           (append (list :t "sre" :id id)
                                   (when-let* ((failed (plist-get run :failed)))
                                     (list :err (drover-bound-line
                                                 (mapconcat (pcase-lambda (`(,label . ,message))
                                                              (format "%s: %s" label message))
                                                            (reverse failed) "; ")
                                                 drover-error-length))))))))

(defun drover-remote--on-search-stop (connection message)
  "Stop the search MESSAGE names, its peer, of CONNECTION, typing past it."
  (when-let* ((id (plist-get message :id))
              ((stringp id)))
    (drover-remote--search-stop-run connection id "stopped")))

(defun drover-remote--search-unserve (connection)
  "Stop the searches run for the peer of CONNECTION, whose stream ended."
  (when-let* ((table (gethash connection drover-remote--searching)))
    (dolist (id (hash-table-keys table))
      (drover-remote--search-stop-run connection id nil))
    (remhash connection drover-remote--searching)))

;;;; Cloning a conversation to another host

(declare-function drover-engine-property "drover-model" (engine property))
(declare-function drover-engine-label "drover-model" (engine))
(declare-function drover-links-open "drover-links" (conversation &optional front-end))
(declare-function drover-links-parse "drover-links" (path &optional engine))

(defcustom drover-remote-clone-limit (* 1024 1024 1024)
  "Bytes at most of a conversation cloned to or from another host."
  :type 'natnum
  :group 'drover-remote)

(defcustom drover-remote-clone-timeout 900
  "Seconds a clone between hosts may take, its transfer included."
  :type 'number
  :group 'drover-remote)

(defconst drover-remote-clone-piece 262144
  "Bytes of a conversation one request of a clone carries.")

(defconst drover-remote-clone-window 4
  "Requests of a clone's pieces awaiting their answers at once.")

(defconst drover-remote-clone-idle 300
  "Seconds a conversation exported for a peer waits for its next request.
It is dropped past them.")

(defconst drover-remote-clone-parts 10001
  "Files at most of a conversation cloned.")

(defconst drover-remote-clone-origins 1000
  "Clones this host received whose origins it keeps, the newest.")

(defconst drover-remote--clone-engines '(claude-code codex opencode)
  "The engines whose conversations hosts clone, their files named after them.")

(defvar drover-remote--exports (make-hash-table :test #'equal)
  "Conversations exported for peers to clone, by identifier.
Each a plist: :peer, the peer's name, :parts, a vector of (NAME SOURCE
SIZE), SOURCE a file of this host or bytes, :served, the bytes sent,
and :timer, dropping it once unused.")

(defvar drover-remote--clones (make-hash-table :test #'equal)
  "Clones this host receives, by the identifier of their export.
See `drover-remote--clone-receive'.")

(defvar drover-remote--clone-serial 0
  "The number of the last conversation exported for a peer.")

;;;;; Directories

(defun drover-remote--clone-home-relative (directory)
  "Return DIRECTORY relative to this host's home, or nil when not under it."
  (when (stringp directory)
    (let ((home (file-name-as-directory (expand-file-name "~")))
          (directory (file-name-as-directory (expand-file-name directory))))
      (and (string-prefix-p home directory (memq system-type '(windows-nt ms-dos cygwin darwin)))
           (substring directory (length home))))))

(defun drover-remote--clone-slashed (directory)
  "Return DIRECTORY with forward slashes and a trailing one, for comparing.
DIRECTORY may be another host's, which keeps its spelling: only its
separators change, where `file-name-as-directory' would spell it as
this host does, a drive's letter lower case on Windows.  An empty
DIRECTORY is the current one, ./, as that function has it."
  (let ((slashed (replace-regexp-in-string "\\\\" "/" directory)))
    (cond ((string-empty-p slashed) "./")
          ((string-suffix-p "/" slashed) slashed)
          (t (concat slashed "/")))))

(defun drover-remote--clone-map (peer directory home)
  "Return where a conversation of PEER run in DIRECTORY goes here, or nil.
DIRECTORY is PEER's, HOME the same relative to PEER's home, or nil.
PEER's :directories map it, their first prefix of it; else, under this
host's home, HOME.  The value is (DIRECTORY . EXISTS), EXISTS non-nil
when that directory is here."
  (let* ((theirs (and (stringp directory) (drover-remote--clone-slashed directory)))
         (mapped
          (or (and theirs
                   (seq-some (pcase-lambda (`(,prefix . ,ours))
                               (when (and (stringp prefix) (stringp ours))
                                 (let ((prefix (drover-remote--clone-slashed prefix)))
                                   (and (string-prefix-p prefix theirs t)
                                        (expand-file-name (substring theirs (length prefix))
                                                          (expand-file-name ours))))))
                             (plist-get (drover-remote--peer-properties peer) :directories)))
              (and (stringp home)
                   (not (string-match-p "\\(?:\\`\\|/\\)\\.\\.\\(?:/\\|\\'\\)" home))
                   (not (file-name-absolute-p home))
                   (expand-file-name home "~")))))
    (when mapped
      (let ((mapped (file-name-as-directory mapped)))
        (cons mapped (file-directory-p mapped))))))

;;;;; There, exporting this host's conversation

(defun drover-remote--clone-engine (engine property &optional loaded)
  "Return ENGINE's PROPERTY for clones, :export or :import, or nil.
Only for the engines hosts clone the conversations of: Claude Code's
and Codex's, their engines' (see `drover-register-engine'), their files
loaded unless LOADED; OpenCode's, this host's service's, which this
layer relays (see `drover-remote--oc-export')."
  (cond
   ((eq engine 'opencode)
    (and (drover-remote--serves-opencode-p)
         (pcase property
           (:export #'drover-remote--oc-export)
           (:import #'drover-remote--oc-import))))
   ((memq engine drover-remote--clone-engines)
    (unless (or loaded (and (fboundp 'drover-engine-property) (drover-engine-property engine property)))
      (require (intern (concat "drover-" (symbol-name engine))) nil t))
    (and (fboundp 'drover-engine-property)
         (drover-engine-property engine property)))))

(defun drover-remote--engine-label (engine)
  "Return how views name ENGINE, a symbol or nil."
  (cond ((null engine) "Its")
        ((fboundp 'drover-engine-label) (drover-engine-label engine))
        (t (symbol-name engine))))

(defun drover-remote--relative-name-p (name &optional limit)
  "Return non-nil when NAME, from a peer, is a relative file name, and only that.
Of slashes, shorter than LIMIT characters, 512 by default, none of its
components empty, \".\" or \"..\", without backslash, colon, or slash
or tilde first: a name that cannot leave the directory it is taken in,
a part of a clone, a file a review names or a file attached."
  (and (stringp name) (< 0 (length name) (or limit 512))
       (not (string-match-p "[\\\\:\0]\\|\\`[/~]" name))
       (not (seq-some (lambda (part) (member part '("" "." "..")))
                      (split-string name "/")))))

(defun drover-remote--clone-link (host engine id)
  "Return the link naming conversation ID of ENGINE on HOST."
  (format "agent-session://%s/%s/%s" host engine id))

(defun drover-remote--export (record peer-name callback)
  "Export the conversation of RECORD, of this host, for PEER-NAME to clone.
CALLBACK gets what the peer needs, a plist as it travels, or nil and
why not, a line, once.  Its engine gathers the files (its :export);
they stay where they are, read as the peer asks for them."
  (let* ((engine (drover-session-engine record))
         (id (drover-session-engine-id record))
         (export (and engine (drover-remote--clone-engine engine :export))))
    (cond
     ((not (drover-remote--local-p record))
      (funcall callback nil "it is not a conversation of this host"))
     ((not (and (stringp id) (functionp export)))
      (funcall callback nil (format "%s conversations are not cloned" (drover-remote--engine-label engine))))
     ((drover-session-parent record)
      (funcall callback nil "a subagent is not cloned alone"))
     (t
      (funcall export id
               (lambda (result)
                 (drover-with-reporting "clone export"
                   (if (eq (car-safe result) :failure)
                       (funcall callback nil (drover-bound-line (format "%s" (cadr result))))
                     (drover-remote--export-register record peer-name result callback)))))))))

(defun drover-remote--export-register (record peer-name result callback)
  "Keep RESULT, the export of RECORD's conversation, for PEER-NAME; tell CALLBACK."
  (let ((parts nil)
        (total 0)
        (why nil))
    (dolist (part (plist-get result :parts))
      (pcase part
        ((and `(,name :bytes ,bytes) (guard (and (drover-remote--relative-name-p name) (stringp bytes))))
         (let ((bytes (if (multibyte-string-p bytes) (encode-coding-string bytes 'utf-8) bytes)))
           (push (list name 'bytes bytes (length bytes)) parts)))
        ((and `(,name ,file ,size)
              (guard (and (drover-remote--relative-name-p name) (stringp file) (natnump size))))
         (if (file-readable-p file)
             (push (list name 'file file size) parts)
           (setq why (format "a file it cannot read: %s" (drover-bound-line name 80)))))
        (_ (setq why "a part it cannot send"))))
    (setq parts (nreverse parts))
    (dolist (part parts)
      (setq total (+ total (nth 3 part))))
    (cond
     (why (funcall callback nil why))
     ((> (length parts) drover-remote-clone-parts)
      (funcall callback nil (format "more than %d files" drover-remote-clone-parts)))
     ((> total drover-remote-clone-limit)
      (funcall callback nil (format "%s, more than `drover-remote-clone-limit'" (file-size-human-readable total))))
     (t
      (let* ((xid (format "%s-%s-%d" drover-host
                          (substring (or (drover-remote--state-epoch (drover-remote--current)) "x") 0 8)
                          (cl-incf drover-remote--clone-serial)))
             (engine (drover-session-engine record))
             (id (drover-session-engine-id record))
             (directory (drover-session-directory record)))
        (puthash xid (list :peer peer-name :served 0 :parts (vconcat parts)
                           :timer (run-at-time drover-remote-clone-idle nil #'drover-remote--export-drop xid))
                 drover-remote--exports)
        (funcall callback
                 (list :x xid :engine (symbol-name engine) :id id
                       :title (or (drover-remote--plain (drover-session-title record)) "")
                       :directory (or (drover-remote--plain directory) :false)
                       :home (or (drover-remote--clone-home-relative directory) :false)
                       :cwd (or (drover-remote--plain (plist-get result :cwd)) :false)
                       :origin (drover-remote--clone-link drover-host engine id)
                       :size total
                       :parts (vconcat (mapcar (lambda (part) (vector (car part) (nth 3 part))) parts)))
                 nil))))))

(defun drover-remote--export-drop (xid)
  "Forget the conversation exported as XID."
  (drover-with-reporting "clone export"
    (when-let* ((entry (gethash xid drover-remote--exports)))
      (remhash xid drover-remote--exports)
      (when (timerp (plist-get entry :timer))
        (cancel-timer (plist-get entry :timer))))))

(defun drover-remote--on-clone-export (peer key reply)
  "Export the conversation of this host's session KEY for PEER to clone it.
REPLY answers with what PEER needs, its parts named and sized.  A peer
of any access may: it reads the conversation anyway."
  (if-let* ((record (drover-remote--owner-record key "clone")))
      (drover-remote--export record (drover-remote--peer-name peer)
                             (lambda (description why)
                               (if description
                                   (progn
                                     (drover-remote--event peer 'clone "exported %s for it to clone"
                                                           (drover-bound-line (plist-get description :title) 60))
                                     (funcall reply description))
                                 (funcall reply nil why))))
    (funcall reply nil "no such session here")))

(defun drover-remote--on-clone-piece (peer message reply)
  "Answer through REPLY the piece of a conversation exported that MESSAGE asks.
The export must be PEER's: X its identifier, I its part, O the offset,
N the bytes, `drover-remote-clone-piece' at most; they go in base64."
  (let* ((xid (plist-get message :x))
         (entry (and (stringp xid) (gethash xid drover-remote--exports)))
         (index (plist-get message :i))
         (offset (plist-get message :o))
         (count (plist-get message :n))
         (part (and entry (natnump index) (< index (length (plist-get entry :parts)))
                    (aref (plist-get entry :parts) index))))
    (cond
     ((not (and entry (equal (plist-get entry :peer) (drover-remote--peer-name peer))))
      (funcall reply nil "no such export here"))
     ((not (and part (natnump offset) (natnump count) (<= count drover-remote-clone-piece)
                (<= (+ offset count) (nth 3 part))))
      (funcall reply nil "no such piece"))
     (t
      (let ((bytes (drover-remote--export-read part offset count)))
        (if (not (= (length bytes) count))
            (funcall reply nil "its file is shorter than when exported")
          (when (timerp (plist-get entry :timer))
            (cancel-timer (plist-get entry :timer)))
          (plist-put entry :timer (run-at-time drover-remote-clone-idle nil #'drover-remote--export-drop xid))
          (plist-put entry :served (+ (plist-get entry :served) count))
          (funcall reply (list :d (base64-encode-string bytes t)))))))))

(defun drover-remote--export-read (part offset count)
  "Return COUNT bytes of PART of an export from OFFSET, a unibyte string."
  (pcase-let ((`(,_name ,kind ,source ,_size) part))
    (if (eq kind 'bytes)
        (substring source offset (+ offset count))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally source nil offset (+ offset count))
        (buffer-string)))))

;;;;; Here, receiving a clone

(defun drover-remote--clone-rewrite (carry chunk pairs final)
  "Return CHUNK, after CARRY, its NEEDLES replaced, as (OUT . CARRY).
PAIRS is a list of (NEEDLE . REPLACEMENT), unibyte strings, the needle
found first replaced first.  The end of CHUNK that may begin a needle is
held back as the new CARRY, unless FINAL: a needle cut between two
pieces is found whole."
  (let* ((text (concat carry chunk))
         (keep (if final 0 (1- (apply #'max (mapcar (lambda (pair) (length (car pair))) pairs)))))
         (start 0)
         (out nil))
    (while (let ((found nil))
             (dolist (pair pairs)
               (when-let* ((at (string-search (car pair) text start)))
                 (when (or (null found) (< at (car found)))
                   (setq found (cons at pair)))))
             (when found
               (push (substring text start (car found)) out)
               (push (cddr found) out)
               (setq start (+ (car found) (length (cadr found))))
               t)))
    (let ((safe (max start (- (length text) keep))))
      (push (substring text start safe) out)
      (cons (apply #'concat (nreverse out)) (substring text safe)))))

(defun drover-remote--clone-pairs (engine cwd directory)
  "Return what the records of a clone of ENGINE have replaced, for DIRECTORY.
CWD is how the records spell the directory it ran in there, as JSON
writes it; the value is a list of (NEEDLE . REPLACEMENT), unibyte, or
nil when nothing is."
  (when-let* (((stringp cwd))
              ((not (string-empty-p cwd)))
              (spell (drover-remote--clone-engine engine :record-directory))
              (ours (funcall spell directory))
              (needle (encode-coding-string (concat "\"cwd\":\"" cwd "\"") 'utf-8))
              (replacement (encode-coding-string (concat "\"cwd\":" (json-serialize ours)) 'utf-8))
              ((not (equal needle replacement))))
    (list (cons needle replacement))))

(defun drover-remote--clone-description (data)
  "Return DATA, a description of a conversation to clone received, checked.
A plist of :x, :engine, a symbol, :id, :title, :directory and :home of
the host it comes from, :cwd, :origin, :size and :parts, a list of
\(NAME SIZE), or a line telling why it does not fit."
  (let* ((xid (plist-get data :x))
         (engine (drover-remote--symbol (plist-get data :engine)))
         (id (plist-get data :id))
         (parts (plist-get data :parts))
         (checked (and (vectorp parts) (<= (length parts) drover-remote-clone-parts)
                       (mapcar (lambda (part)
                                 (and (vectorp part) (= (length part) 2)
                                      (drover-remote--relative-name-p (aref part 0))
                                      (natnump (aref part 1))
                                      (list (aref part 0) (aref part 1))))
                               parts)))
         (total (apply #'+ (mapcar (lambda (part) (or (cadr part) 0)) checked))))
    (cond
     ((not (and (stringp xid) (string-match-p drover-remote--id-regexp xid))) "no export")
     ((not (memq engine drover-remote--clone-engines)) "not a conversation hosts clone")
     ((not (and (stringp id) (string-match-p "\\`[A-Za-z0-9._-]\\{1,128\\}\\'" id))) "no conversation")
     ((or (null checked) (memq nil checked)) "files it cannot take")
     ((> total drover-remote-clone-limit)
      (format "%s, more than `drover-remote-clone-limit'" (file-size-human-readable total)))
     (t (list :x xid :engine engine :id id
              :title (or (drover-remote--line (plist-get data :title)) "")
              :directory (drover-remote--line (plist-get data :directory) 1024)
              :home (drover-remote--line (plist-get data :home) 1024)
              :cwd (drover-remote--line (plist-get data :cwd) 4096)
              :origin (drover-remote--line (plist-get data :origin) 1024)
              :size total :parts checked)))))

(defun drover-remote--clone-receive (peer description directory callback)
  "Receive from PEER the conversation DESCRIPTION describes, as a clone here.
DESCRIPTION is as `drover-remote--clone-description' returns it,
DIRECTORY this host's directory the clone runs in.  The parts come in
pieces, `drover-remote-clone-window' requests awaiting answers at once,
staged in a temporary directory, the records' spelling of the directory
rewritten as they arrive (see `drover-remote--clone-pairs'); then the
engine makes them a conversation of this host (its :import).  CALLBACK
gets its identifier here, or nil and why not, once, within
`drover-remote-clone-timeout' seconds.  Return the clone's identifier,
the export's."
  (let* ((xid (plist-get description :x))
         (engine (plist-get description :engine))
         (state (list :peer (drover-remote--peer-name peer) :description description
                      :directory directory :callback callback
                      :parts (vconcat (plist-get description :parts))
                      :index 0 :next 0 :written 0 :flight 0 :carry ""
                      :pending (make-hash-table :test #'eql)
                      :pairs (drover-remote--clone-pairs engine (plist-get description :cwd) directory)
                      :staging (make-temp-file "drover-clone-" t)
                      :files nil :received 0 :start (float-time)
                      :timer (run-at-time drover-remote-clone-timeout nil #'drover-remote--clone-fail
                                          xid "it took too long"))))
    (puthash xid state drover-remote--clones)
    (drover-remote--event peer 'clone "receiving %s, %s"
                          (drover-bound-line (plist-get description :title) 60)
                          (file-size-human-readable (plist-get description :size)))
    (drover-remote--clone-pump xid)
    xid))

(defun drover-remote--clone-staged (state)
  "Return the file of STATE staging its current part."
  (expand-file-name (format "%d" (plist-get state :index)) (plist-get state :staging)))

(defun drover-remote--clone-pump (xid)
  "Ask for the next pieces of the clone XID, or end it once all arrived."
  (drover-with-reporting "clone"
    (when-let* ((state (gethash xid drover-remote--clones))
                (peer (drover-remote--peer (plist-get state :peer))))
      (let ((parts (plist-get state :parts)))
        (if (>= (plist-get state :index) (length parts))
            (drover-remote--clone-import xid)
          (pcase-let ((`(,_name ,size) (aref parts (plist-get state :index))))
            (unless (file-exists-p (drover-remote--clone-staged state))
              (let ((coding-system-for-write 'no-conversion))
                (write-region "" nil (drover-remote--clone-staged state) nil 'silent)))
            (if (and (= (plist-get state :written) size) (= (plist-get state :flight) 0))
                (drover-remote--clone-next xid)
              (while (and (eq state (gethash xid drover-remote--clones))
                          (< (plist-get state :flight) drover-remote-clone-window)
                          (< (plist-get state :next) size))
                (let* ((offset (plist-get state :next))
                       (count (min drover-remote-clone-piece (- size offset)))
                       (index (plist-get state :index)))
                  (plist-put state :next (+ offset count))
                  (plist-put state :flight (1+ (plist-get state :flight)))
                  (drover-remote--request
                   peer (list :op "clone-piece" :x xid :i index :o offset :n count)
                   (lambda (reply error)
                     (drover-remote--clone-arrived xid index offset count reply error))
                   (+ (float-time) drover-remote-clone-timeout) t))))))))))

(defun drover-remote--clone-arrived (xid index offset count reply error)
  "Take the piece of part INDEX of the clone XID from OFFSET, COUNT bytes.
REPLY carries it, else ERROR tells why not."
  (drover-with-reporting "clone"
    (when-let* ((state (gethash xid drover-remote--clones))
                ((= index (plist-get state :index))))
      (let ((bytes (and (null error) (stringp (plist-get reply :d))
                        (ignore-errors (base64-decode-string (plist-get reply :d))))))
        (cond
         (error (drover-remote--clone-fail xid error))
         ((not (and bytes (= (length bytes) count)))
          (drover-remote--clone-fail xid "a piece did not arrive whole"))
         (t
          (plist-put state :flight (1- (plist-get state :flight)))
          (puthash offset bytes (plist-get state :pending))
          (drover-remote--clone-write state)
          (drover-remote--clone-pump xid)))))))

(defun drover-remote--clone-write (state)
  "Write the pieces of STATE's current part that follow what it wrote, in order."
  (let* ((pending (plist-get state :pending))
         (part (aref (plist-get state :parts) (plist-get state :index)))
         (rewrite (and (plist-get state :pairs) (string-suffix-p ".jsonl" (car part))))
         (file (drover-remote--clone-staged state))
         (coding-system-for-write 'no-conversion)
         (write-region-inhibit-fsync t))
    (while-let ((bytes (gethash (plist-get state :written) pending)))
      (remhash (plist-get state :written) pending)
      (plist-put state :written (+ (plist-get state :written) (length bytes)))
      (plist-put state :received (+ (plist-get state :received) (length bytes)))
      (let ((out (if rewrite
                     (let ((cut (drover-remote--clone-rewrite (plist-get state :carry) bytes
                                                              (plist-get state :pairs)
                                                              (= (plist-get state :written) (cadr part)))))
                       (plist-put state :carry (cdr cut))
                       (car cut))
                   bytes)))
        (unless (string-empty-p out)
          (write-region out nil file t 'silent))))))

(defun drover-remote--clone-next (xid)
  "Go on with the next part of the clone XID, its current one staged whole."
  (when-let* ((state (gethash xid drover-remote--clones)))
    (let ((part (aref (plist-get state :parts) (plist-get state :index))))
      (plist-put state :files (cons (cons (car part) (drover-remote--clone-staged state))
                                    (plist-get state :files)))
      (plist-put state :index (1+ (plist-get state :index)))
      (plist-put state :next 0)
      (plist-put state :written 0)
      (plist-put state :carry "")
      (drover-remote--clone-pump xid))))

(defun drover-remote--clone-end (xid)
  "Forget the clone XID: its staged files, its timer; its peer drops its export."
  (when-let* ((state (gethash xid drover-remote--clones)))
    (remhash xid drover-remote--clones)
    (when (timerp (plist-get state :timer))
      (cancel-timer (plist-get state :timer)))
    (ignore-errors (delete-directory (plist-get state :staging) t))
    (when-let* ((peer (drover-remote--peer (plist-get state :peer)))
                (connection (drover-remote--peer-connection peer))
                ((spyglass-connection-live-p connection)))
      (drover-remote--send connection (list :t "clone-end" :x xid)))
    state))

(defun drover-remote--clone-fail (xid why)
  "End the clone XID, which failed because of WHY."
  (drover-with-reporting "clone"
    (when-let* ((state (drover-remote--clone-end xid)))
      (when-let* ((peer (drover-remote--peer (plist-get state :peer))))
        (drover-remote--event peer 'clone "the clone of %s failed: %s"
                              (drover-bound-line (plist-get (plist-get state :description) :title) 60) why))
      (funcall (plist-get state :callback) nil (drover-bound-line (format "%s" why))))))

(defun drover-remote--clone-import (xid)
  "Have the engine of the clone XID, all of it staged, make it this host's."
  (when-let* ((state (gethash xid drover-remote--clones)))
    (let* ((description (plist-get state :description))
           (engine (plist-get description :engine))
           (import (drover-remote--clone-engine engine :import)))
      (if (not (functionp import))
          (drover-remote--clone-fail xid (format "this host clones no %s conversation"
                                                 (drover-remote--engine-label engine)))
        (let ((done nil))
          (condition-case err
              (funcall import (plist-get description :id) (reverse (plist-get state :files))
                       description (plist-get state :directory)
                       (lambda (id)
                         (unless done
                           (setq done t)
                           (drover-with-reporting "clone"
                             (when-let* ((state (drover-remote--clone-end xid)))
                               (drover-remote--clone-note engine id (plist-get description :origin)
                                                          (plist-get description :title))
                               (when-let* ((peer (drover-remote--peer (plist-get state :peer))))
                                 (drover-remote--event peer 'clone "cloned %s here, %s in %.1fs"
                                                       (drover-bound-line (plist-get description :title) 60)
                                                       (file-size-human-readable (plist-get state :received))
                                                       (- (float-time) (plist-get state :start))))
                               (funcall (plist-get state :callback) id nil)))))
                       (lambda (why)
                         (unless done
                           (setq done t)
                           (drover-remote--clone-fail xid why))))
            (error (drover-remote--clone-fail xid (drover-error-message err)))))))))

(defun drover-remote--clone-drop (connection)
  "Fail the clones received from the peer of CONNECTION, whose stream ended."
  (let ((ended nil))
    (maphash (lambda (xid state)
               (when-let* ((peer (drover-remote--peer (plist-get state :peer))))
                 (when (memq (drover-remote--peer-connection peer) (list nil connection))
                   (push xid ended))))
             drover-remote--clones)
    (dolist (xid ended)
      (drover-remote--clone-fail xid "the link ended"))))

;;;;; Where clones come from

(defun drover-remote--clone-origins-file ()
  "Return the file keeping where the clones this host received come from."
  (expand-file-name "clones.eld" drover-state-directory))

(defun drover-remote--clone-origins ()
  "Return where the clones this host received come from, newest first.
A list of (ENGINE ID ORIGIN TIME TITLE), ORIGIN a link; nil when the
file does not read."
  (let ((file (drover-remote--clone-origins-file)))
    (when (file-readable-p file)
      (let ((value (ignore-errors
                     (with-temp-buffer
                       (insert-file-contents file)
                       (read (current-buffer))))))
        (and (listp value)
             (seq-filter (lambda (entry)
                           (and (consp entry) (symbolp (nth 0 entry)) (stringp (nth 1 entry))
                                (stringp (nth 2 entry))))
                         value))))))

(defun drover-remote--clone-note (engine id origin title)
  "Note that conversation ID of ENGINE here is a clone of ORIGIN, a link.
TITLE is the original's.  The newest `drover-remote-clone-origins' are kept."
  (when (stringp origin)
    (let ((entries (cons (list engine id origin (float-time) title)
                         (seq-remove (lambda (entry) (and (eq (nth 0 entry) engine) (equal (nth 1 entry) id)))
                                     (drover-remote--clone-origins))))
          (file (drover-remote--clone-origins-file)))
      (make-directory (file-name-directory file) t)
      (with-temp-file file
        (let ((print-length nil) (print-level nil))
          (insert ";; Where the clones this host received come from, newest first.\n")
          (prin1 (seq-take entries drover-remote-clone-origins) (current-buffer))
          (insert "\n"))))))

(defun drover-remote-clone-origin (session)
  "Return the link to the conversation SESSION's was cloned from, or nil.
For a session of this host cloned from another host."
  (when-let* (((null (drover-session-host session)))
              (engine (drover-session-engine session))
              (id (drover-session-engine-id session)))
    (nth 2 (seq-find (lambda (entry) (and (eq (nth 0 entry) engine) (equal (nth 1 entry) id)))
                     (drover-remote--clone-origins)))))

;;;###autoload
(defun drover-remote-open-origin (session)
  "Open the conversation SESSION, a clone this host received, was cloned from.
Interactively, SESSION is the session at point."
  (interactive (list (drover-session-at-point)))
  (require 'drover-links)
  (let ((origin (or (drover-remote-clone-origin session)
                    (user-error "%s is not a clone this host received"
                                (drover-session-display-title session)))))
    (drover-links-open (or (drover-links-parse (string-remove-prefix "agent-session:" origin))
                           (user-error "Not a link: %s" origin)))))

;;;;; Answering peers

(defun drover-remote--on-clone-where (peer message reply)
  "Tell PEER, through REPLY, where a clone run in MESSAGE's directory goes here.
Only for a peer of full access, which may clone here, never a viewer."
  (if (or (drover-remote--viewer-p peer) (not (eq (drover-remote--access peer) 'full)))
      (funcall reply nil (drover-remote--refuse-action peer "clone" (format "%s has %s access, not full"
                                                                            (drover-remote--label peer)
                                                                            (drover-remote--access peer))))
    (pcase-let ((`(,directory . ,exists)
                 (drover-remote--clone-map peer (drover-remote--line (plist-get message :directory) 1024)
                                           (drover-remote--line (plist-get message :home) 1024))))
      (funcall reply (list :directory (or directory :false) :exists (if exists t :false))))))

(defun drover-remote--on-clone (peer message reply)
  "Receive from PEER a clone of the conversation MESSAGE describes, run here.
REPLY answers once it is a conversation of this host, with its
identifier, or tells why not.  Only for a peer of full access: a clone
writes this host's files and makes a conversation of its."
  (let ((description (drover-remote--clone-description message))
        (directory (drover-remote--line (plist-get message :target) 1024)))
    (cond
     ((drover-remote--viewer-p peer)
      (funcall reply nil (drover-remote--refuse-action peer "clone" (format "%s owns no conversations"
                                                                            (drover-remote--label peer)))))
     ((not (eq (drover-remote--access peer) 'full))
      (funcall reply nil (drover-remote--refuse-action peer "clone" (format "%s has %s access, not full"
                                                                            (drover-remote--label peer)
                                                                            (drover-remote--access peer)))))
     ((stringp description) (funcall reply nil description))
     ((not (and directory (file-name-absolute-p directory) (file-directory-p directory)))
      (funcall reply nil (format "no directory %s here" (or directory "named"))))
     ((gethash (plist-get description :x) drover-remote--clones)
      (funcall reply nil "it is being cloned here already"))
     (t
      (drover-remote--clone-receive peer description (file-name-as-directory directory)
                                    (lambda (id why)
                                      (if id
                                          (funcall reply (list :id id))
                                        (funcall reply nil why))))))))

;;;;; The command

(defun drover-remote--clone-targets (session)
  "Return the hosts the conversation of SESSION may be cloned to now.
An alist (NAME . PEER), PEER nil for this host: this host for another
host's session, whose engine clones here; for this host's, the peers
connected, cloning, that grant this host full access."
  (let ((engine (drover-session-engine session))
        (id (drover-session-engine-id session)))
    (when (and (memq engine drover-remote--clone-engines) (stringp id) (not (drover-session-parent session)))
      (if-let* ((host (drover-session-host session)))
          (when-let* ((peer (drover-remote--peer host))
                      ((eq (drover-remote--peer-state peer) 'open))
                      ((drover-remote--clone-engine engine :import t)))
            (list (cons drover-host nil)))
        (when (drover-remote--clone-engine engine :export t)
          (delq nil (mapcar (lambda (peer)
                              (and (eq (drover-remote--peer-state peer) 'open)
                                   (not (drover-remote--viewer-p peer))
                                   (eq (drover-remote--peer-granted peer) 'full)
                                   (cons (drover-remote--peer-name peer) peer)))
                            (drover-remote--peers))))))))

(defun drover-remote--clone-why-not (session)
  "Return why the conversation of SESSION is cloned nowhere now, a line."
  (let ((engine (drover-session-engine session))
        (host (drover-session-host session)))
    (cond
     ((not (memq engine drover-remote--clone-engines))
      (format "%s conversations are not cloned" (drover-remote--engine-label engine)))
     ((not (stringp (drover-session-engine-id session))) "Its conversation is not known yet")
     ((drover-session-parent session) "A subagent is not cloned alone")
     (host
      (let ((peer (drover-remote--peer host)))
        (cond ((not (and peer (eq (drover-remote--peer-state peer) 'open))) (format "%s is not connected" host))
              (t (format "This host clones no %s conversation" (drover-remote--engine-label engine))))))
     ((not (drover-remote--peers)) "No other host is configured")
     (t "No connected host clones here, granting this host full access"))))

(defun drover-remote--clone-wait (done progress)
  "Wait in the command until DONE, a cons, holds its value in its car.
PROGRESS returns a line telling how far it went, shown every second.
Return non-nil once done, nil when \\[keyboard-quit] stopped waiting."
  (let ((shown 0))
    (condition-case nil
        (progn
          (while (not (car done))
            (when (> (- (float-time) shown) 1)
              (setq shown (float-time))
              (drover-message "%s" (funcall progress)))
            (accept-process-output nil 0.02))
          t)
      (quit nil))))

(defun drover-remote--clone-progress (title host bytes size)
  "Return how a clone of TITLE to HOST goes, BYTES of SIZE sent."
  (format "Cloning %s to %s... %s of %s (C-g: go on in the background)"
          (drover-bound-line title 40) host
          (file-size-human-readable (or bytes 0)) (file-size-human-readable (or size 0))))

(defun drover-remote--clone-here (session)
  "Clone SESSION, of another host, here, asking in which directory.
Its host exports the conversation, this host takes it in pieces and its
engine makes it a conversation of this host, which opens once done; a
wait stopped with \\[keyboard-quit] goes on in the background."
  (let* ((peer (drover-remote--peer (drover-session-host session)))
         (label (drover-remote--label peer))
         (title (drover-session-display-title session)))
    (drover-message "Asking %s for %s..." label (drover-bound-line title 40))
    (pcase-let* ((`(,reply ,error)
                  (drover-remote--wait peer (list :op "clone-export" :key (drover-remote--wire-key session))
                                       drover-remote-clone-timeout))
                 (description (if error
                                  (user-error "%s did not export %s: %s" label (drover-bound-line title 40) error)
                                (drover-remote--clone-description reply))))
      (when (stringp description)
        (user-error "%s exported %s, which this host cannot take: %s" label (drover-bound-line title 40)
                    description))
      (let* ((xid (plist-get description :x))
             (mapped (drover-remote--clone-map peer (plist-get description :directory)
                                               (plist-get description :home)))
             (directory (condition-case quit
                            (read-directory-name (format "Clone %s into: " (drover-bound-line title 40))
                                                 (and (cdr mapped) (car mapped)) nil t)
                          (quit (when-let* ((connection (drover-remote--peer-connection peer)))
                                  (drover-remote--send connection (list :t "clone-end" :x xid)))
                                (signal (car quit) (cdr quit)))))
             (done (list nil)))
        (unless (file-directory-p directory)
          (user-error "No directory %s" directory))
        (drover-remote--clone-receive peer description (file-name-as-directory (expand-file-name directory))
                                      (lambda (id why) (setcar done (if id (list :id id) (list :failure why)))))
        (drover-remote--clone-finish
         done (lambda () (drover-remote--clone-progress
                          title drover-host (plist-get (gethash xid drover-remote--clones) :received)
                          (plist-get description :size)))
         (lambda (id)
           (drover-message "Cloned %s here, from %s" (drover-bound-line title 40) label)
           (require 'drover-links)
           (drover-links-open (list :engine (plist-get description :engine) :id id :host nil)))
         (lambda (why) (format "Could not clone %s here: %s" (drover-bound-line title 40) why)))))))

(defun drover-remote--clone-finish (done progress then else)
  "Wait for DONE, telling PROGRESS; then call THEN with the clone's identifier.
On failure, warn with what ELSE returns of why.  A wait stopped with
\\[keyboard-quit] reports the outcome once it comes, without opening."
  (if (drover-remote--clone-wait done progress)
      (pcase (car done)
        (`(:id ,id) (funcall then id))
        (`(:failure ,why) (drover-message "%s" (funcall else why))))
    (drover-message "The clone goes on in the background")
    (let ((timer nil))
      (setq timer (run-at-time 1 1 (lambda ()
                                     (drover-with-reporting "clone"
                                       (when (car done)
                                         (cancel-timer timer)
                                         (pcase (car done)
                                           (`(:id ,_) (drover-message "%s" (funcall progress)))
                                           (`(:failure ,why) (drover-warn "%s" (funcall else why))))))))))))

(defun drover-remote--clone-there (session peer)
  "Clone SESSION, of this host, to PEER, asking in which of its directories.
PEER suggests one; this host exports the conversation, PEER takes it in
pieces and its engine makes it a conversation of PEER's, which opens
here once done, through PEER, as opening any of its sessions does."
  (let* ((label (drover-remote--label peer))
         (title (drover-session-display-title session))
         (directory (drover-session-directory session)))
    (pcase-let* ((`(,where ,error)
                  (drover-remote--wait peer (list :op "clone-where" :directory (or directory :false)
                                                  :home (or (drover-remote--clone-home-relative directory) :false))
                                       drover-remote-open-timeout))
                 (suggested (and (null error) (stringp (plist-get where :directory))
                                 (drover-remote--line (plist-get where :directory) 1024))))
      (when error
        (user-error "%s takes no clone: %s" label error))
      (let* ((target (string-trim (read-string (format "Clone %s into, on %s: " (drover-bound-line title 40) label)
                                               suggested)))
             (described (list nil))
             (done (list nil)))
        (when (string-empty-p target)
          (user-error "A clone needs a directory"))
        (drover-remote--export session (drover-remote--peer-name peer)
                               (lambda (description why) (setcar described (or description why))))
        (unless (drover-remote--clone-wait described (lambda () (format "Exporting %s..." (drover-bound-line title 40))))
          (user-error "Stopped exporting %s" (drover-bound-line title 40)))
        (when (stringp (car described))
          (user-error "Could not export %s: %s" (drover-bound-line title 40) (car described)))
        (let ((description (car described)))
          (drover-remote--request
           peer (append (list :op "clone" :target target) description)
           (lambda (reply error)
             (setcar done (if error
                              (list :failure error)
                            (list :id (drover-remote--line (plist-get reply :id) 128)))))
           (+ (float-time) drover-remote-clone-timeout) t)
          (drover-remote--clone-finish
           done (lambda () (drover-remote--clone-progress
                            title label (plist-get (gethash (plist-get description :x) drover-remote--exports) :served)
                            (plist-get description :size)))
           (lambda (id)
             (drover-remote--clone-open-there peer (drover-session-engine session) id title))
           (lambda (why) (format "Could not clone %s to %s: %s" (drover-bound-line title 40) label why))))))))

(defun drover-remote--clone-open-there (peer engine id title)
  "Open PEER's conversation ID of ENGINE, a clone of TITLE, once PEER lists it.
Waited for in the command, `drover-remote-open-timeout' seconds at most
\(see `drover-remote--await')."
  (let ((label (drover-remote--label peer))
        (found nil))
    (drover-remote--await peer
                          (lambda ()
                            (setq found (seq-find (lambda (record)
                                                    (and (eq (drover-session-engine record) engine)
                                                         (equal (drover-session-engine-id record) id)))
                                                  (hash-table-values (drover-remote--peer-records peer)))))
                          drover-remote-open-timeout)
    (if found
        (progn (drover-message "Cloned %s to %s" (drover-bound-line title 40) label)
               (drover-open found))
      (drover-message "Cloned %s to %s: %s" (drover-bound-line title 40) label
                      (drover-remote--clone-link (drover-remote--peer-name peer) engine id)))))

(defun drover-remote--clone (session check)
  "Clone the conversation of SESSION to another host, asking which.
With CHECK, return non-nil when there is a host to clone it to now.
For `drover-clone-function'."
  (let ((targets (drover-remote--clone-targets session)))
    (cond
     (check targets)
     ((null targets) (user-error "%s" (drover-remote--clone-why-not session)))
     (t
      (let* ((name (completing-read (format-prompt "Clone %s to host" (caar targets)
                                                   (drover-bound-line (drover-session-display-title session) 40))
                                    (mapcar #'car targets) nil t nil nil (caar targets)))
             (target (assoc name targets)))
        (unless target
          (user-error "No host %s to clone to" name))
        (if (cdr target)
            (drover-remote--clone-there session (cdr target))
          (drover-remote--clone-here session)))))))

;;;; New sessions on peers

;; The prompt's new sessions on another host: what a peer starts, its
;; engines' agents, models and defaults, are the peer's, asked of it
;; (`catalogs'), and so are the directories completed there (`ls',
;; names alone); the peer starts the session through its own backend,
;; without a window, hands it the prompt, and answers its key (`new'),
;; which opens here once its records list it.  A peer of `act' access
;; may start sessions, as it may send prompts and resume conversations.

(declare-function drover-new-session "drover-keys" (directory backend &optional elsewhere))
(defvar drover-prompt-remote-functions)
(defvar drover-new-session-elsewhere-function)
(declare-function drover-new-session-here "drover-keys" (&optional session))

(defcustom drover-remote-new-timeout 60
  "Seconds a session started on another host may take to start there.
Its host answers once its backend made the session and took its
prompt: a front end starting a terminal, or a service fetching its
catalogs first, may take a while."
  :type 'number
  :group 'drover-remote)

(defcustom drover-remote-catalog-timeout 10
  "Seconds this host waits for its engines' defaults, telling a peer its catalogs.
An engine whose defaults did not come by then tells the models it
remembers, and no agent, since reading more would wait for them."
  :type 'number
  :group 'drover-remote)

(defcustom drover-remote-catalog-ttl 300
  "Seconds what a peer told of the sessions it starts is used as it is.
Past them it is still used, and asked again meanwhile."
  :type 'number
  :group 'drover-remote)

(defconst drover-remote-catalog-models 1000
  "Models of an engine at most a host tells its peers.")

(defconst drover-remote-ls-limit 2000
  "Entries of a directory at most a host looks at, listing it for a peer.
It tells the subdirectories among them alone, by name.")

(defconst drover-remote-listing-ttl 30
  "Seconds the subdirectories a peer listed are used without asking again.")

(defconst drover-remote-catalog-failed-ttl 10
  "Seconds a peer that did not tell its catalogs is not asked again.")

(defvar drover-remote--catalogs (make-hash-table :test #'equal)
  "What peers told of the sessions they start, by (NAME LOCAL DIRECTORY).
LOCAL is a directory of this host whose counterpart there was asked,
DIRECTORY one there whose engines' catalogs were, either nil; (NAME nil
nil) holds what NAME told last of what it starts and of its home.  Each
entry is a plist: :time, when told or failed, :data, the answer
decoded, :failed, why it failed, :waiting, the callbacks awaiting the
answer asked.")

(defvar drover-remote--listings (make-hash-table :test #'equal)
  "Subdirectories of peers' directories by (NAME . DIRECTORY), as (TIME . NAMES).")

(defvar drover-remote--told-models (make-hash-table :test #'equal)
  "Models this host told its peers of, by (ENGINE PROVIDER-ID . ID).
A session a peer starts on one of them runs this host's record of it,
with the names its front ends take for it.")

;;;;; There, starting sessions for peers

(defun drover-remote--target-label (backend engine)
  "Return how a new session of BACKEND running ENGINE reads, unlabelled."
  (let ((label (drover-backend-label backend))
        (engine-label (drover-remote--engine-label engine)))
    (if (string= label engine-label)
        (format "%s session" label)
      (format "%s session (%s)" label engine-label))))

(defvar drover-remote--located (make-hash-table :test #'eq)
  "Whether the features of front ends not loaded are installed, by feature.
Each is (TIME . FOUND), looked for again ten minutes later: looking a
library up in `load-path' costs milliseconds a time.")

(defun drover-remote--installed-p (feature)
  "Return non-nil when FEATURE is loaded, or `locate-library' finds it."
  (or (featurep feature)
      (let ((known (gethash feature drover-remote--located)))
        (if (and known (< (- (float-time) (car known)) 600))
            (cdr known)
          (let ((found (and (locate-library (symbol-name feature)) t)))
            (puthash feature (cons (float-time) found) drover-remote--located)
            found)))))

(defun drover-remote--startable ()
  "Return the sessions this host starts for its peers, as plists.
Each is (:backend BACKEND :engine ENGINE :label LABEL :feature FEATURE):
those of `drover-prompt-new-targets', in its order, the user's
preference, that this host can start, then those of the other backends
registered that start sessions, one per engine.  An entry can be
started when its backend is registered here, starts sessions and runs
its engine; or, the option set by the user, when its front end is
installed, which starting it loads.  Its standard value names every
front end drover knows: a host that never set it up would offer a
harness it may not have set up."
  (let ((targets nil)
        (chosen (not (equal drover-prompt-new-targets
                            (eval (car (get 'drover-prompt-new-targets 'standard-value)) t)))))
    (cl-flet ((add (backend engine label feature)
                (unless (seq-find (lambda (target) (and (eq (plist-get target :backend) backend)
                                                         (eq (plist-get target :engine) engine)))
                                  targets)
                  (push (list :backend backend :engine engine :label label :feature feature) targets))))
      (dolist (entry drover-prompt-new-targets)
        (let ((backend (plist-get entry :backend))
              (engine (plist-get entry :engine))
              (feature (plist-get entry :feature)))
          (when (and backend engine (symbolp backend) (symbolp engine) (symbolp feature)
                     (if (memq backend (drover-backends))
                         ;; Registered, its backend tells what it starts.
                         (and (functionp (drover-backend-property backend :create))
                              (not (drover-backend-property backend :remote))
                              (memq engine (drover-with-reporting "remote targets"
                                             (drover-backend-engines backend))))
                       (and chosen (or (null feature) (drover-remote--installed-p feature)))))
            (add backend engine
                 (or (drover-remote--plain (plist-get entry :label))
                     (drover-remote--target-label backend engine))
                 feature))))
      (dolist (backend (drover-backends))
        (when (and (functionp (drover-backend-property backend :create))
                   (not (drover-backend-property backend :remote)))
          (dolist (engine (drover-with-reporting "remote targets" (drover-backend-engines backend)))
            (when (symbolp engine)
              (add backend engine (drover-remote--target-label backend engine) nil))))))
    (nreverse targets)))

(defun drover-remote--wire-model (engine model)
  "Return MODEL, a `drover-model' of ENGINE, as it travels to a peer.
With the identity it shares with the same model of other providers
\(:lid, see `drover-selection-id') and the provider serving it (:sp,
see `drover-selection-provider'), for a peer to offer a model once and
its providers apart, as the prompt does, without this host's aliases
nor its engines' names of providers."
  (list :p (or (drover-remote--plain (drover-model-provider-id model)) :false)
        :pn (or (drover-remote--plain (drover-model-provider-name model)) :false)
        :id (or (drover-remote--plain (drover-model-id model)) "")
        :lid (or (drover-remote--plain (drover-selection-id model)) :false)
        :sp (or (drover-remote--plain (drover-selection-provider engine model)) :false)
        :n (or (drover-remote--plain (drover-model-name model)) :false)
        :v (vconcat (mapcar (lambda (variant)
                              (vector (symbol-name (car variant))
                                      (or (drover-remote--plain (plist-get (cdr variant) :effort)) :false)))
                            (seq-take (seq-filter (lambda (variant) (and (consp variant) (symbolp (car variant))))
                                                  (drover-model-variants model))
                                      16)))
        :dv (if (and (drover-model-default-variant model) (symbolp (drover-model-default-variant model)))
                (symbol-name (drover-model-default-variant model))
              :false)
        :vk (if (drover-model-variants-known model) t :false)
        :en (vconcat (mapcar #'symbol-name (seq-take (seq-filter #'symbolp (drover-model-engines model)) 8)))))

(defun drover-remote--tell-model (engine model)
  "Note that this host told its peers of MODEL, of ENGINE.
Return MODEL as it travels."
  (when (> (hash-table-count drover-remote--told-models) (* 8 drover-remote-catalog-models))
    (clrhash drover-remote--told-models))
  (puthash (cons engine (drover-model-key model)) model drover-remote--told-models)
  (drover-remote--wire-model engine model))

(defun drover-remote--engine-catalog (engine directory answer)
  "Return what this host tells of ENGINE's new sessions in DIRECTORY.
ANSWER is (DEFAULTS) once ENGINE's :defaults answered, else nil: an
engine whose defaults did not come tells only the models it remembers,
since reading its catalogs would wait for them, unless its defaults
read local files alone (:volatile).  It tells its agents, its models
and what a session started without a choice runs."
  (let* ((ready (or (consp answer) (drover-engine-property engine :volatile)))
         (resolved (drover-with-reporting "remote catalogs"
                     ;; Before the defaults come, the directory still names its project.
                     (let ((default-directory (if (and (stringp directory) (file-directory-p directory))
                                                  (file-name-as-directory directory)
                                                default-directory)))
                       (drover-engine-resolve engine (car-safe answer) nil nil nil))))
         (agents (when-let* ((function (and ready (drover-engine-property engine :agents))))
                   (drover-with-reporting "remote catalogs" (funcall function directory))))
         (models (drover-with-reporting "remote catalogs"
                   (if ready (drover--engine-models engine directory) (drover-remembered-models engine))))
         (model (plist-get resolved :model))
         (variant (plist-get resolved :variant)))
    (list :e (symbol-name engine)
          :agents (vconcat (mapcar #'substring-no-properties
                                   (seq-take (seq-filter (lambda (agent) (and (stringp agent) (< (length agent) 200)))
                                                         agents)
                                             100)))
          :models (vconcat (mapcar (lambda (model) (drover-remote--tell-model engine model))
                                   (seq-take (seq-filter #'drover-model-p models) drover-remote-catalog-models)))
          :default (list :a (or (drover-remote--plain (plist-get resolved :agent)) :false)
                         :m (if (drover-model-p model) (drover-remote--tell-model engine model) :false)
                         :v (if (and variant (symbolp variant)) (symbol-name variant) :false)))))

(defun drover-remote--engine-defaults (engines directory callback)
  "Call CALLBACK once with what ENGINES' :defaults deliver for DIRECTORY.
Its argument is an alist (ENGINE . ANSWER), ANSWER (DEFAULTS) for an
engine whose defaults came, nil for one whose did not within
`drover-remote-catalog-timeout' seconds or which has none."
  (let ((answers (mapcar #'list engines))
        (left (length engines))
        (done nil)
        (timer nil))
    (cl-labels ((finish ()
                  (unless done
                    (setq done t)
                    (when timer (cancel-timer timer))
                    (funcall callback answers)))
                (take (engine defaults)
                  (let ((cell (assq engine answers)))
                    (unless (or done (cdr cell))
                      (setcdr cell (list defaults))
                      (when (zerop (cl-decf left))
                        (finish))))))
      (setq timer (run-at-time drover-remote-catalog-timeout nil
                               (lambda () (drover-with-reporting "remote catalogs" (finish)))))
      (dolist (engine engines)
        (let ((function (drover-engine-property engine :defaults)))
          (if (not function)
              (progn (setcdr (assq engine answers) nil)
                     (when (zerop (cl-decf left)) (finish)))
            (condition-case nil
                (funcall function directory
                         (lambda (defaults)
                           (drover-with-reporting "remote catalogs"
                             (take engine defaults))))
              (error (when (zerop (cl-decf left)) (finish)))))))
      (when (null engines)
        (finish)))))

(defun drover-remote--new-allowed (peer action)
  "Return why PEER's access refuses ACTION, a line told PEER, or nil."
  (unless (drover-remote--allows-p (drover-remote--access peer) "new")
    (drover-remote--refuse-action peer action (format "%s has %s access, which starts no session"
                                                      (drover-remote--label peer)
                                                      (drover-remote--access peer)))))

(defun drover-remote--on-catalogs (peer message reply)
  "Tell PEER, through REPLY, what this host starts for it, as MESSAGE asks.
What it starts, by backend and engine, and this host's home; with
:local, a directory of PEER's, where its counterpart is here, as
`drover-remote--clone-map' finds it; with :directory, one of this host's,
the agents, models and defaults of its engines there.  For a peer that
may start sessions here."
  (if-let* ((why (drover-remote--new-allowed peer "list what it starts")))
      (funcall reply nil why)
    (let* ((targets (drover-remote--startable))
           (local (drover-remote--line (plist-get message :local) 1024))
           (where (and local (drover-remote--clone-map
                              peer local (drover-remote--line (plist-get message :home) 1024))))
           (asked (drover-remote--line (plist-get message :directory) 1024))
           (directory (and asked (file-name-absolute-p asked)
                           (file-name-as-directory (expand-file-name asked))))
           (answer (list :home (file-name-as-directory (expand-file-name "~"))
                         :where (or (car where) :false)
                         :exists (if (cdr where) t :false)
                         :targets (vconcat (mapcar (lambda (target)
                                                     (list :b (symbol-name (plist-get target :backend))
                                                           :e (symbol-name (plist-get target :engine))
                                                           :l (plist-get target :label)))
                                                   targets)))))
      (cond
       ((not asked) (funcall reply answer))
       ((not (and directory (file-directory-p directory)))
        (funcall reply (append answer (list :directory (or directory asked) :missing t))))
       (t
        (drover-remote--engine-defaults
         (delete-dups (mapcar (lambda (target) (plist-get target :engine)) targets))
         directory
         (lambda (answers)
           (funcall reply
                    (append answer
                            (list :directory directory
                                  :engines (vconcat (delq nil (mapcar (pcase-lambda (`(,engine . ,answer))
                                                                        (drover-with-reporting "remote catalogs"
                                                                          (drover-remote--engine-catalog
                                                                           engine directory answer)))
                                                                      answers)))))))))))))

(defun drover-remote--on-ls (peer message reply)
  "Tell PEER, through REPLY, the subdirectories of the directory MESSAGE names.
Their names alone, sorted, of the first `drover-remote-ls-limit'
entries: nothing of what files hold.  For a peer that may start
sessions here, in a directory it chooses."
  (let* ((asked (drover-remote--line (plist-get message :directory) 1024))
         (directory (and asked (file-name-absolute-p asked)
                         (file-name-as-directory (expand-file-name asked)))))
    (cond
     ((when-let* ((why (drover-remote--new-allowed peer "list directories")))
        (funcall reply nil why)
        t))
     ((not (and directory (file-directory-p directory)))
      (funcall reply (list :directory (or directory asked :false) :missing t)))
     (t
      (let* ((entries (condition-case nil
                          (directory-files directory nil nil t drover-remote-ls-limit)
                        (error nil)))
             (names (seq-filter (lambda (name)
                                  (and (not (member name '("." "..")))
                                       (<= (length name) 255)
                                       (file-directory-p (expand-file-name name directory))))
                                entries)))
        (funcall reply (list :directory directory
                             :dirs (vconcat (sort names #'string<))
                             :truncated (if (>= (length entries) drover-remote-ls-limit) t :false))))))))

(defun drover-remote--told-model (engine provider id)
  "Return this host's model PROVIDER's ID for ENGINE, as a peer names it.
This host's record of it when told to peers or remembered, else one
made from its names, its variants unknown."
  (let ((key (cons provider id)))
    (or (gethash (cons engine key) drover-remote--told-models)
        (seq-find (lambda (model) (equal (drover-model-key model) key))
                  (drover-with-reporting "remote new" (drover-remembered-models engine)))
        (drover-model-create :provider-id provider :id id :variants-known nil
                             :engines (drover-model-engines-for provider id)))))

(defun drover-remote--new-args (message)
  "Return what the request MESSAGE asks to start, checked, as a plist.
A line tells why it cannot be started here.  With MESSAGE's :handoff
true, the lines /handoff of its prompt are replaced with this host's
instruction, as an action `send' has them (see
`drover-remote-handoff-expand')."
  (let* ((backend (drover-remote--symbol (plist-get message :b)))
         (engine (drover-remote--symbol (plist-get message :e)))
         (target (and backend engine
                      (seq-find (lambda (target) (and (eq (plist-get target :backend) backend)
                                                      (eq (plist-get target :engine) engine)))
                                (drover-remote--startable))))
         (asked (drover-remote--line (plist-get message :directory) 1024))
         (directory (and asked (file-name-absolute-p asked)
                         (file-name-as-directory (expand-file-name asked))))
         (text (plist-get message :text))
         ;; A peer holding no instruction, as a phone, has its lines /handoff replaced here.
         (handoff (eq (plist-get message :handoff) t))
         (model (plist-get message :model))
         (agent (drover-remote--line (plist-get message :agent) 200))
         (files (and (not (memq (plist-get message :files) '(nil :false)))
                     (drover-remote--check-files (plist-get message :files)))))
    (cond
     ((not target)
      (format "this host starts no %s session" (drover-bound-line (format "%s/%s" (plist-get message :b)
                                                                          (plist-get message :e))
                                                                  80)))
     ((not (and directory (file-directory-p directory)))
      (format "no directory %s here" (or asked "named")))
     ((not (or (memq text '(nil :false))
               (and (stringp text) (<= (length text) drover-remote-prompt-limit))))
      "a prompt too long")
     ((not (or (memq model '(nil :false))
               (and (vectorp model) (= (length model) 2)
                    (or (eq (aref model 0) :false) (drover-remote--line (aref model 0) 200))
                    (drover-remote--line (aref model 1) 200))))
      "a model of no known shape")
     ((stringp files) files)
     ((and files (not (stringp text))) "files without a prompt")
     (t
      (list :target target :directory directory :files files
            :text (and (stringp text) (not (string-blank-p text))
                       (if handoff
                           (progn (require 'drover-remote-handoff)
                                  (drover-remote-handoff-expand text))
                         text))
            :agent (and agent (not (string-empty-p agent)) agent)
            :model (and (vectorp model)
                        (drover-remote--told-model engine
                                                   (and (stringp (aref model 0))
                                                        (drover-remote--line (aref model 0) 200))
                                                   (drover-remote--line (aref model 1) 200)))
            :variant (drover-remote--symbol (plist-get message :variant))
            ;; A peer telling nothing, as a phone, starts what its user picks.
            :picked (not (eq (plist-get message :picked) :false))
            :title (let ((title (drover-remote--line (plist-get message :title))))
                     (and title (not (string-empty-p title)) title)))))))

(defun drover-remote--new-reply (reply answer)
  "Answer ANSWER, the outcome of a `new', through REPLY: a failure as an error."
  (if-let* ((why (plist-get answer :failure)))
      (funcall reply nil why)
    (funcall reply answer)))

(defun drover-remote--on-new (state peer message reply)
  "Start for PEER the session MESSAGE asks, answering through REPLY once started.
STATE is the remote layer's.  The request's identifier has it started
once, asked again after its stream ended."
  (let* ((id (plist-get message :id))
         (known (and (stringp id) (gethash id (drover-remote--state-outcomes state)))))
    (cond
     ((when-let* ((why (drover-remote--new-allowed peer "start a session")))
        (funcall reply nil why)
        t))
     ((not (and (stringp id) (string-match-p drover-remote--id-regexp id)))
      (funcall reply nil "no identifier"))
     ((and known (car known)) (drover-remote--new-reply reply (cdr known)))
     (known (setcdr known (cons reply (cdr known))))
     (t
      (let ((args (drover-remote--new-args message)))
        (when (and (consp args) (plist-get args :files))
          (setq args (drover-remote--args-keeping-files peer id args)))
        (if (stringp args)
            (funcall reply nil (drover-remote--refuse-action peer "start a session" args))
          (drover-remote--begin-outcome state id reply)
          (drover-remote--start-new state peer id args)))))))

(defun drover-remote--new-send (session text paths)
  "Hand TEXT to the backend of SESSION, just started, as the prompt does.
With the files of PATHS, kept here, as its attachments or named in the
text (see `drover-remote--prompt-of').  Its :send waits for SESSION to
be ready.  Return why it did not take it, a line, or nil."
  (let ((send (drover-backend-property session :send)))
    (if (not (functionp send))
        "its backend takes no prompt"
      (condition-case err
          (save-window-excursion
            (save-current-buffer
              (drover-quietly
                (pcase-let ((`(,text . ,attachments) (drover-remote--prompt-of session text paths)))
                  (if attachments
                      (funcall send session text nil attachments)
                    (funcall send session text nil)))
                nil)))
        (error (drover-error-message err))))))

(defun drover-remote--start-new (state peer id args)
  "Start for PEER the session ARGS describe, answering request ID once started.
From a timer: its front end is required, its engine's defaults fetched,
then its backend's :create starts it in no window (a Ghostel terminal
goes to spyglass's parking frame once a peer mirrors it), and its
prompt is handed to it.  STATE's outcome of ID is its key, title and
engine's identifier, or why it did not start, within
`drover-remote-new-timeout' seconds."
  (let* ((target (plist-get args :target))
         (backend (plist-get target :backend))
         (engine (plist-get target :engine))
         (directory (plist-get args :directory))
         (state-link (drover-link state))
         (peer-link (drover-link peer))
         (timer nil)
         (done nil))
    (drover-remote--event peer 'new "starting a %s in %s" (plist-get target :label) directory)
    (cl-labels ((finish (answer)
                  (unless done
                    (setq done t)
                    (when timer (cancel-timer timer))
                    (let ((state (drover-linked state-link))
                          (peer (drover-linked peer-link)))
                      (drover-remote--event peer 'new "%s"
                                            (if (plist-get answer :failure)
                                                (format "did not start a %s: %s" (plist-get target :label)
                                                        (plist-get answer :failure))
                                              (format "started %s" (plist-get answer :title))))
                      (let ((entry (gethash id (drover-remote--state-outcomes state))))
                        (unless (car entry)
                          (puthash id (cons t answer) (drover-remote--state-outcomes state))
                          (dolist (reply (cdr entry))
                            (drover-with-reporting "remote new"
                              (drover-remote--new-reply reply answer))))))))
                (fail (why)
                  (finish (list :failure (or (drover-bound-line (format "%s" why)) "failed"))))
                (started (session)
                  (drover-with-reporting "remote new"
                    (if (not (drover-session-p session))
                        (fail "its backend told no session")
                      (let* ((key (drover-session-key session))
                             (unsent (and (plist-get args :text)
                                          (drover-remote--new-send session (plist-get args :text)
                                                                   (plist-get args :paths)))))
                        (finish (list :key (vector (symbol-name (car key)) (drover-remote--wire-id (cdr key)))
                                      :title (or (drover-remote--plain (drover-session-display-title session)) "")
                                      :engine (symbol-name engine)
                                      :eid (or (drover-remote--wire-id (drover-session-engine-id session)) :false)
                                      :unsent (or unsent :false)))))))
                (create (defaults)
                  (unless done
                    (condition-case err
                        (save-window-excursion
                          (save-current-buffer
                            (drover-quietly
                              (let* ((resolved (drover-selection-resolve
                                                engine args
                                                (drover-engine-resolve engine defaults (plist-get args :agent) nil nil)
                                                (drover--engine-models engine directory) t))
                                     (failure (plist-get resolved :failure)))
                                (if failure (fail failure)
                                  (funcall (drover-backend-property backend :create)
                                           directory engine
                                           (append (plist-get resolved :options)
                                                   (list :title (plist-get args :title) :defaults defaults
                                                         :picked (plist-get args :picked) :hidden t))
                                           #'started
                                           (lambda (why) (drover-with-reporting "remote new" (fail why)))))))))
                      (error (fail (drover-error-message err)))))))
      (setq timer (run-at-time drover-remote-new-timeout nil
                               (lambda () (drover-with-reporting "remote new" (fail "it did not start in time")))))
      (run-at-time 0 nil
                   (lambda ()
                     (drover-with-reporting "remote new"
                       (condition-case err
                           (progn
                             (when-let* ((feature (plist-get target :feature)))
                               (require feature))
                             (if (not (and (memq backend (drover-backends))
                                           (functionp (drover-backend-property backend :create))
                                           (memq engine (drover-backend-engines backend))))
                                 (fail (format "%s starts no %s session here" (drover-backend-label backend)
                                               (drover-remote--engine-label engine)))
                               (drover-remote--engine-defaults
                                (list engine) directory
                                (lambda (answers) (create (car (alist-get engine answers)))))))
                         (error (fail (drover-error-message err))))))))))

;;;;; Here, starting sessions on peers

(defun drover-remote--new-refusal (peer)
  "Return why PEER starts no session for this host now, a line, or nil."
  (if (not peer)
      "Not a peer"
    (let ((label (drover-remote--label peer))
          (granted (or (drover-remote--peer-granted peer) 'read)))
      (cond
       ((drover-remote--viewer-p peer) (format "%s owns no sessions" label))
       ((not (eq (drover-remote--peer-state peer) 'open)) (format "%s is not connected" label))
       ((not (drover-remote--allows-p granted "new"))
        (format "%s grants this host %s access, which starts no session" label granted))))))

(defun drover-remote--new-peers ()
  "Return the peers starting sessions for this host now."
  (seq-remove #'drover-remote--new-refusal (drover-remote--peers)))

(defun drover-remote--decode-model (data)
  "Return the `drover-model' DATA, a model a peer told, describes, or nil."
  (when-let* (((and (consp data) (keywordp (car data))))
              (id (drover-remote--line (plist-get data :id) 200))
              ((not (string-empty-p id))))
    (let ((variants (plist-get data :v))
          (engines (plist-get data :en)))
      (drover-model-create
       :provider-id (drover-remote--line (plist-get data :p) 200)
       :provider-name (drover-remote--line (plist-get data :pn) 200)
       :id id
       :name (drover-remote--line (plist-get data :n) 200)
       :variants (and (vectorp variants)
                      (delq nil (mapcar (lambda (pair)
                                          (when-let* (((and (vectorp pair) (= (length pair) 2)))
                                                      (name (drover-remote--symbol (aref pair 0))))
                                            (cons name (and (stringp (aref pair 1))
                                                            (list :effort (drover-remote--line (aref pair 1) 48))))))
                                        (seq-take variants 16))))
       :default-variant (drover-remote--symbol (plist-get data :dv))
       :variants-known (eq (plist-get data :vk) t)
       :engines (and (vectorp engines)
                     (delete-dups (delq nil (mapcar #'drover-remote--symbol (seq-take engines 8)))))))))

(defun drover-remote--decode-catalog (data)
  "Return DATA, what a peer told of the sessions it starts, checked and bounded.
A plist: :home, :where and :exists, :directory and :missing as told;
:targets, plists (:backend :engine :label); :engines, an alist (ENGINE
:agents NAMES :models MODELS :default (:agent :model :variant))."
  (when (and (consp data) (keywordp (car data)))
    (let ((targets (plist-get data :targets))
          (engines (plist-get data :engines)))
      (list :home (drover-remote--line (plist-get data :home) 1024)
            :where (drover-remote--line (plist-get data :where) 1024)
            :exists (eq (plist-get data :exists) t)
            :directory (drover-remote--line (plist-get data :directory) 1024)
            :missing (eq (plist-get data :missing) t)
            :targets (and (vectorp targets)
                          (delq nil (mapcar (lambda (target)
                                              (when-let* (((and (consp target) (keywordp (car target))))
                                                          (backend (drover-remote--symbol (plist-get target :b)))
                                                          (engine (drover-remote--symbol (plist-get target :e))))
                                                (list :backend backend :engine engine
                                                      :label (or (drover-remote--line (plist-get target :l) 80)
                                                                 (format "%s session" backend)))))
                                            (seq-take targets 32))))
            :engines (and (vectorp engines)
                          (delq nil (mapcar (lambda (entry)
                                              (when-let* (((and (consp entry) (keywordp (car entry))))
                                                          (engine (drover-remote--symbol (plist-get entry :e))))
                                                (let ((agents (plist-get entry :agents))
                                                      (models (plist-get entry :models))
                                                      (default (plist-get entry :default)))
                                                  (list engine
                                                        :agents (and (vectorp agents)
                                                                     (delete-dups
                                                                      (delq nil (mapcar (lambda (agent) (drover-remote--line agent 200))
                                                                                        (seq-take agents 100)))))
                                                        :models (and (vectorp models)
                                                                     (delq nil (mapcar #'drover-remote--decode-model
                                                                                       (seq-take models drover-remote-catalog-models))))
                                                        :default (and (consp default) (keywordp (car default))
                                                                      (list :agent (drover-remote--line (plist-get default :a) 200)
                                                                            :model (drover-remote--decode-model (plist-get default :m))
                                                                            :variant (drover-remote--symbol (plist-get default :v))))))))
                                            (seq-take engines 16))))))))

(defun drover-remote--catalog-forget (name)
  "Forget what the peer NAME told of the sessions it starts, and its directories."
  (dolist (table (list drover-remote--catalogs drover-remote--listings))
    (dolist (key (hash-table-keys table))
      (when (equal (car key) name)
        (remhash key table)))))

(defun drover-remote--catalog-ask (peer local directory callback)
  "Ask PEER what it starts, for LOCAL and DIRECTORY, then call CALLBACK.
CALLBACK takes (DATA ERROR).
See `drover-remote--catalogs'.  An answer asked already is waited for
rather than asked again."
  (let* ((name (drover-remote--peer-name peer))
         (key (list name local directory))
         (entry (gethash key drover-remote--catalogs)))
    (if (plist-get entry :waiting)
        (puthash key (plist-put (copy-sequence entry) :waiting (cons callback (plist-get entry :waiting)))
                 drover-remote--catalogs)
      (puthash key (plist-put (copy-sequence entry) :waiting (list callback)) drover-remote--catalogs)
      (drover-remote--request
       peer (list :op "catalogs" :local (or local :false)
                  :home (or (and local (drover-remote--clone-home-relative local)) :false)
                  :directory (or directory :false))
       (lambda (reply error)
         (let* ((data (and (null error) (drover-remote--decode-catalog reply)))
                (entry (gethash key drover-remote--catalogs))
                (waiting (plist-get entry :waiting)))
           (if data
               (progn
                 (puthash key (list :time (float-time) :data data) drover-remote--catalogs)
                 (unless (equal key (list name nil nil))
                   (puthash (list name nil nil)
                            (append (list :time (float-time)
                                          :data (list :targets (plist-get data :targets) :home (plist-get data :home)))
                                    (let ((waiting (plist-get (gethash (list name nil nil) drover-remote--catalogs)
                                                              :waiting)))
                                      (and waiting (list :waiting waiting))))
                            drover-remote--catalogs)))
             (puthash key (list :time (float-time) :data (plist-get entry :data)
                                :failed (or error "it told nothing"))
                      drover-remote--catalogs))
           (dolist (callback (reverse waiting))
             (drover-with-reporting "remote catalogs"
               (funcall callback data error)))
           ;; A target picker open shows what the host offers now.
           (when (and data (fboundp 'drover-prompt-hosts-told))
             (drover-with-reporting "remote catalogs"
               (drover-prompt-hosts-told)))))
       (+ (float-time) drover-remote-catalog-timeout drover-remote-request-timeout)
       t))))

(defun drover-remote-catalog (name &optional local directory wait)
  "Return what the peer NAME told of the sessions it starts, or nil.
Without LOCAL nor DIRECTORY, what it starts and its home; with LOCAL, a
directory of this host, where its counterpart there is; with DIRECTORY,
one of NAME's, its engines' agents, models and defaults there.  See
`drover-remote--decode-catalog'.  An answer older than
`drover-remote-catalog-ttl' is asked again, and returned meanwhile; one
missing is asked, and with WAIT, seconds, waited for that long at most,
else nil.  Nil for a peer starting no session for this host."
  (when-let* ((peer (drover-remote--peer name))
              ((not (drover-remote--new-refusal peer))))
    (let* ((key (list name local directory))
           (entry (gethash key drover-remote--catalogs))
           (age (and entry (plist-get entry :time) (- (float-time) (plist-get entry :time))))
           (fresh (and age (< age (if (plist-get entry :failed)
                                      drover-remote-catalog-failed-ttl
                                    drover-remote-catalog-ttl)))))
      (unless (or fresh (plist-get entry :waiting))
        (drover-remote--catalog-ask peer local directory #'ignore))
      (when (and wait (not (plist-get entry :data)) (not fresh))
        (drover-remote--await peer (lambda () (not (plist-get (gethash key drover-remote--catalogs) :waiting)))
                              wait))
      (plist-get (gethash key drover-remote--catalogs) :data))))

(defun drover-remote--there (peer local)
  "Return PEER's directory LOCAL, one of this host's, maps to, or nil.
PEER's :directories (THEIRS . OURS) map it, the first OURS a prefix of
it."
  (when (stringp local)
    (let ((ours (drover-remote--clone-slashed (expand-file-name local))))
      (seq-some (pcase-lambda (`(,theirs . ,here))
                  (when (and (stringp theirs) (stringp here))
                    (let ((prefix (drover-remote--clone-slashed (expand-file-name here))))
                      (and (string-prefix-p prefix ours (memq system-type '(windows-nt ms-dos cygwin darwin)))
                           (concat (drover-remote--clone-slashed theirs) (substring ours (length prefix)))))))
                (plist-get (drover-remote--peer-properties peer) :directories)))))

(defun drover-remote-default-directory (name local &optional wait)
  "Return the directory of the peer NAME a session of LOCAL starts in there.
NAME's :directories here map LOCAL, else NAME's own map it back, else
the same directory under NAME's home as LOCAL under this host's, else
NAME's home; nil when unknown.  NAME is asked, waited for WAIT seconds
at most when it has not told yet."
  (when-let* ((peer (drover-remote--peer name)))
    (or (drover-remote--there peer local)
        (let ((data (drover-remote-catalog name local nil wait)))
          (or (plist-get data :where) (plist-get data :home)))
        (plist-get (drover-remote-catalog name) :home))))

(defun drover-remote--recent-directories (peer)
  "Return the directories PEER's sessions run in, the latest active first."
  (let ((directories nil))
    (dolist (session (sort (seq-filter #'drover-session-directory
                                       (hash-table-values (drover-remote--peer-records peer)))
                           :key (lambda (session) (- (drover--time (or (drover-session-since session)
                                                                      (drover-session-updated session)))))))
      (let ((directory (file-name-as-directory (drover-session-directory session))))
        (unless (member directory directories)
          (push directory directories))))
    (seq-take (nreverse directories) 50)))

(defun drover-remote--subdirectories (peer directory)
  "Return the names of the subdirectories of PEER's DIRECTORY, as PEER lists them.
Asked and waited for a few seconds at most, the answer kept
`drover-remote-listing-ttl' seconds; nil when PEER does not answer."
  (let* ((key (cons (drover-remote--peer-name peer) directory))
         (cached (gethash key drover-remote--listings)))
    (if (and cached (< (- (float-time) (car cached)) drover-remote-listing-ttl))
        (cdr cached)
      (pcase-let* ((`(,reply ,error) (drover-remote--wait peer (list :op "ls" :directory directory) 3))
                   (dirs (and (null error) (plist-get reply :dirs)))
                   (names (and (vectorp dirs)
                               (delq nil (mapcar (lambda (name)
                                                   (and (stringp name) (<= (length name) 255)
                                                        (not (string-match-p "[/\\\0]" name))
                                                        (not (member name '("." "..")))
                                                        name))
                                                 (seq-take dirs drover-remote-ls-limit))))))
        (unless error
          (puthash key (cons (float-time) names) drover-remote--listings))
        names))))

(defvar drover-remote--directory-history nil
  "Directories of peers read, the latest first.")

(defun drover-remote--directory-table (peer recent)
  "Return a completion table of PEER's directories, RECENT ones first.
It completes the last component of a directory as file names complete,
on the subdirectories PEER lists; an input without a slash completes on
RECENT directories."
  (lambda (string predicate action)
    (let ((start (let ((position (string-match-p "[/\\][^/\\]*\\'" string)))
                   (if position (1+ position) 0))))
      (pcase action
        ('metadata '(metadata (category . drover-remote-directory)
                              (display-sort-function . identity)
                              (cycle-sort-function . identity)))
        (`(boundaries . ,suffix)
         `(boundaries ,start . ,(or (string-match-p "[/\\]" suffix) (length suffix))))
        (_
         (if (zerop start)
             (complete-with-action action recent string predicate)
           (let ((parent (substring string 0 start)))
             (completion-table-with-context
              parent (mapcar (lambda (name) (concat name "/")) (drover-remote--subdirectories peer parent))
              (substring string start) predicate action))))))))

(defun drover-remote--peer-absolute-p (directory)
  "Return non-nil when DIRECTORY, a peer's, is absolute on some system.
Rooted, as /x or \\x, under a drive, as c:/x or c:\\x, or under a home,
as ~/x: the peer takes it by its own rules, which this host's may not
be, as macOS's are not Windows's."
  (string-match-p "\\`\\(?:[/\\~]\\|[a-zA-Z]:[/\\]\\)" directory))

(defun drover-remote--peer-directory-name (directory)
  "Return DIRECTORY, a peer's, as a directory name, with a trailing slash.
Spelt as given, but for the backslashes of a name under a drive, a
Windows one, which become slashes; this host's `file-name-as-directory'
would spell it by this host's rules."
  (let ((name (if (string-match-p "\\`[a-zA-Z]:" directory)
                  (replace-regexp-in-string "\\\\" "/" directory)
                directory)))
    (if (string-suffix-p "/" name) name (concat name "/"))))

(defun drover-remote-read-directory (name prompt &optional default)
  "Read with PROMPT a directory of the peer NAME, starting from DEFAULT.
It completes on the directories NAME lists, names alone, and on those
its sessions run in.  Return it, with a trailing slash.  An absolute
name on any system is taken, NAME's being unknown here: NAME refuses
one that is not its."
  (let* ((peer (or (drover-remote--peer name) (user-error "%s is not a peer" name)))
         (recent (drover-remote--recent-directories peer))
         (directory (string-trim (completing-read prompt (drover-remote--directory-table peer recent)
                                                  nil nil default 'drover-remote--directory-history))))
    (unless (and (not (string-empty-p directory)) (drover-remote--peer-absolute-p directory))
      (user-error "%s is not a directory of %s" (if (string-empty-p directory) "Nothing" directory)
                  (drover-remote--label peer)))
    (drover-remote--peer-directory-name directory)))

(defun drover-remote--new (peer target directory text options callback)
  "Have PEER start the session TARGET describes in DIRECTORY, its, with TEXT.
OPTIONS are the start options (:agent :model :variant :title, and
:picked when the user chose them); TEXT is nil for no prompt.  CALLBACK
gets, once, what PEER answers, decoded: a plist (:key KEY :title TITLE
:engine ENGINE :eid ID :unsent WHY), or (:failure WHY)."
  (let* ((label (drover-remote--label peer))
         (model (plist-get options :model))
         (variant (plist-get options :variant)))
    (drover-remote--request
     peer (append
           (list :op "new" :id (drover-remote--action-id peer)
                 :b (symbol-name (plist-get target :backend)) :e (symbol-name (plist-get target :engine))
                 :directory directory
                 :text (if (stringp text) (substring-no-properties text) :false)
                 :agent (or (drover-remote--plain (plist-get options :agent)) :false)
                 :model (if (drover-model-p model)
                            (vector (or (drover-model-provider-id model) :false) (drover-model-id model))
                          :false)
                 :variant (if (and variant (symbolp variant)) (symbol-name variant) :false)
                 :picked (if (plist-get options :picked) t :false)
                 :title (or (drover-remote--plain (plist-get options :title)) :false))
           (and (stringp text)
                (drover-remote--attachment-args (drover-remote--peer-name peer) (plist-get options :attachments)
                                                (format "a new %s on %s" (or (plist-get target :label) "session")
                                                        label))))
     (lambda (reply error)
       (funcall callback
                (let ((key (and (null error) (drover-remote--key (plist-get reply :key)))))
                  (cond
                   (error (list :failure error))
                   ((not key) (list :failure (format "%s told no session" label)))
                   (t (list :key key
                            :title (drover-remote--line (plist-get reply :title))
                            :engine (drover-remote--symbol (plist-get reply :engine))
                            :eid (drover-remote--id (plist-get reply :eid))
                            :unsent (drover-remote--line (plist-get reply :unsent))))))))
     (+ (float-time) drover-remote-new-timeout))))

(defun drover-remote-start (name target directory text options later)
  "Start on the peer NAME the session TARGET describes, in DIRECTORY, with TEXT.
TARGET is a plist (:backend :engine :label), as the peer tells it;
OPTIONS the start options (:agent :model :variant :title, and :picked
when the user chose them), and the prompt's :attachments, whose files go
with it (see `drover-remote--attachment-args'); TEXT a prompt, or nil.
Waited for in the command, `drover-remote-new-timeout' seconds at most:
return what NAME answered, (:key KEY :title TITLE :engine ENGINE :eid ID
:unsent WHY), or signal a `user-error' telling why it did not start.
\\[keyboard-quit] stops waiting: return nil, LATER being called, from
a timer, with the answer once it comes, or (:failure WHY)."
  (let* ((peer (or (drover-remote--peer name) (user-error "%s is not a peer" name)))
         (label (drover-remote--label peer))
         (what (format "%s on %s" (or (plist-get target :label) "session") label))
         (box (list nil nil)))
    (when-let* ((why (drover-remote--new-refusal peer)))
      (user-error "%s" why))
    (drover-remote--new peer target directory text options
                        (lambda (result)
                          (if (cadr box)
                              (run-at-time 0 nil (lambda ()
                                                   (drover-with-reporting "remote new"
                                                     (funcall later result))))
                            (setcar box result))))
    (if (drover-remote--clone-wait box (lambda () (format "Starting a new %s... (C-g: go on in the background)" what)))
        (let ((result (car box)))
          (drover-message "")
          (when-let* ((why (plist-get result :failure)))
            (user-error "No new %s: %s" what why))
          result)
      (setf (cadr box) t)
      (drover-message "Starting a new %s in the background" what)
      nil)))

(defun drover-remote--started-record (peer result)
  "Return PEER's record of the session RESULT, its `new' answer, names, or nil."
  (let ((key (plist-get result :key))
        (engine (plist-get result :engine))
        (eid (plist-get result :eid)))
    (or (drover-remote--peer-session peer key)
        (and engine eid
             (seq-find (lambda (record)
                         (and (eq (drover-session-engine record) engine)
                              (equal (drover-session-engine-id record) eid)))
                       (hash-table-values (drover-remote--peer-records peer)))))))

(defun drover-remote-open-started (name result &optional hidden)
  "Open the session the peer NAME started, as RESULT, its answer, names it.
Once NAME's records list it, waited for in the command,
`drover-remote-open-timeout' seconds at most (see
`drover-remote--await'): an OpenCode session in a
full buffer through NAME, a terminal or a shell mirrored; with HIDDEN
non-nil, it is not opened.  Return its record, or nil when not listed
in time, which the echo area tells."
  (let* ((peer (or (drover-remote--peer name) (user-error "%s is not a peer" name)))
         (record nil))
    (drover-remote--await peer (lambda () (setq record (drover-remote--started-record peer result)))
                          drover-remote-open-timeout)
    (when-let* ((why (plist-get result :unsent)))
      (drover-warn "%s started %s, which did not take the prompt: %s; it is in the kill ring"
                   (drover-remote--label peer) (or (plist-get result :title) "a session") why))
    (if (not record)
        (progn (drover-message "%s started %s; it opens from the list once listed"
                               (drover-remote--label peer) (or (plist-get result :title) "a session"))
               nil)
      (drover-changed-now)
      (unless hidden
        (drover-open (or (drover-index-session (drover-session-key record)) record)))
      record)))

(defun drover-remote--prompt-targets (&optional wait)
  "Return the new sessions of other hosts the prompt offers, as plists.
Each is (:host NAME :host-label LABEL :backend :engine :label), of the
peers starting sessions for this host, in the order configured, as each
told; one that has not told yet is asked, and waited for WAIT seconds."
  (mapcan (lambda (peer)
            (let ((name (drover-remote--peer-name peer)))
              (mapcar (lambda (target)
                        (append (list :host name :host-label (drover-remote--label peer)) target))
                      (plist-get (drover-remote-catalog name nil nil wait) :targets))))
          (drover-remote--new-peers)))

(defun drover-remote--prompt-hosts ()
  "Return the peers starting sessions for this host, as (NAME . LABEL)."
  (mapcar (lambda (peer) (cons (drover-remote--peer-name peer) (drover-remote--label peer)))
          (drover-remote--new-peers)))

(defun drover-remote--prompt-label (name)
  "Return how views name the peer NAME."
  (if-let* ((peer (drover-remote--peer name)))
      (drover-remote--label peer)
    name))

(defconst drover-remote--prompt-functions
  (list :targets #'drover-remote--prompt-targets
        :hosts #'drover-remote--prompt-hosts
        :label #'drover-remote--prompt-label
        :catalog #'drover-remote-catalog
        :default-directory #'drover-remote-default-directory
        :read-directory #'drover-remote-read-directory
        :start #'drover-remote-start
        :open #'drover-remote-open-started)
  "How the prompt starts sessions on other hosts.
See `drover-prompt-remote-functions'.")

;;;;; For agents, without waiting

(defun drover-remote-peer-named (host)
  "Return the name of the peer HOST names, by its name or label, or nil.
Case is ignored."
  (and (stringp host)
       (seq-some (lambda (peer)
                   (and (or (string-equal-ignore-case (drover-remote--peer-name peer) host)
                            (string-equal-ignore-case (drover-remote--label peer) host))
                        (drover-remote--peer-name peer)))
                 (drover-remote--peers))))

(defun drover-remote-session-key (name key)
  "Return the key here of the session of the peer NAME whose own key is KEY."
  (cons (drover-remote--backend-name name) key))

(defun drover-remote--agent-target (targets harness engine)
  "Return the target of TARGETS HARNESS and ENGINE, symbols or nil, choose.
The first that fits: the owner lists its targets in its user's order of
preference (see `drover-remote--startable')."
  (seq-find (lambda (target)
              (and (or (null harness) (eq (plist-get target :backend) harness))
                   (or (null engine) (eq (plist-get target :engine) engine))))
            targets))

(defun drover-remote--agent-start (peer directory harness engine choose text callback)
  "Have PEER start a session in DIRECTORY, one of its, for an agent.
HARNESS, ENGINE, CHOOSE, TEXT and CALLBACK are as for
`drover-remote-start-later'."
  (let ((label (drover-remote--label peer)))
    (drover-remote--catalog-ask
     peer nil directory
     (lambda (data error)
       (drover-with-reporting "remote start for an agent"
         (let* ((targets (plist-get data :targets))
                (target (and data (drover-remote--agent-target targets harness engine)))
                (options (and target
                              (condition-case err
                                  (funcall choose target (alist-get (plist-get target :engine)
                                                                    (plist-get data :engines)))
                                (error (drover-error-message err))))))
           (cond
            (error (funcall callback (list :failure error)))
            ((plist-get data :missing)
             (funcall callback (list :failure (format "%s has no directory %s" label directory))))
            ((not target)
             (funcall callback
                      (list :failure (format "%s starts no such session; it starts %s" label
                                             (if targets
                                                 (mapconcat (lambda (target)
                                                              (format "%s (%s)" (plist-get target :backend)
                                                                      (plist-get target :engine)))
                                                            targets ", ")
                                               "none")))))
            ((stringp options) (funcall callback (list :failure options)))
            (t (drover-remote--new
                peer target directory text options
                (lambda (result)
                  (drover-with-reporting "remote start for an agent"
                    (funcall callback (if (plist-get result :failure)
                                          result
                                        (append result (list :directory directory
                                                             :backend (plist-get target :backend))))))))))))))))

(defun drover-remote-start-later (name directory local harness engine choose text callback)
  "Have the peer NAME start a session, and call CALLBACK once it did, or did not.
DIRECTORY is one of NAME's, or nil for where a session of LOCAL, a
directory of this host or nil, starts there (see
`drover-remote-default-directory').  HARNESS and ENGINE, symbols or
nil, choose among the sessions NAME starts, OpenCode's first.  CHOOSE
is a function of the target chosen, (:backend :engine :label), and its
engine's catalog in the directory, (:agents :models :default),
returning the start options (:agent :model :variant :title), or a line
telling why none fit.  TEXT is the first prompt, or nil.  Nothing is
waited for: CALLBACK gets, once, what NAME answered, as
`drover-remote--new' gives it, with :directory and :backend, or
\(:failure WHY)."
  (let* ((peer (drover-remote--peer name))
         (why (drover-remote--new-refusal peer)))
    (cond
     (why (funcall callback (list :failure why)))
     ((stringp directory)
      (if (drover-remote--peer-absolute-p directory)
          (drover-remote--agent-start peer (drover-remote--peer-directory-name directory)
                                      harness engine choose text callback)
        (funcall callback (list :failure (format "%s is not an absolute directory of %s"
                                                 directory (drover-remote--label peer))))))
     ((drover-remote--there peer local)
      (drover-remote--agent-start peer (drover-remote--there peer local) harness engine choose text callback))
     (t (drover-remote--catalog-ask
         peer local nil
         (lambda (data error)
           (drover-with-reporting "remote start for an agent"
             (if-let* ((there (or (plist-get data :where) (plist-get data :home))))
                 (drover-remote--agent-start peer (drover-remote--peer-directory-name there)
                                             harness engine choose text callback)
               (funcall callback (list :failure (or error (format "%s told no directory to start in"
                                                                  (drover-remote--label peer)))))))))))))

(defun drover-remote--report-later (title)
  "Return the function reporting a session of TITLE started in the background."
  (lambda (result)
    (if-let* ((why (plist-get result :failure)))
        (drover-warn "%s did not start: %s" title why)
      (drover-message "%s started: %s" title (or (plist-get result :title) "")))))

(defun drover-remote-new-session (&optional session like)
  "Start a session, without a prompt, on a host chosen among this one and peers.
The peers are those starting sessions for this host; the host of
SESSION, the session at point, comes first.  On this host, as
`drover-new-session' does; on a peer, of a harness it starts, in a
directory read there (see `drover-remote-read-directory'), SESSION's
when of that peer, opened here once started.  With LIKE, SESSION being
a peer's, nothing is asked: the session starts on SESSION's host, in
its directory, of the harness its host starts for its engine, as
`drover-remote--like-target' finds it.  For
`drover-new-session-elsewhere-function'."
  (interactive (list (drover-session-at-point t)))
  (if like
      (drover-remote--new-like session)
    (let* ((hosts (drover-remote--prompt-hosts))
           (here (format "%s (this host)" drover-host))
           (candidates (append (mapcar (lambda (host) (cons (cdr host) (car host))) hosts)
                               (list (cons here nil))))
           (session-host (and session (drover-session-host session) (assoc (drover-session-host session) hosts)))
           (default (if session-host (cdr session-host) here))
           (choice (completing-read (format-prompt "Start a session on" default)
                                    (mapcar #'car candidates) nil t nil nil default))
           (name (alist-get choice candidates nil nil #'equal)))
      (if (not name)
          (drover-new-session-here session)
        (let* ((label (drover-remote--prompt-label name))
               (targets (drover-remote--new-targets name))
               (labels (mapcar (lambda (target) (cons (plist-get target :label) target)) targets))
               (target (alist-get (completing-read (format "New session on %s: " label) labels nil t)
                                  labels nil nil #'equal))
               (directory (drover-remote-read-directory
                           name (format "Directory on %s: " label)
                           (if (and session (equal (drover-session-host session) name)
                                    (drover-session-directory session))
                               (file-name-as-directory (drover-session-directory session))
                             (drover-remote-default-directory name default-directory drover-remote-open-timeout)))))
          (drover-remote--start-and-open name target directory))))))

(defun drover-remote--new-targets (name)
  "Return the new sessions the peer NAME starts, waited for, or signal.
Plists (:backend :engine :label), as `drover-remote-catalog' tells."
  (or (plist-get (drover-remote-catalog name nil nil drover-remote-open-timeout) :targets)
      (user-error "%s tells no session it starts" (drover-remote--prompt-label name))))

(defun drover-remote--like-target (targets session)
  "Return the entry of TARGETS starting a session like SESSION there, or nil.
One running SESSION's engine, its own front end first (its origin),
else the first its host offers, the order of TARGETS being its host's
preference."
  (let ((engine (drover-session-engine session)))
    (and engine
         (or (seq-find (lambda (target)
                         (and (eq (plist-get target :engine) engine)
                              (eq (plist-get target :backend) (drover-session-origin session))))
                       targets)
             (seq-find (lambda (target) (eq (plist-get target :engine) engine)) targets)))))

(defun drover-remote--new-like (session)
  "Start a session like SESSION, of a peer, on its host, and open it here.
In SESSION's directory there, of the harness its host starts for its
engine (see `drover-remote--like-target'), without a prompt."
  (let* ((name (or (drover-session-host session) (user-error "That session is this host's")))
         (label (drover-remote--prompt-label name))
         (target (or (drover-remote--like-target (drover-remote--new-targets name) session)
                     (user-error "%s starts no session of the harness of %s: %s chooses among those it starts"
                                 label (drover-session-display-title session)
                                 (substitute-command-keys "\\[universal-argument] \\[drover-new-session]"))))
         (directory (if-let* ((directory (drover-session-directory session)))
                        (drover-remote--peer-directory-name directory)
                      (drover-remote-read-directory
                       name (format "Directory on %s: " label)
                       (drover-remote-default-directory name default-directory drover-remote-open-timeout)))))
    (drover-remote--start-and-open name target directory)))

(defun drover-remote--start-and-open (name target directory)
  "Start on the peer NAME the session TARGET tells, in DIRECTORY, and open it.
Without a prompt, as `drover-remote-start' does, waited for; opened
here once listed, or told once started when the wait was stopped."
  (let* ((what (format "%s on %s" (plist-get target :label) (drover-remote--prompt-label name)))
         (result (drover-remote-start name target directory nil nil (drover-remote--report-later what))))
    (when result
      (drover-remote-open-started name result))))

;;;; Messages

(defun drover-remote--handle (connection message)
  "Handle MESSAGE, received on CONNECTION on drover's channel."
  (drover-with-reporting "remote message"
    (when-let* ((state (drover-remote--current))
                ((and (consp message) (keywordp (car message)))))
      (let ((type (plist-get message :t))
            (peer (drover-remote--peer-of state connection)))
        (when (and peer (eq connection (drover-remote--peer-connection peer)))
          (setf (drover-remote--peer-heard peer) (float-time)))
        (condition-case err
            (drover-remote--dispatch state connection peer type message)
          (error
           ;; Kept in the history too, such as a recursion too deep.
           (drover-remote--fail (or peer (drover-remote--dialer-of state connection))
                                (format "handling %s: %s" (drover-bound-line (format "%s" type) 20)
                                        (drover-error-message err)))
           (signal (car err) (cdr err))))))))

(defun drover-remote--dispatch (state connection peer type message)
  "Handle MESSAGE of TYPE from PEER, received on CONNECTION, in STATE."
  (cond
   ((equal type "hello") (drover-remote--on-hello state connection message))
   ((equal type "refuse")
    (let ((dialer (drover-remote--dialer-of state connection))
          (why (drover-bound-line (format "%s" (plist-get message :why)))))
      (drover-remote--fail (or dialer peer) (format "refused: %s" why))
      (when dialer
        ;; Another Emacs of this host may be connected there for a
        ;; while yet: stand by, and try again.
        (setf (drover-remote--peer-dialed dialer) nil)
        (spyglass-disconnect connection)
        (drover-remote--stand-by dialer))))
   ((null peer)
    ;; A connection greeted before the state was made anew.
    (unless (plist-get (gethash connection (drover-remote--state-hellos state)) :asked)
      (puthash connection (list :asked t) (drover-remote--state-hellos state))
      (drover-remote--hello connection t)))
   ((and (eq (drover-remote--access peer) 'none) (member type '("sub" "pre" "chg")))
    ;; Nothing of this host's sessions reaches it; its requests are refused alike.
    (when (equal type "sub")
      (drover-remote--event peer 'serve "serving it nothing: its access is none")))
   ((equal type "sub") (drover-remote--subscribe state connection peer message))
   ((equal type "ack") (drover-remote--acked state connection message))
   ((equal type "pre") (drover-remote--on-prefetch message))
   ((equal type "chg") (drover-remote--on-prefetch message '(changes)))
   ((equal type "fetched")
    (when (eq connection (drover-remote--peer-connection peer))
      (drover-remote--fetched peer message)))
   ((member type '("snap" "up"))
    (when (eq connection (drover-remote--peer-connection peer))
      (drover-remote--receive peer message)))
   ((equal type "grant")
    (let ((access (plist-get message :access)))
      (setf (drover-remote--peer-granted peer)
            (and (member access '("none" "read" "act" "full")) (intern access)))
      ;; What it starts, asked now for the prompt's targets.
      (drover-remote--catalog-forget (drover-remote--peer-name peer))
      (when (and (eq connection (drover-remote--peer-connection peer))
                 (not (drover-remote--new-refusal peer)))
        (drover-remote--catalog-ask peer nil nil #'ignore))
      ;; Granted on this connection: one kept later follows without another grant.
      (when-let* ((hellos (drover-remote--state-hellos state))
                  (hello (gethash connection hellos)))
        (puthash connection (plist-put hello :granted t) hellos))
      (when (eq connection (drover-remote--peer-connection peer))
        (drover-remote--follow peer))))
   ((equal type "bye") (drover-remote--on-bye peer connection message))
   ((equal type "cvc") (drover-remote--cv-stop connection (plist-get message :id) nil))
   ((equal type "unask") (drover-remote--on-unask connection message))
   ((member type '("cvd" "cve"))
    (drover-run-hook-reporting 'drover-remote-conversation-functions peer message))
   ;; A fan-out a peer runs for this host changed: its comparison asks anew.
   ((and (equal type "fanout-changed") peer (featurep 'drover-remote-fanout))
    (drover-remote-fanout-changed (drover-remote--peer-name peer) (plist-get message :task)))
   ((equal type "jobs")
    (when (featurep 'drover-remote-schedule)
      (drover-remote-schedule-on-message peer message))
    (drover-run-hook-reporting 'drover-remote-jobs-functions peer message))
   ((equal type "goals")
    (when (featurep 'drover-remote-goal)
      (drover-remote-goal-on-message peer message)))
   ((equal type "items")
    (when (featurep 'drover-remote-items)
      (drover-remote-items-on-message peer message)))
   ((equal type "drafts")
    (when (featurep 'drover-remote-drafts)
      (drover-remote-drafts-on-message peer message)))
   ((equal type "budgets")
    (when (featurep 'drover-remote-budget)
      (drover-remote-budget-on-message peer message)))
   ((equal type "fg")
    (when (featurep 'drover-remote-push)
      (drover-remote-push-foreground peer (eq (plist-get message :on) t))))
   ((equal type "unsent") (drover-remote--on-unsent peer message))
   ((equal type "handed") (drover-remote--on-handed peer message))
   ((equal type "note")
    (when-let* ((text (drover-remote--line (plist-get message :text) 300)))
      (drover-remote--event peer 'note "%s" text)
      (drover-message "%s" text)))
   ((equal type "ocd") (drover-remote--on-oc-data message))
   ((equal type "oce") (drover-remote--on-oc-end message))
   ((equal type "occ") (drover-remote--on-oc-cancel connection message))
   ((equal type "srm") (drover-remote--on-search-matches peer message))
   ((equal type "sre") (drover-remote--on-search-end peer message))
   ((equal type "src") (drover-remote--on-search-stop connection message))
   ((equal type "clone-end")
    (let ((xid (plist-get message :x)))
      (when-let* (((stringp xid))
                  (entry (gethash xid drover-remote--exports))
                  ((equal (plist-get entry :peer) (drover-remote--peer-name peer))))
        (drover-remote--export-drop xid))))))

(defun drover-remote--on-bye (peer connection message)
  "Take PEER's farewell MESSAGE on CONNECTION.
A restart or a quit leaves its sessions, the peer coming back; turned
off or dropping this host, it closes PEER for good, its sessions gone."
  (let ((kind (plist-get message :kind))
        (why (drover-bound-line (format "%s" (or (plist-get message :why) "bye")))))
          (when (eq connection (drover-remote--peer-connection peer))
      (drover-remote--event peer 'bye "said bye%s: %s" (if (stringp kind) (concat ", " kind) "") why)
      (pcase kind
        ("restart"
         (setf (drover-remote--peer-bye peer) (list kind why (float-time)))
         (drover-remote--wait-grace peer))
        ("quit"
         (setf (drover-remote--peer-bye peer) (list kind why (float-time))))
        (_ (drover-remote--close peer why)
           (drover-remote--held-forget (drover-remote--peer-name peer)))))))

(defun drover-remote--on-prefetch (message &optional kinds)
  "Fetch what the records of the sessions MESSAGE names lack, for a peer.
KINDS are what to fetch, as `drover-prefetch' takes them: the details
their backends fetch, for a message `pre', what they changed for a
message `chg'."
  (let ((sessions nil))
    (seq-doseq (wire (seq-take (or (plist-get message :keys) []) 500))
      (when-let* ((key (drover-remote--key wire))
                  (served (drover-remote--served key)))
        (push (car served) sessions)))
    (when sessions
      (drover-prefetch (nreverse sessions) (or kinds '(details))))))

(defun drover-remote--answer (connection message reply)
  "Answer MESSAGE, a request of CONNECTION's peer, through REPLY."
  (let* ((state (drover-remote--current))
         (peer (and state (drover-remote--peer-of state connection)))
         (key (drover-remote--key (plist-get message :key)))
         (served (and key state (drover-remote--served key))))
    (cond
     ((not peer) (funcall reply nil "not greeted"))
     ((not (memq (drover-remote--access peer) '(read act full))) (funcall reply nil "not allowed"))
     (t
      (pcase (plist-get message :op)
        ("act" (drover-remote--on-act state peer message reply))
        ("mirror"
         (if (drover-remote--mirrors-p)
             (drover-remote--on-mirror state peer connection message reply)
           (funcall reply nil "this host's spyglass shares no terminal: update it")))
        ("requests" (drover-remote--on-requests peer key reply))
        ("oc" (drover-remote--on-oc peer message reply))
        ("ocs" (drover-remote--on-oc-stream peer connection message reply))
        ("search" (drover-remote--on-search peer connection message reply))
        ("clone-export" (drover-remote--on-clone-export peer key reply))
        ("clone-piece" (drover-remote--on-clone-piece peer message reply))
        ("clone-where" (drover-remote--on-clone-where peer message reply))
        ("clone" (drover-remote--on-clone peer message reply))
        ("catalogs" (drover-remote--on-catalogs peer message reply))
        ("ls" (drover-remote--on-ls peer message reply))
        ("new" (drover-remote--on-new state peer message reply))
        ("usage" (drover-remote--on-usage message reply))
        ("prompts" (drover-remote--on-prompts connection message reply))
        ("permissions" (drover-remote--on-permissions connection message reply))
        ("routines" (drover-remote--on-routines connection message reply))
        ("task" (drover-remote--on-task peer message reply))
        ;; A host fanning out a task writes on its heading, held here; this one acts on its fan-outs.
        ("heading"
         (require 'drover-remote-writes)
         (drover-remote-writes-on-heading message reply))
        ("task-write"
         (require 'drover-remote-writes)
         (drover-remote-writes-on-write (drover-remote--peer-name peer) (drover-remote--access peer) message reply))
        ("fanout"
         (if (not (locate-library "drover-fanout"))
             (funcall reply nil "this host has no fan-outs")
           (require 'drover-fanout)
           (drover-fanout-remote-act (drover-remote--peer-name peer) (drover-remote--access peer) message reply)))
        ("opts" (drover-remote--on-opts peer key reply))
        ((or "jobs" "triggers" "schedule" "unschedule" "retry" "fire" "received")
         (require 'drover-remote-schedule)
         (drover-remote-schedule-answer state peer connection key message reply))
        ((or "automations" "automation")
         (require 'drover-remote-automations)
         (drover-remote-automations-answer peer message reply))
        ((or "goals" "goal-checks" "goal-set" "goal-act")
         (require 'drover-remote-goal)
         (drover-remote-goal-answer state peer connection message reply))
        ((or "items" "items-goes" "items-apply" "items-set" "items-places")
         (require 'drover-remote-items)
         (drover-remote-items-answer state peer connection message reply))
        ("handoff"
         (require 'drover-remote-handoff)
         (drover-remote-handoff-answer state peer message reply))
        ("notice"
         (require 'drover-remote-notice)
         (drover-remote-notice-answer state peer message reply))
        ("owners"
         (require 'drover-remote-owners)
         (drover-remote-owners-answer peer message reply))
        ((or "drafts" "drafts-act" "draft-deliver")
         (require 'drover-remote-drafts)
         (drover-remote-drafts-answer state peer connection message reply))
        ("budgets"
         (require 'drover-remote-budget)
         (drover-remote-budget-answer connection message reply))
        ("cv" (drover-remote--on-cv connection key message reply))
        ("cvs" (drover-remote--on-cvs peer connection key message reply))
        ("dirs" (drover-remote--on-dirs peer message reply))
        ("push" (if (featurep 'drover-remote-push)
                    (drover-remote-push-on-request peer message reply)
                  (funcall reply nil "this host pushes nothing")))
        ("watch" (if (featurep 'drover-remote-push)
                     (drover-remote-push-on-watch peer message reply)
                   (funcall reply nil "this host pushes nothing")))
        ("recap"
         (if (not served)
             (funcall reply nil "no such session here")
           (if-let* ((whole (drover-remote--count (plist-get message :whole))))
               ;; The reply whole, for a host that quotes it: no lines of a recap.
               (drover-last-reply
                (car served)
                (lambda (told)
                  (funcall reply
                           (list :whole t
                                 :recap (if-let* ((failure (plist-get told :failure)))
                                            (list :failure failure)
                                          (list :reply (or (drover-remote--plain (plist-get told :reply)) :false)
                                                :length (or (plist-get told :length) :false))))))
                (min whole drover-reply-limit))
             (drover-recap (car served)
                           (lambda (recap)
                             (funcall reply (list :recap (or (drover-remote--encode-recap
                                                              recap (drover-session-directory (car served)))
                                                             (list :failure "no recap")))))))))
        ("fetch"
         (let ((kind (plist-get message :kind)))
           (if (not (member kind '("history" "archived")))
               (funcall reply nil "unknown kind")
             (let ((count (plist-get message :groups)))
               (funcall reply (append (list :ok t)
                                      (and count (list :sources (vconcat (drover-remote--fetch-sources kind))))))
               (drover-remote--serve-fetch connection kind (plist-get message :gen)
                                           count (plist-get message :held))))))
        ("review" (drover-remote--on-review served message reply))
        ("file" (drover-remote--on-file key message reply))
        ("preview"
         (if (not served)
             (funcall reply nil "no such session here")
           (condition-case err
               (drover-preview (car served)
                               (lambda (text)
                                 (funcall reply (list :text (or (drover-remote--plain text) :false)))))
             (error (funcall reply nil (drover-error-message err))))))
        (_ (funcall reply nil "unknown request")))))))

;;;; Tasks

(declare-function drover-task-remote-answer "drover-task" (peer access message reply))
(declare-function drover-remote-writes-on-write "drover-remote-writes" (name access message reply))
(declare-function drover-remote-writes-on-heading "drover-remote-writes" (message reply))
(declare-function drover-remote-writes-deliver "drover-remote-writes" (&optional task))
(declare-function drover-remote-fanout-changed "drover-remote-fanout" (host task))
(declare-function drover-fanout-remote-act "drover-fanout" (peer access message reply))

(defun drover-remote--on-task (peer message reply)
  "Answer PEER's MESSAGE about a task of this host, through REPLY.
This host starts and finishes its own tasks (see
`drover-task-remote-answer'), as PEER's access allows."
  (if (not (locate-library "drover-task"))
      (funcall reply nil "this host has no tasks")
    (require 'drover-task)
    (condition-case err
        (drover-task-remote-answer (drover-remote--peer-name peer) (drover-remote--access peer) message
                                   (lambda (value &optional why)
                                     (drover-with-reporting "remote task"
                                       (when why
                                         (drover-remote--refuse-action peer "act on a task" why))
                                       (funcall reply value why))))
      (error (funcall reply nil (drover-error-message err))))))

(defun drover-remote-ask-task (name request callback &optional seconds)
  "Ask the peer NAME REQUEST about one of its tasks, for CALLBACK.
REQUEST is a plist, its :kind \"start\", \"session\", \"finish\",
\"sweep\" or \"sweep-remove\" (see `drover-task-remote-answer');
CALLBACK gets (REPLY ERROR) once, within SECONDS, by default
`drover-remote-request-timeout'.  It is asked once, not again after a
stream dropped: a task is not started twice.  Nothing is asked of a
peer owning no sessions, nor a sweep of a peer granting this host less
than full access."
  (let ((peer (drover-remote--peer name)))
    (cond
     ((not peer) (funcall callback nil (format "%s is not a peer" name)))
     ((not (eq (drover-remote--peer-state peer) 'open))
      (funcall callback nil (format "%s is not connected" (drover-remote--label peer))))
     ((drover-remote--viewer-p peer)
      (funcall callback nil (format "%s owns no sessions" (drover-remote--label peer))))
     ((and (member (plist-get request :kind) '("sweep" "sweep-remove"))
           (not (eq (drover-remote--peer-granted peer) 'full)))
      (funcall callback nil (format "%s grants this host %s access: sweeping its worktrees takes full"
                                    (drover-remote--label peer) (or (drover-remote--peer-granted peer) "read"))))
     (t (drover-remote--request peer (append (list :op "task") request) callback
                                (+ (float-time) (or seconds drover-remote-request-timeout)) t)))))

;;;; Usage

(declare-function drover-usage-remote-answer "drover-usage" (message))

(defun drover-remote--on-usage (message reply)
  "Answer a peer's MESSAGE asking this host's totals of usage, through REPLY.
This host totals its own (see `drover-usage-remote-answer')."
  (require 'drover-usage)
  (condition-case err
      (funcall reply (drover-usage-remote-answer message))
    (error (funcall reply nil (drover-error-message err)))))

(defun drover-remote-usage-peers ()
  "Return the names of the peers connected that own sessions, to ask usage of."
  (mapcar #'drover-remote--peer-name
          (seq-filter (lambda (peer)
                        (and (eq (drover-remote--peer-state peer) 'open)
                             (not (drover-remote--viewer-p peer))))
                      (drover-remote--peers))))

(defun drover-remote-ask-usage (name request callback)
  "Ask the peer NAME for its totals of usage REQUEST tells, for CALLBACK.
REQUEST is a plist of :period and :by (see `drover-usage-remote-answer');
CALLBACK gets (REPLY ERROR) once."
  (if-let* ((peer (drover-remote--peer name)))
      (drover-remote--request peer (append (list :op "usage") request) callback nil t)
    (funcall callback nil (format "%s is not a peer" name))))

;;;; Readings for peers

;; A request answered once read, as a month of prompts, runs for a
;; minute or more.  It is kept by the connection that asked, so that
;; its reading stops once nobody waits for the answer: the stream ended,
;; the peer said so, or newer readings replaced it.

(defconst drover-remote-readings 4
  "Readings at most this host runs at once for one connection's peer.
A fifth stops the oldest, which answers so.")

(defvar drover-remote--readings (make-hash-table :test #'eq :weakness 'key)
  "The readings this host runs for its peers' requests, by connection.
Each value is a list of (ID STOP ANSWER), newest first: ID, the
request's :ask or one made here; STOP, the function stopping its
reading, nil until known; ANSWER, the function answering it.")

(defvar drover-remote--reading-serial 0
  "The number of the last reading for a peer whose request named none.")

(defun drover-remote--read-for (connection message start reply)
  "Read for CONNECTION's peer's request MESSAGE through START, answering by REPLY.
START is called with a function of (VALUE &optional ERROR) answering
the request once read, and returns a function stopping its reading, or
nil once it answered.  The reading stops when CONNECTION's stream ends
\(see `drover-remote--readings-drop'), when the peer tells, in a message
`unask', that it no longer wants the answer, naming MESSAGE's :ask, and
when a reading past `drover-remote-readings' comes."
  (let* ((ask (plist-get message :ask))
         (id (if (and (stringp ask) (string-match-p drover-remote--id-regexp ask))
                 ask
               (format "here-%d" (cl-incf drover-remote--reading-serial))))
         (link (drover-link connection))
         (entry (list id nil nil))
         (done nil)
         (answer (lambda (value &optional error)
                   (unless done
                     (setq done t)
                     (when-let* ((connection (drover-linked link)))
                       (drover-remote--reading-forget connection entry))
                     (funcall reply value error))))
         (readings (gethash connection drover-remote--readings)))
    (setf (nth 2 entry) answer)
    (when (>= (length readings) drover-remote-readings)
      (drover-remote--reading-stop connection (car (last readings)) "a newer reading replaced it"))
    (puthash connection (cons entry (gethash connection drover-remote--readings)) drover-remote--readings)
    (let ((stop (condition-case err
                    (funcall start answer)
                  (error (funcall answer nil (drover-error-message err)) nil))))
      (unless done
        (setf (nth 1 entry) stop)))))

(defun drover-remote--reading-forget (connection entry)
  "Forget ENTRY, a reading for CONNECTION's peer, without stopping it."
  (let ((readings (delq entry (gethash connection drover-remote--readings))))
    (if readings
        (puthash connection readings drover-remote--readings)
      (remhash connection drover-remote--readings))))

(defun drover-remote--reading-stop (connection entry why)
  "Stop ENTRY, a reading for CONNECTION's peer; answer WHY, unless nil."
  (drover-remote--reading-forget connection entry)
  (pcase-let ((`(,_id ,stop ,answer) entry))
    (when stop
      (drover-with-reporting "remote reading"
        (funcall stop)))
    (when why
      (funcall answer nil why))))

(defun drover-remote--on-unask (connection message)
  "Stop the reading for CONNECTION's peer whose :ask MESSAGE names."
  (when-let* ((ask (plist-get message :ask))
              ((stringp ask))
              (entry (assoc ask (gethash connection drover-remote--readings))))
    (drover-remote--reading-stop connection entry "the peer no longer wants it")))

(defun drover-remote--readings-drop (connection)
  "Stop the readings for the peer of CONNECTION, whose stream ended."
  (dolist (entry (gethash connection drover-remote--readings))
    (drover-remote--reading-stop connection entry nil))
  (remhash connection drover-remote--readings))

(defun drover-remote-readings-count (&optional connection)
  "Return how many readings this host runs for its peers, or for CONNECTION's."
  (if connection
      (length (gethash connection drover-remote--readings))
    (apply #'+ (mapcar #'length (hash-table-values drover-remote--readings)))))

;;;; Prompts

(declare-function drover-prompts-remote-answer "drover-prompts" (message reply))

(defun drover-remote--on-prompts (connection message reply)
  "Answer CONNECTION's peer's MESSAGE asking the prompts this host's user sent.
Through REPLY, once read: this host reads its own (see
`drover-prompts-remote-answer'), stopping when nobody waits any more
\(see `drover-remote--read-for')."
  (require 'drover-prompts)
  (drover-remote--read-for
   connection message
   (lambda (answer)
     (drover-prompts-remote-answer message
                                   (lambda (value &optional error)
                                     (drover-with-reporting "remote prompts"
                                       (funcall answer value error)))))
   reply))

(declare-function drover-permissions-remote-answer "drover-permissions" (message reply))

(defun drover-remote--on-permissions (connection message reply)
  "Answer CONNECTION's peer's MESSAGE asking this host's permission prompts.
Through REPLY, once read: this host reads its own ledger (see
`drover-permissions-remote-answer'), stopping when nobody waits any
more (see `drover-remote--read-for')."
  (require 'drover-permissions)
  (drover-remote--read-for
   connection message
   (lambda (answer)
     (drover-permissions-remote-answer message
                                       (lambda (value &optional error)
                                         (drover-with-reporting "remote permissions"
                                           (funcall answer value error)))))
   reply))

(declare-function drover-routines-remote-answer "drover-routines" (message reply))

(defun drover-remote--on-routines (connection message reply)
  "Answer CONNECTION's peer's MESSAGE asking the routines of this host's agents.
Through REPLY, once read: this host reads its own (see
`drover-routines-remote-answer'), stopping when nobody waits any more
\(see `drover-remote--read-for')."
  (require 'drover-routines)
  (drover-remote--read-for
   connection message
   (lambda (answer)
     (drover-routines-remote-answer message
                                    (lambda (value &optional error)
                                      (drover-with-reporting "remote routines"
                                        (funcall answer value error)))))
   reply))

(defun drover-remote-hosts ()
  "Return the peers owning sessions, as (NAME LABEL STATE), in order.
STATE is `ready' for a peer connected, `offline' for one not."
  (mapcar (lambda (peer)
            (list (drover-remote--peer-name peer) (drover-remote--label peer)
                  (if (eq (drover-remote--peer-state peer) 'open) 'ready 'offline)))
          (seq-remove #'drover-remote--viewer-p (drover-remote--peers))))

(defun drover-remote-host-open-p (name)
  "Return non-nil when the peer NAME owns sessions and is connected.
For what this host asks of NAME about its sessions, such as their goals."
  (when-let* ((peer (drover-remote--peer name)))
    (and (eq (drover-remote--peer-state peer) 'open)
         (not (drover-remote--viewer-p peer)))))

(defun drover-remote-ask (name op request callback seconds)
  "Ask the peer NAME the request OP of REQUEST, for CALLBACK, within SECONDS.
OP is a request a peer reads a period with, such as \"prompts\";
REQUEST is a plist of :since and :until, float times; CALLBACK gets
\(REPLY ERROR) once.  Return a function telling the peer to stop
reading, once called before it answered (message `unask'), or nil
when NAME is no peer."
  (if-let* ((peer (drover-remote--peer name)))
      (let ((ask (drover-remote--action-id peer))
            (link (drover-link peer))
            (answered nil))
        (drover-remote--request peer (append (list :op op :ask ask) request)
                                (lambda (reply error)
                                  (setq answered t)
                                  (funcall callback reply error))
                                (+ (float-time) seconds) t)
        (lambda ()
          (unless answered
            (setq answered t)
            (when-let* ((peer (drover-linked link))
                        (connection (drover-remote--peer-connection peer)))
              (drover-remote--send connection (list :t "unask" :ask ask))))))
    (funcall callback nil (format "%s is not a peer" name))
    nil))

(defun drover-remote-ask-prompts (name request callback seconds)
  "Ask the peer NAME for the prompts REQUEST tells, for CALLBACK, within SECONDS.
See `drover-remote-ask'."
  (drover-remote-ask name "prompts" request callback seconds))

(defun drover-remote--request-handler (connection message reply)
  "Answer MESSAGE, a request of CONNECTION's peer, through REPLY, or its error."
  (let ((answered nil))
    (condition-case err
        (drover-remote--answer connection message
                               (lambda (value &optional error)
                                 (unless answered
                                   (setq answered t)
                                   (funcall reply value error))))
      (error
       (unless answered
         (setq answered t)
         (funcall reply nil (drover-error-message err)))))))

;;;; Peers as backends

(defun drover-remote--backend-name (name)
  "Return the symbol of the backend of the peer NAME."
  (intern (concat "remote:" name)))

(defun drover-remote--register (peer)
  "Register PEER's backend, whose sessions are the owner's records."
  (let ((name (drover-remote--peer-name peer)))
    (drover-register-backend
     (drover-remote--peer-backend peer)
     :label (drover-remote--label peer)
     :remote name
     :sessions (lambda ()
                 (when-let* ((peer (drover-remote--peer name)))
                   (hash-table-values (drover-remote--peer-records peer))))
     :session (lambda (key)
                (when-let* ((peer (drover-remote--peer name)))
                  (drover-remote--peer-session peer key)))
     ;; Every change comes reported, branches too, as the owner reads
     ;; them: a refresh lists none again but with FULL.
     :reports-changes t
     :open (lambda (session &optional _other-window)
             (drover-remote-open session))
     ;; A mirror of its terminal, or its OpenCode buffer, while open here.
     :buffer (lambda (session)
               (when-let* ((peer (drover-remote--peer name)))
                 (or (drover-remote--mirror-buffer peer (drover-session-id session))
                     (drover-remote--oc-buffer name (drover-session-id session)))))
     ;; Those of all its sessions, in one look through the buffers.
     :buffers (lambda ()
                (when-let* ((peer (drover-remote--peer name)))
                  (drover-remote--session-buffers peer)))
     :recap (lambda (session callback)
              (if-let* ((peer (drover-remote--peer name)))
                  (drover-remote--recap peer session callback)
                (funcall callback (list :failure (format "%s is not a peer" name)))))
     :last-reply (lambda (session limit callback)
                   (if-let* ((peer (drover-remote--peer name)))
                       (drover-remote--last-reply peer session limit callback)
                     (funcall callback (list :failure (format "%s is not a peer" name)))))
     :preview (lambda (session callback)
                (if-let* ((peer (drover-remote--peer name)))
                    (drover-remote--preview peer session callback)
                  (funcall callback nil)))
     ;; The changes of a session, computed by its owner.
     :review (lambda (session scope callback)
               (if-let* ((peer (drover-remote--peer name)))
                   (drover-remote--review peer session scope callback)
                 (funcall callback (list :failure (format "%s is not a peer" name)))))
     ;; A file a review names, read there; its tree reached through TRAMP, when told how.
     :read-file (lambda (session scope file) (drover-remote--read-file name session scope file))
     :file-name (lambda (_session file) (drover-remote--file-name name file))
     :history (lambda (callback)
                (when-let* ((peer (drover-remote--peer name)))
                  (drover-remote--fetch peer "history" callback)))
     :archived (lambda (callback)
                 (when-let* ((peer (drover-remote--peer name)))
                   (drover-remote--fetch peer "archived" callback)))
     :prefetch (lambda (sessions)
                 (when-let* ((peer (drover-remote--peer name)))
                   (drover-remote--prefetch peer sessions)))
     ;; What they changed, read by their owner, which their records tell.
     :prefetch-changes (lambda (sessions)
                         (when-let* ((peer (drover-remote--peer name)))
                           (drover-remote--prefetch peer sessions 'changes)))
     ;; What was said, searched there by its own backends.
     :search (lambda (query scope callback) (drover-remote--search name query scope callback))
     ;; Actions, which the owner performs and confirms.
     :supports (lambda (session operation) (drover-remote--supports name session operation))
     :unsupported (lambda (session operation) (drover-remote--unsupported name session operation))
     :batches t
     :interrupt (drover-remote--confirming name "interrupt")
     :interrupt-confirms t
     :mark-seen (drover-remote--confirming name "mark-seen")
     :mark-seen-confirms t
     :archive (drover-remote--confirming name "archive")
     :archive-confirms t
     :unarchive (drover-remote--confirming name "unarchive")
     :unarchive-confirms t
     :delete (drover-remote--confirming name "delete")
     :delete-confirms t
     ;; The owner wraps it up, and tells how it ended.
     :wrap-up (drover-remote--confirming name "wrap-up")
     :wrap-up-confirms t
     :rename (lambda (session title) (drover-remote--rename name session title))
     ;; The owner notifies of its sessions, and keeps the choice.
     :set-notify (lambda (session on then else)
                   (drover-remote--act name "notify" session (list :on (if on t :false)) then else))
     ;; The owner tells its sessions' status, and keeps the choice.
     :set-background-work (lambda (session on then else)
                            (drover-remote--act name "background-work" session
                                                (list :on (if on t :false)) then else))
     ;; The owner watches its sessions for stalls, and keeps the choice.
     :set-stall-watch (lambda (session on then else)
                        (drover-remote--act name "stall-watch" session
                                            (list :on (if on t :false)) then else))
     :respond (lambda (session) (drover-remote--respond name session))
     ;; Asked here, as of a session of this host; the owner dismisses or queues.
     :check #'drover-pending-check
     :waits #'drover-pending-waits
     :dismiss (drover-remote--confirming name "dismiss")
     :dismiss-confirms t
     ;; The owner forks, compacts, takes prompts back and summarizes.
     :fork #'drover-fork-shown
     :fork-hidden (lambda (session then else) (drover-remote--fork name session then else))
     :compact (lambda (session) (drover-remote--compact name session))
     :fit-width (lambda (session columns) (drover-remote--set-width name session columns))
     :pending-prompts (lambda (session) (drover-remote--pending-there name session))
     :edit-pending (lambda (session) (drover-remote--edit-pending name session))
     :summarize (drover-remote--confirming name "summarize")
     :send (lambda (session text token &optional attachments)
             (drover-remote--send-prompt name session text token attachments))
     ;; The files of the prompt's attachments, whatever their backend, go there.
     :any-attachments t
     ;; Options the owner applies, before a prompt.
     :apply-options (lambda (session options then &optional else)
                      (drover-remote--apply-options-there name session options then else))
     :settable (lambda (session) (drover-remote--settable-there name session))
     ;; Without asking, as agents act (see `drover-anvil').
     :submit (lambda (session text then else) (drover-remote--submit name session text then else))
     :requests (lambda (session callback) (drover-remote--fetch-requests name session callback))
     :answer (lambda (session id answer then else)
               (drover-remote--answer-request name session id answer then else)))))

(defun drover-remote--add-peer (state name properties &optional ephemeral)
  "Add the peer NAME with PROPERTIES to STATE, registering its backend.
EPHEMERAL non-nil for one accepted without configuration."
  (let ((peer (drover-remote--peer-blank)))
    (setf (drover-remote--peer-name peer) name
          (drover-remote--peer-properties peer) properties
          (drover-remote--peer-ephemeral peer) ephemeral
          (drover-remote--peer-backend peer) (drover-remote--backend-name name))
    (puthash name peer (drover-remote--state-peers state))
    (setf (drover-remote--state-order state)
          (append (delete name (drover-remote--state-order state)) (list name)))
    ;; A viewer has no sessions to list.
    (unless (plist-get properties :viewer)
      (drover-remote--register peer)
      (drover-remote--restore peer))
    (drover-remote--adopt-mirrors peer)
    peer))

(defun drover-remote--close (peer why)
  "Close PEER for good, for WHY: its sessions go, its dialer too."
  (drover-remote--fail peer why)
  (drover-remote--set-state peer 'closed)
  (drover-remote--reset-queue peer)
  (drover-remote--drop-asks peer (format "%s closed: %s" (drover-remote--label peer) why))
  (when (drover-remote--peer-standby peer)
    (cancel-timer (drover-remote--peer-standby peer))
    (setf (drover-remote--peer-standby peer) nil))
  (setf (drover-remote--peer-connection peer) nil
        (drover-remote--peer-epoch peer) nil
        (drover-remote--peer-rev peer) nil)
  (clrhash (drover-remote--peer-ops peer))
  (clrhash (drover-remote--peer-rows peer))
  (when (drover-remote--peer-settable peer)
    (clrhash (drover-remote--peer-settable peer)))
  (drover-remote--catalog-forget (drover-remote--peer-name peer))
  (drover-remote--fail-outbox peer (format "%s closed: %s" (drover-remote--label peer) why))
  (drover-remote--fail-awaited peer (format "%s closed: %s" (drover-remote--label peer) why))
  (drover-remote--oc-close peer)
  (let ((keys (hash-table-keys (drover-remote--peer-records peer))))
    (clrhash (drover-remote--peer-records peer))
    (drover-remote--report peer keys)))

(defun drover-remote--remove-peer (state peer why &optional kind)
  "Remove PEER from STATE, telling it WHY: its sessions and backend go.
KIND is the farewell (see `drover-remote--bye'), \"dropped\" by default.
What is held of its sessions goes too, but on a \"restart\"."
  (dolist (candidate (drover-remote--peer-candidates peer))
    (drover-remote--bye (car candidate) (or kind "dropped") why))
  (dolist (timer (list (drover-remote--peer-grace peer) (drover-remote--peer-flusher peer)))
    (when timer (cancel-timer timer)))
  (when-let* ((dialed (drover-remote--peer-dialed peer)))
    (setf (drover-remote--peer-dialed peer) nil)
    (spyglass-disconnect dialed))
  (drover-remote--close peer why)
  (unless (equal kind "restart")
    (drover-remote--held-forget (drover-remote--peer-name peer)))
  (when (cdr (drover-remote--peer-prefetch peer))
    (cancel-timer (cdr (drover-remote--peer-prefetch peer))))
  (remhash (drover-remote--peer-name peer) (drover-remote--state-peers state))
  (setf (drover-remote--state-order state)
        (delete (drover-remote--peer-name peer) (drover-remote--state-order state)))
  (drover-unregister-backend (drover-remote--peer-backend peer)))

(defun drover-remote--configured ()
  "Return `drover-remote-peers' checked, entries (NAME . PROPERTIES) valid."
  (let ((seen nil) (valid nil))
    (pcase-dolist (`(,name . ,properties) drover-remote-peers)
      (cond
       ((not (and (stringp name) (string-match-p drover-remote--name-regexp name)))
        (drover-warn "drover-remote-peers: %S is not a host name" name))
       ((drover-host-local-p name)
        (drover-warn "drover-remote-peers: %s is this host" name))
       ((member (downcase name) seen))
       (t (push (downcase name) seen)
          (push (cons (downcase name) (and (proper-list-p properties) properties)) valid))))
    (nreverse valid)))

(defun drover-remote-reconfigure ()
  "Follow `drover-remote-peers': add, change and remove peers as it says.
A peer no longer configured is told so and its sessions go; a peer
added is dialed if it says so.  A peer this host dialed is dialed anew
once it is reached otherwise, and no more once it is not to be dialed."
  (interactive)
  (let ((state (or (drover-remote--current)
                   (user-error "Enable `drover-remote-mode' first")))
        (configured (drover-remote--configured)))
    (dolist (peer (drover-remote--peers))
      (unless (or (assoc (drover-remote--peer-name peer) configured)
                  (drover-remote--peer-ephemeral peer))
        (drover-remote--remove-peer state peer (format "%s dropped %s" drover-host
                                                       (drover-remote--peer-name peer)))))
    (setf (drover-remote--state-order state)
          (append (mapcar #'car configured)
                  (seq-remove (lambda (name) (assoc name configured))
                              (drover-remote--state-order state))))
    (pcase-dolist (`(,name . ,properties) configured)
      (let ((peer (gethash name (drover-remote--state-peers state))))
        (if peer
            (progn (setf (drover-remote--peer-properties peer) properties
                         (drover-remote--peer-ephemeral peer) nil)
                   (drover-remote--redial-if-moved peer)
                   (cond
                    ((not (plist-get properties :viewer)) (drover-remote--register peer))
                    ((memq (drover-remote--peer-backend peer) (drover-backends))
                     ;; Configured a viewer now: what it listed goes.
                     (drover-remote--close peer "a viewer now")
                     (drover-remote--held-forget name)
                     (drover-unregister-backend (drover-remote--peer-backend peer)))))
          (setq peer (drover-remote--add-peer state name properties)))
        (when (eq (drover-remote--peer-state peer) 'closed)
          (drover-remote--set-state peer 'waiting))
        ;; Connected already through its dialing, this host dials too when
        ;; its own connection would be the one kept.
        (when (and (plist-get properties :dial)
                   (or (not (drover-remote--peer-connection peer))
                       (drover-remote--preferred-ours-p peer)))
          (drover-remote--dial peer))))))

;;;; How peers stand

(defun drover-remote--last-heard (peer)
  "Return when PEER was last heard from, a float time, or nil."
  (let ((connection (drover-remote--peer-connection peer)))
    (max (or (drover-remote--peer-heard peer) 0)
         (or (and connection (ignore-errors (spyglass-connection-last-recv connection))) 0))))

(defun drover-remote--state-line (peer &optional now)
  "Return how PEER stands at NOW, on one line."
  (let* ((now (or now (float-time)))
         (state (drover-remote--peer-state peer))
         (dialed (drover-remote--peer-dialed peer))
         (heard (drover-remote--last-heard peer))
         (attempts (and dialed (ignore-errors (spyglass-connection-attempts dialed))))
         (next (and dialed (fboundp 'spyglass-connection-next-attempt)
                    (ignore-errors (spyglass-connection-next-attempt dialed)))))
    (drover-bound-line
     (concat (and (drover-remote--viewer-p peer) "viewer, ")
             (pcase state
               ('open "connected")
               ('connecting "connecting")
               ('reconnecting "reconnecting")
               ('closed "closed")
               (_ (if (plist-get (drover-remote--peer-properties peer) :dial)
                      "standing by"
                    "waiting for it to connect")))
             (and attempts (> attempts 0) (format ", attempt %d" attempts))
             (and next (not (eq state 'open))
                  (format ", next in %s" (drover-remote--duration next)))
             (and (> heard 0) (not (eq state 'open))
                  (format ", last heard from %s ago" (opencode-format-age heard now)))
             (and (drover-remote--peer-error peer) (not (eq state 'open))
                  (concat ": " (drover-remote--peer-error peer)))))))

(defun drover-remote--duration (seconds)
  "Return SECONDS, a duration, on a few characters: 4s, 2m 30s, 1h 5m."
  (let ((seconds (max 0 (round seconds))))
    (cond ((< seconds 60) (format "%ds" seconds))
          ((< seconds 3600) (format "%dm %02ds" (/ seconds 60) (% seconds 60)))
          (t (format "%dh %02dm" (/ seconds 3600) (/ (% seconds 3600) 60))))))

(defun drover-remote--host-label (host)
  "Return how views name HOST, for `drover-host-label-function'."
  (when-let* ((peer (and host (or (drover-remote--peer host) (drover-remote--find-peer host)))))
    (drover-remote--label peer)))

(defun drover-remote--host-state (host)
  "Return how HOST stands when its sessions are stale, else nil.
For `drover-host-state-function'."
  (when-let* ((peer (drover-remote--peer host))
              ((drover-remote--peer-stale peer)))
    (drover-remote--state-line peer)))

(defun drover-remote--host-names ()
  "Return the names of the peers, in order, for `drover-hosts-function'.
Viewers, owning no sessions, are left out: no group, column nor filter."
  (when-let* ((state (drover-remote--current)))
    (seq-remove (lambda (name)
                  (when-let* ((peer (gethash name (drover-remote--state-peers state))))
                    (drover-remote--viewer-p peer)))
                (drover-remote--state-order state))))

(defun drover-remote-peer-stats (name)
  "Return what the peer NAME counted and measured, a plist, or nil.
Records and messages applied, slices and the longest, snapshots,
subscriptions and gaps; for this host serving it, under :serving, among
its counts, :held, the revision of this host the peer holds, which each
change of a session raises while a peer is subscribed, not a count of
sessions, and :dirty, how many sessions changed since are still to send."
  (when-let* ((state (drover-remote--current))
              (peer (drover-remote--peer name)))
    (append (list :state (drover-remote--peer-state peer)
                  :sessions (hash-table-count (drover-remote--peer-records peer))
                  :epoch (drover-remote--peer-epoch peer)
                  :rev (drover-remote--peer-rev peer)
                  :stale (and (drover-remote--peer-stale peer) t)
                  :error (drover-remote--peer-error peer)
                  :dialed (and (drover-remote--peer-dialed peer) t)
                  :through (let ((connection (drover-remote--peer-connection peer)))
                             (cond ((null connection) nil)
                                   ((spyglass-connection-transport connection) 'dialed)
                                   (t 'accepted))))
            (drover-remote--peer-stats peer)
            (let ((serving nil))
              (maphash (lambda (_connection sub)
                         (when (equal (drover-remote--sub-peer sub) name)
                           (setq serving (append (list :held (drover-remote--sub-held sub)
                                                       :dirty (hash-table-count (drover-remote--sub-dirty sub)))
                                                 (drover-remote--sub-stats sub)))))
                       (drover-remote--state-subs state))
              (and serving (list :serving serving))))))

(defun drover-remote-owner-stats ()
  "Return how this host serves its sessions, a plist, nil when the mode is off."
  (when-let* ((state (drover-remote--current)))
    (list :epoch (drover-remote--state-epoch state)
          :rev (drover-remote--state-rev state)
          :served (hash-table-count (drover-remote--state-sent state))
          :tombstones (drover-remote--state-tomb-count state)
          :floor (drover-remote--state-floor state)
          :subscribers (hash-table-count (drover-remote--state-subs state)))))

(defun drover-remote-status ()
  "Show how the peers stand: connections, sessions, revisions, errors."
  (interactive)
  (let ((state (or (drover-remote--current) (user-error "`drover-remote-mode' is off")))
        (now (float-time)))
    (with-current-buffer (get-buffer-create "*drover remote*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "This host: %s, epoch %s, revision %d, %d sessions served\n\n"
                        drover-host (drover-remote--state-epoch state) (drover-remote--state-rev state)
                        (hash-table-count (drover-remote--state-sent state))))
        (dolist (peer (drover-remote--peers))
          (let ((connection (drover-remote--peer-connection peer))
                (stats (drover-remote-peer-stats (drover-remote--peer-name peer))))
            (insert (format "%s (%s), %s access\n" (drover-remote--label peer)
                            (drover-remote--peer-name peer) (drover-remote--access peer))
                    (format "  %s\n" (drover-remote--state-line peer now))
                    (format "  %d sessions, revision %s of epoch %s\n"
                            (plist-get stats :sessions) (plist-get stats :rev) (plist-get stats :epoch)))
            (when connection
              (insert (format "  through a connection %s, round trip %s, clock offset %s\n"
                              (if (spyglass-connection-transport connection) "this host dialed" "it dialed")
                              (let ((rtt (spyglass-connection-rtt connection)))
                                (if rtt (format "%.1f ms" (* 1000 rtt)) "unknown"))
                              (let ((offset (spyglass-connection-clock-offset connection)))
                                (if offset (format "%.3f s" offset) "unknown")))))
            (when-let* ((serving (plist-get stats :serving)))
              (insert (format "  served up to revision %s, %d sessions to send\n"
                              (plist-get serving :held) (plist-get serving :dirty))))
            (when-let* (((featurep 'drover-remote-push))
                        (line (drover-remote-push-status peer)))
              (insert (format "  %s\n" line)))
            (let ((mirrors nil))
              (maphash (lambda (key _buffer)
                         (when-let* ((buffer (drover-remote--mirror-buffer peer key)))
                           (push (format "%s (%s)" (buffer-name buffer) (spyglass-mirror-state buffer)) mirrors)))
                       (copy-hash-table (drover-remote--peer-mirrors peer)))
              (when mirrors
                (insert (format "  mirrored here: %s\n" (string-join (nreverse mirrors) ", ")))))
            (let ((shared nil))
              (maphash (lambda (id entry)
                         (when (rassoc (drover-remote--peer-name peer) (plist-get entry :viewers))
                           (push id shared)))
                       (drover-remote--state-shares state))
              (when shared
                (insert (format "  terminals of this host it may mirror: %s\n"
                                (string-join (sort shared #'string<) ", ")))))
            (insert (format "  %s\n" (or (drover-remote--refusal peer)
                                         (format "takes actions, granting this host %s access"
                                                 (drover-remote--peer-granted peer)))))
            (when-let* ((error (drover-remote--peer-error peer)))
              (insert (format "  last error, %s ago: %s\n"
                              (opencode-format-age (or (drover-remote--peer-error-time peer) now) now)
                              error)))
            (when-let* ((history (drover-remote--peer-history peer)))
              (insert "  history, newest first:\n")
              (dolist (event (seq-take history 30))
                (pcase-let ((`(,time ,kind ,text ,count ,first . ,_) event))
                  (insert (format "    %s %-9s %s%s\n" (format-time-string "%H:%M:%S" time) kind text
                                  (if (and count (> count 1))
                                      (format " (%d times since %s)" count
                                              (format-time-string "%H:%M:%S" first))
                                    ""))))))
            (insert "\n")))
        (goto-char (point-min))
        (special-mode))
      (display-buffer (current-buffer)))))

(defun drover-remote-check ()
  "Check that each peer this host dials is reachable, and tell what fails.
SSH runs as the connection runs it, without a prompt (BatchMode), and
reads spyglass's registration file there.  A peer backing off, still
unreachable, is tried again at once, its delays starting over (see
`drover-remote-backoff')."
  (interactive)
  (dolist (peer (drover-remote--peers))
    (drover-remote--retry-now peer "checked by the user")
    (let* ((properties (drover-remote--peer-properties peer))
           (name (drover-remote--peer-name peer)))
      (when (and (plist-get properties :dial) (not (plist-get properties :local)))
        (let* ((reach (drover-remote--reach peer))
               (program (plist-get reach :program))
               (buffer (generate-new-buffer " *drover remote check*" t)))
          (make-process
           :name "drover-remote-check" :buffer buffer :noquery t :connection-type 'pipe
           :command (append (list program) (plist-get reach :args)
                            (list "-o" "BatchMode=yes" (plist-get reach :ssh)
                                  (concat "cat " (plist-get reach :file))))
           :sentinel (lambda (process _event)
                       (unless (process-live-p process)
                         (drover-with-reporting "remote check"
                           (let ((output (with-current-buffer buffer (buffer-string))))
                             (kill-buffer buffer)
                             (if (and (zerop (process-exit-status process))
                                      (string-match-p "\"port\"" output))
                                 (drover-message "%s: reachable, spyglass registered" name)
                               (drover-warn "%s: %s %s failed: %s" name program (plist-get reach :ssh)
                                            (or (drover-bound-line output) "no output")))))))))))))

;;;; Showing a session of a peer

(defvar-local drover-remote--shown nil
  "The session of a peer the current buffer shows, as (PEER-NAME . KEY).")

(defvar-local drover-remote--note nil
  "Why the current buffer shows a session of a peer as its host tells it, or nil.
Rather than mirror its terminal: a line.")

(defvar-local drover-remote--mirror-kind nil
  "What the current buffer mirrors of a session of a peer, \"terminal\" or \"shell\".
Nil in a buffer that mirrors none.")

(defvar-local drover-remote--reopens 0
  "Times the current mirror was opened anew since it was last live.
Counted from 0 again as its peer connects anew: see
`drover-remote--reopen-mirrors'.")

(defvar-local drover-remote--killed-there nil
  "Non-nil once the owner killed the terminal the current mirror showed.
Its reason (\"killed\") then makes way for a line saying so.")

(define-derived-mode drover-remote-session-mode special-mode "Drover remote"
  "A session of another host, as its host tells it: read only.
\\[revert-buffer] shows it anew, as its host tells it now; the keys of
drover's sessions act on it through its host."
  (setq-local drover-session-at-point-function #'drover-remote--shown-session)
  (setq-local revert-buffer-function #'drover-remote--revert)
  (drover-remote--remap-headings))

(defun drover-remote--remap-headings ()
  "Show the Markdown headings of the current buffer as opencode.el's buffers do."
  (when (bound-and-true-p opencode-remap-headings)
    (dolist (face '(markdown-ts-heading-1 markdown-ts-heading-2 markdown-ts-heading-3
                                          markdown-ts-heading-4 markdown-ts-heading-5 markdown-ts-heading-6
                                          markdown-ts-setext-heading))
      (face-remap-add-relative face 'opencode-heading))))

(defun drover-remote--shown-session ()
  "Return the session the current buffer shows, as its host last told it."
  (when-let* ((shown drover-remote--shown)
              (peer (drover-remote--peer (car shown))))
    (drover-remote--peer-session peer (cdr shown))))

(defun drover-remote--revert (&rest _)
  "Show the session of the current buffer anew, for `revert-buffer-function'."
  (if-let* ((session (drover-remote--shown-session)))
      (drover-remote-show session t)
    (user-error "Its host no longer lists this session")))

(defun drover-remote--markdown-ready-p ()
  "Return non-nil when Markdown can be fontified as OpenCode's buffers fontify it."
  (and (require 'markdown-ts-mode nil t)
       (require 'opencode-render nil t)
       (fboundp 'markdown-ts-mode--initialize)
       (fboundp 'treesit-language-available-p)
       (treesit-language-available-p 'markdown)
       (treesit-language-available-p 'markdown-inline)))

(defun drover-remote--markdown (text)
  "Return TEXT, Markdown, fontified as OpenCode's session buffers show it.
Its markup hidden goes, its code blocks are fontified by their
languages; of its properties, only faces, tooltips and displays that
are strings stay.  TEXT plain when Markdown cannot be fontified here."
  (or (and (stringp text)
           (drover-remote--markdown-ready-p)
           (condition-case nil
               (with-temp-buffer
                 (insert text)
                 (setq-local markdown-ts-hide-markup t
                             markdown-ts-enable-code-block-context-mode nil
                             markdown-ts-enable-table-mode nil)
                 (let ((delay-mode-hooks t))
                   (markdown-ts-mode--initialize))
                 (setq-local font-lock-defaults
                             '(nil nil nil nil
                                   (font-lock-fontify-syntactically-function . opencode-fontify-markdown)))
                 (setq-local font-lock-fontify-syntactically-function #'opencode-fontify-markdown)
                 (font-lock-mode 1)
                 (font-lock-ensure)
                 (let ((pieces nil)
                       (position (point-min)))
                   (while (< position (point-max))
                     (let ((next (next-property-change position nil (point-max))))
                       (unless (get-text-property position 'invisible)
                         (let* ((piece (buffer-substring-no-properties position next))
                                (face (get-text-property position 'face))
                                (help (get-text-property position 'help-echo))
                                (display (get-text-property position 'display)))
                           (set-text-properties
                            0 (length piece)
                            (append (and face (list 'face face 'font-lock-face face))
                                    (and (stringp help) (list 'help-echo (drover-bound-line help)))
                                    (and (stringp display) (list 'display (substring-no-properties display))))
                            piece)
                           (push piece pieces)))
                       (setq position next)))
                   (apply #'concat (nreverse pieces))))
             (error nil)))
      text))

(defun drover-remote--section (title)
  "Return the heading of a section of a shown session, TITLE, on its line."
  (concat "\n" (drover-face title 'drover-heading) "\n"))

(defun drover-remote--field (label value)
  "Return the line of a shown session telling VALUE, under LABEL, or nil."
  (when (and value (not (equal value "")))
    (concat (drover-face (format "%-11s" label) 'drover-dim) value "\n")))

(defun drover-remote--details (peer session)
  "Return what SESSION, of PEER, is, as its view's first lines show it."
  (let ((status (drover-session-status session)))
    (concat
     (opencode-session-status-glyph status) " "
     (drover-face (drover-bound-line (format "%s" (drover-session-display-title session))) 'drover-heading)
     "\n\n"
     (drover-remote--field "Host" (concat (drover-remote--label peer)
                                          (and (drover-session-stale session)
                                               (drover-face (concat "  " (drover-remote--state-line peer))
                                                            'drover-host-disconnected))))
     (drover-remote--field "Status" (drover-face (opencode-session-status-label status)
                                                 (opencode-session-status-face status)))
     (drover-remote--field "Harness" (concat (drover-harness-glyph (drover-session-harness session)) " "
                                             (drover-harness-name (drover-session-harness session))))
     (drover-remote--field "Agent" (or (drover-session-agent-display session) (drover-session-agent session)))
     (drover-remote--field "Model" (string-join
                                    (delq nil (list (drover-session-model session)
                                                    (and (drover-session-effort session)
                                                         (drover-face (drover-session-effort session)
                                                                      (if (drover-session-effort-default session)
                                                                          'opencode-setting-inherited
                                                                        'opencode-setting-chosen)))))
                                    " "))
     (drover-remote--field "Directory" (drover-session-directory session))
     (drover-remote--field "Branch" (drover-session-branch session))
     (mapconcat (lambda (request)
                  (drover-remote--field (if (eq (plist-get request :kind) 'question) "Asks" "Permit")
                                        (drover-face (drover-bound-line (plist-get request :summary))
                                                     'opencode-session-status-waiting)))
                (drover-session-requests session) "")
     (when-let* ((refusal (drover-remote--refusal peer)))
       (drover-remote--field "Read only" (drover-face refusal 'drover-dim))))))

(defun drover-remote--recap-text (recap)
  "Return RECAP, as received, as the view of a session shows it."
  (if-let* ((failure (plist-get recap :failure)))
      (concat (drover-remote--section "Last turn") (drover-face failure 'drover-dim) "\n")
    (concat
     (and (plist-get recap :prompt)
          (concat (drover-remote--section "Last prompt")
                  (drover-remote--markdown (plist-get recap :prompt)) "\n"))
     (and (plist-get recap :changes)
          (concat (drover-remote--section "Files changed")
                  (mapconcat (lambda (change)
                               (concat (car change)
                                       (and (nth 1 change) (drover-face (format "  +%d" (nth 1 change)) 'success))
                                       (and (nth 2 change) (drover-face (format " -%d" (nth 2 change)) 'error))
                                       "\n"))
                             (plist-get recap :changes) "")))
     (and (plist-get recap :error)
          (concat (drover-remote--section "Error")
                  (drover-face (plist-get recap :error) 'error) "\n")))))

(defun drover-remote-show (session &optional again note)
  "Show SESSION, a session of another host, as that host tells it, read only.
What it is, its last reply, Markdown fontified as OpenCode's buffers
show it, its last prompt and the files its last turn changed, fetched
through its host.  Its turn ended unseen is marked seen there, as
viewing it there would.  AGAIN non-nil shows it anew in the current
window, without taking another.  NOTE, a line, tells why its terminal
is not mirrored instead; shown anew, the note stays."
  (let ((buffer (drover-remote--show-buffer session again note)))
    (unless again
      (pop-to-buffer-same-window buffer))
    buffer))

(defun drover-remote--show-buffer (session &optional again note)
  "Return the buffer showing SESSION, of another host, as its host tells it.
Made or shown anew, its details fetched through its host, but displayed
in no window: see `drover-remote-show' for AGAIN and NOTE."
  (let* ((host (drover-session-host session))
         (peer (or (drover-remote--peer host) (user-error "No peer %s" host)))
         (buffer (get-buffer-create (format "*drover %s: %s*" (drover-remote--label peer)
                                            (drover-bound-line (drover-session-display-title session) 60)))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'drover-remote-session-mode)
        (drover-remote-session-mode))
      (setq drover-remote--shown (cons (drover-remote--peer-name peer) (drover-session-id session)))
      (unless again
        (setq drover-remote--note note))
      ;; A conversation shown before is followed no more.
      (when (featurep 'drover-remote-conversation)
        (drover-remote-conversation-stop))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (drover-remote--details peer session))
        (when drover-remote--note
          (insert (drover-remote--field "Terminal" (drover-face drover-remote--note 'drover-dim))))
        (cl-flet ((last-turn ()
                    (let ((preview-at (point-marker))
                          (recap-at (point-marker)))
                      (set-marker-insertion-type recap-at t)
                      (cl-flet ((put (marker text)
                                  (when (and (buffer-live-p buffer) text)
                                    (with-current-buffer buffer
                                      (let ((inhibit-read-only t))
                                        (save-excursion (goto-char marker) (insert text))
                                        (set-buffer-modified-p nil))))))
                        (drover-remote--preview peer session
                                                (lambda (text)
                                                  (put preview-at
                                                       (concat (drover-remote--section "Last reply")
                                                               (if text (drover-remote--markdown text)
                                                                 (drover-face "Nothing to show." 'drover-dim))
                                                               "\n"))))
                        (drover-remote--recap peer session
                                              (lambda (recap) (put recap-at (drover-remote--recap-text recap))))))))
          (cond
           ((drover-session-stale session))
           ;; Archived, it runs no terminal: what was said shows whole.
           ((drover-session-archived-p session)
            (require 'drover-remote-conversation)
            (insert (drover-remote--section "Conversation"))
            (drover-remote-conversation-insert peer session #'last-turn))
           (t (last-turn))))
        (set-buffer-modified-p nil)
        (goto-char (point-min))))
    (drover-remote--seen-here peer session)
    buffer))

(defun drover-remote--seen-here (peer session)
  "Mark SESSION of PEER seen there if its turn ended unseen."
  (when (and (memq (drover-session-status session) '(done failed))
             (not (drover-remote--refusal peer session "mark-seen")))
    (drover-remote--act (drover-remote--peer-name peer) "mark-seen" session nil #'ignore
                        (let ((link (drover-link peer)))
                          (lambda (message)
                            (drover-remote--event (drover-linked link) 'error "marking seen: %s" message))))))

;;;; Mirrors of a peer's terminals

(defun drover-remote--mirror-p (buffer)
  "Return non-nil when BUFFER mirrors the terminal of a peer's session.
Its mode is read first: reading a variable in a buffer where it is not
local searches every variable local there, hundreds in an Org buffer,
and the lists look for the mirror of every session of a peer they draw."
  (and (provided-mode-derived-p (buffer-local-value 'major-mode buffer) 'spyglass-mirror-mode)
       (buffer-local-value 'drover-remote--mirror-kind buffer)
       (local-variable-p 'spyglass--mirror buffer)))

(defun drover-remote--fit-width (window)
  "Have the terminal that WINDOW mirrors take the width of WINDOW, and keep it.
Return non-nil when WINDOW shows a mirror of a peer's terminal.  For
`claude-code-ide-reflow-fit-width-functions', so that the command
fitting a terminal of this host fits one of a peer too."
  (when (drover-remote--mirror-p (window-buffer window))
    (let ((session (with-current-buffer (window-buffer window)
                     (or (drover-remote--shown-session)
                         (user-error "Its host no longer lists this session")))))
      (unless (drover-supports-p session :fit-width)
        (user-error "%s" (or (drover-unsupported-reason session :fit-width)
                             "Its terminal keeps no width of its own")))
      (drover-backend-call session :fit-width (window-max-chars-per-line window))
      t)))

(add-hook 'claude-code-ide-reflow-fit-width-functions #'drover-remote--fit-width)

(defun drover-remote--mirror-buffers (name key)
  "Return the live buffers mirroring the peer NAME's session KEY, newest first.
Found by what they show (`drover-remote--shown'), which they keep
whatever remote layer made them: a layer made anew, as reloading a
drover whose structures changed makes it, knows none of them."
  (seq-filter (lambda (buffer)
                (and (drover-remote--mirror-p buffer)
                     (equal (buffer-local-value 'drover-remote--shown buffer) (cons name key))))
              (buffer-list)))

(defvar drover-remote--oc-buffers)

(defun drover-remote--session-buffers (peer)
  "Return the buffers showing PEER's sessions here, an alist (KEY . BUFFER).
KEY is a session's identifier here, its owner's key.  As the proxy's
:buffer tells each, its terminal mirrored first, the one PEER holds,
else a live mirror, else another, then its OpenCode buffer: in one look
through `buffer-list', for what looks at the buffers of every session."
  (let ((name (drover-remote--peer-name peer))
        (found (make-hash-table :test #'equal))
        (buffers nil))
    (maphash (lambda (key buffer) (when (buffer-live-p buffer) (puthash key buffer found)))
             (drover-remote--peer-mirrors peer))
    (dolist (buffer (buffer-list))
      (when (drover-remote--mirror-p buffer)
        (pcase (buffer-local-value 'drover-remote--shown buffer)
          (`(,(pred (equal name)) . ,key)
           (let ((had (gethash key found)))
             (when (or (null had)
                       (and (not (gethash key (drover-remote--peer-mirrors peer)))
                            (eq (spyglass-mirror-state had) 'closed)
                            (not (eq (spyglass-mirror-state buffer) 'closed))))
               (puthash key buffer found)))))))
    (maphash (lambda (shown buffer)
               (when (and (equal (car shown) name) (buffer-live-p buffer) (not (gethash (cdr shown) found)))
                 (puthash (cdr shown) buffer found)))
             drover-remote--oc-buffers)
    (maphash (lambda (key buffer) (push (cons key buffer) buffers)) found)
    buffers))

(defun drover-remote--mirror-buffer (peer key)
  "Return the live buffer mirroring the terminal of PEER's session KEY, or nil.
The one PEER holds, else one of the buffers mirroring it (see
`drover-remote--mirror-buffers'), which PEER adopts: a live mirror
first.  One session has one mirror: other buffers of it are
duplicates, which `drover-remote--adopt-mirrors' closes."
  (let ((buffer (gethash key (drover-remote--peer-mirrors peer))))
    (if (buffer-live-p buffer)
        buffer
      (remhash key (drover-remote--peer-mirrors peer))
      (let* ((buffers (drover-remote--mirror-buffers (drover-remote--peer-name peer) key))
             (buffer (or (seq-find (lambda (buffer) (not (eq (spyglass-mirror-state buffer) 'closed)))
                                   buffers)
                         (car buffers))))
        (when buffer
          (puthash key buffer (drover-remote--peer-mirrors peer)))
        buffer))))

(defun drover-remote--adopt-mirrors (peer)
  "Have PEER hold the buffers mirroring its sessions, made before it was.
As a remote layer is made anew, its peers knowing no mirror: each
session's mirror is adopted, a live one first, and opened anew if it
closed meanwhile; another buffer of the same session, closed and shown
in no window, is killed, a duplicate, which a remote layer that knew
none of its mirrors made as the session was opened again."
  (let ((name (drover-remote--peer-name peer))
        (keys nil))
    (dolist (buffer (buffer-list))
      (when (drover-remote--mirror-p buffer)
        (let ((shown (buffer-local-value 'drover-remote--shown buffer)))
          (when (equal (car-safe shown) name)
            (cl-pushnew (cdr shown) keys :test #'equal)))))
    (dolist (key keys)
      (let ((kept (drover-remote--mirror-buffer peer key)))
        (dolist (other (drover-remote--mirror-buffers name key))
          (unless (or (eq other kept)
                      (not (eq (spyglass-mirror-state other) 'closed))
                      (get-buffer-window other t))
            (drover-remote--event peer 'mirror "closed %s, a duplicate of %s"
                                  (buffer-name other) (buffer-name kept))
            (drover-kill-buffer other)))))
    (when keys
      (drover-remote--reopen-mirrors peer))))

(defun drover-remote--why-no-mirror (peer session)
  "Return why SESSION of PEER opens as its host tells it, not mirrored, or nil.
A line: an OpenCode session that cannot open in a full buffer here (see
`drover-remote--why-no-opencode'); a peer not connected, or running a
drover or spyglass that shares no terminal; a session archived."
  (let ((label (drover-remote--label peer)))
    (cond
     ((eq (drover-session-origin session) 'opencode)
      (or (drover-remote--why-no-opencode peer)
          (format "An OpenCode session of %s, which opens in an OpenCode buffer" label)))
     ((drover-session-archived-p session) "Archived: it runs no terminal")
     ((not (eq (drover-remote--peer-state peer) 'open))
      (format "%s is not connected: its terminal opens once it is" label))
     ((not (drover-remote--mirrors-p))
      "This host's spyglass mirrors no terminal of drover's: update it")
     ((not (drover-remote--offers-p peer "mirror"))
      (format "%s shares no terminal" label)))))

(defun drover-remote-open (session)
  "Open SESSION, of another host: its terminal mirrored, else its view.
The proxy's :open.  An OpenCode session opens in a full opencode.el
buffer, talking to its owner's service through the owner (see
`drover-remote--open-opencode').  The owner shares its session's
terminal or shell
with this host, which mirrors it in a buffer taking input as the
owner's access allows, sized by the window showing it while the owner
shows it in none; a conversation without one, Claude Code's or
Codex's, is resumed there first, as opening it there would, when this
host may act on it.  Otherwise it shows as its host tells it (see
`drover-remote-show'), saying why.  Killing the mirror leaves the
session running there."
  (let* ((peer (or (drover-remote--peer (drover-session-host session))
                   (user-error "No peer %s" (drover-session-host session))))
         (buffer (drover-remote--mirror-buffer peer (drover-session-id session))))
    (if (and (eq (drover-session-origin session) 'opencode)
             (or (drover-remote--oc-buffer (drover-remote--peer-name peer) (drover-session-id session))
                 (not (drover-remote--why-no-opencode peer))))
        (drover-remote--open-opencode peer session)
      (drover-remote--open-other peer session buffer))))

(defun drover-remote--open-other (peer session buffer)
  "Open SESSION of PEER, not opened in opencode.el: mirrored, else its view.
BUFFER is its mirror, if any.  See `drover-remote-open'."
  (cond
   ((and buffer (not (eq (spyglass-mirror-state buffer) 'closed)))
    (pop-to-buffer-same-window buffer)
    (drover-remote--seen-here peer session)
    buffer)
   ((when-let* ((waiting (drover-remote--opening-buffer (drover-remote--peer-name peer)
                                                        (drover-session-id session))))
      (pop-to-buffer-same-window waiting)
      waiting))
   ((when-let* ((why (drover-remote--why-no-mirror peer session)))
      (drover-remote-show session nil why)))
   (t (drover-remote--open-mirror peer session buffer))))

(defvar-local drover-remote--opening nil
  "In a buffer waiting for a peer to share a session's terminal, (NAME . KEY).
NAME is the peer's, KEY its key of the session.")

(define-derived-mode drover-remote-opening-mode special-mode "Drover remote"
  "A terminal of another host being opened.
Its mirror takes the windows of this buffer once its host shares it;
killing the buffer gives up opening it.  The keys of drover's sessions
act on its session through its host."
  (setq-local drover-session-at-point-function #'drover-remote--shown-session))

(defun drover-remote--opening-buffer (name key)
  "Return the buffer waiting for the peer NAME to share session KEY's terminal."
  (seq-find (lambda (buffer)
              (equal (buffer-local-value 'drover-remote--opening buffer) (cons name key)))
            (buffer-list)))

(defun drover-remote--open-mirror (peer session buffer)
  "Ask PEER for SESSION's terminal and mirror it, in BUFFER if one closed.
The command waits for nothing: BUFFER, else a buffer named as the
mirror is, shows at once what is awaited, and is returned.  PEER's
answer, given within `drover-remote-open-timeout' seconds, or
`drover-remote-resume-timeout' when PEER may resume the session first,
puts the mirror in the windows showing it, else the session as its host
tells it, saying why it has no terminal (see `drover-remote-show').
Killing the waiting buffer meanwhile gives up opening it, PEER
unsharing it later as for any mirror closed."
  (let* ((name (drover-remote--peer-name peer))
         (key (drover-session-id session))
         (label (drover-remote--label peer))
         (title (drover-bound-line (drover-session-display-title session) 60))
         (resume (drover-remote--allows-p (or (drover-remote--peer-granted peer) 'read) "resume"))
         (reuse (and buffer (buffer-live-p buffer) buffer))
         (waiting (or reuse (generate-new-buffer (format "*%s@%s*" title label))))
         (link (drover-link peer))
         (asked (format "Waiting for %s to share the terminal of %s%s..." label title
                        (if resume ", which it resumes first if none runs it" ""))))
    (if reuse
        (drover-remote--mirror-closed-why reuse asked)
      (with-current-buffer waiting
        (drover-remote-opening-mode)
        (setq drover-remote--shown (cons name key))
        (let ((inhibit-read-only t))
          (insert (drover-face asked 'drover-dim) "\n"))
        (set-buffer-modified-p nil)))
    (with-current-buffer waiting
      (setq drover-remote--opening (cons name key)))
    (drover-remote--event peer 'mirror "asking for the terminal of %s" title)
    ;; Shown first: an answer coming at once, as a stream found gone
    ;; gives, takes the windows it shows in.
    (pop-to-buffer-same-window waiting)
    (drover-remote--request
     peer (list :op "mirror" :key (drover-remote--wire-key session)
                :resume (if resume t :false)
                :id (drover-remote--action-id peer))
     (lambda (reply error)
       (drover-with-reporting "remote mirror"
         (when (buffer-live-p waiting)
           (with-current-buffer waiting
             (setq drover-remote--opening nil))
           (when-let* ((peer (drover-linked link)))
             (drover-remote--opened
              peer (or (drover-remote--peer-session peer key) session) waiting reuse
              (cond
               (error (format "Its terminal did not open: %s" error))
               ((stringp (plist-get reply :share)) reply)
               (t (format "%s: %s%s" label
                          (or (drover-remote--line (plist-get reply :none) 200) "it has no terminal")
                          (if (and (not resume) (eq (plist-get reply :resumable) t))
                              (format "; %s grants this host %s access, which resumes nothing" label
                                      (or (drover-remote--peer-granted peer) "read"))
                            "")))))))))
     (+ (float-time) (if resume drover-remote-resume-timeout drover-remote-open-timeout))
     t)
    (window-buffer (selected-window))))

(defun drover-remote--opened (peer session waiting reuse answer)
  "Show in the windows of WAITING what opening SESSION's terminal gave.
PEER is SESSION's host; ANSWER its answer telling the share to mirror,
a plist, else why there is none, a line, shown with the session as its
host tells it.  WAITING is the buffer that waited: REUSE, a mirror that
closed, opened anew in place, else a buffer that goes once replaced."
  (let* ((windows (get-buffer-window-list waiting nil t))
         (shown (if (stringp answer)
                    (drover-remote--show-buffer session nil answer)
                  (unless reuse
                    ;; The mirror takes the name the waiting buffer had.
                    (with-current-buffer waiting
                      (rename-buffer (generate-new-buffer-name " *drover opening*"))))
                  (drover-remote--attach-mirror peer session answer reuse))))
    (unless (eq shown waiting)
      (dolist (window windows)
        (set-window-buffer window shown))
      (if reuse
          (when (stringp answer)
            (drover-remote--mirror-closed-why reuse answer))
        (drover-kill-buffer waiting)))
    ;; The session as its host tells it was marked seen as it was made.
    (when (and windows (not (stringp answer)))
      (drover-remote--seen-here peer session))
    shown))

(defun drover-remote--attach-mirror (peer session reply &optional buffer)
  "Mirror the terminal of SESSION, of PEER, as REPLY, its owner's answer, tells.
In BUFFER when it is a mirror that closed, so that its windows show
the new one; else in a buffer named after SESSION and PEER.  Return the
mirror's buffer, a session buffer: the keys of drover's sessions act
there on SESSION, through PEER."
  (let* ((label (drover-remote--label peer))
         (title (drover-bound-line (drover-session-display-title session) 60))
         (reuse (and buffer (buffer-live-p buffer)
                     (eq (spyglass-mirror-state buffer) 'closed)
                     buffer))
         (kind (if (equal (plist-get reply :kind) "shell") "shell" "terminal"))
         (mirror (spyglass-open (drover-remote--peer-connection peer) (plist-get reply :share)
                                :buffer-name (format "*%s@%s*" title label)
                                :buffer reuse :title title)))
    (with-current-buffer mirror
      (setq-local drover-remote--shown (cons (drover-remote--peer-name peer) (drover-session-id session)))
      (setq-local drover-session-at-point-function #'drover-remote--shown-session)
      (setq-local drover-remote--mirror-kind kind)
      (setq-local spyglass-mirror-mode-line-function #'drover-remote--mirror-mode-line)
      (add-hook 'kill-buffer-hook #'drover-remote--mirror-killed nil t))
    (puthash (drover-session-id session) mirror (drover-remote--peer-mirrors peer))
    (drover-remote--event peer 'mirror "mirroring the %s of %s%s" kind title
                          (if (eq (plist-get reply :input) t) "" ", read only"))
    mirror))

(defun drover-remote--mirror-killed ()
  "Forget the mirror of the buffer being killed: its session runs on there.
For `kill-buffer-hook'; spyglass closes the mirror."
  (drover-with-reporting "remote mirror"
    (when-let* ((shown drover-remote--shown)
                (peer (drover-remote--peer (car shown))))
      (when (eq (gethash (cdr shown) (drover-remote--peer-mirrors peer)) (current-buffer))
        (remhash (cdr shown) (drover-remote--peer-mirrors peer))))))

(defconst drover-remote--reopen-delays '(1 2 5 10 30)
  "Seconds before each attempt to open anew a mirror its owner stopped sharing.
As many attempts as delays: a peer whose remote layer restarts, or
reloads, shares its terminals again at the first.")

(defun drover-remote--mirror-closed-why (buffer why)
  "Have BUFFER, a mirror that closed, tell WHY, a line, not spyglass's reason."
  (when (and (buffer-live-p buffer) (fboundp 'spyglass-mirror-set-closed-reason))
    (spyglass-mirror-set-closed-reason buffer why)))

(defun drover-remote--reopen (peer key buffer)
  "Open anew in BUFFER the mirror of PEER's session KEY, on its connection now.
For a mirror its connection lost for good, one on a connection no
longer kept, or one its owner stopped sharing, as its remote layer
restarted or reloaded (\"unshared\", \"no such share\"): PEER is asked
for the terminal again, which it shares while it runs, at most once per
`drover-remote--reopen-delays', each failure tried again after the
next.  The owner telling the session runs no terminal any more, the
mirror says so: the terminal there was closed.  Not one closed here, nor
one whose terminal was killed there (see
`drover-remote--mirror-state')."
  (let ((connection (drover-remote--peer-connection peer))
        (session (drover-remote--peer-session peer key))
        (label (drover-remote--label peer)))
    (when (and connection session (buffer-live-p buffer)
               (eq (drover-remote--peer-state peer) 'open)
               (drover-remote--offers-p peer "mirror")
               (< (buffer-local-value 'drover-remote--reopens buffer) (length drover-remote--reopen-delays)))
      (let ((state (spyglass-mirror-state buffer))
            (reason (spyglass-mirror-closed-reason buffer)))
        (when (if (eq state 'closed)
                  (not (or (member reason '("killed" "closed here"))
                           (buffer-local-value 'drover-remote--killed-there buffer)))
                (not (eq (spyglass-mirror-connection buffer) connection)))
          (unless (eq state 'closed)
            (spyglass-close buffer))
          (let ((attempt (with-current-buffer buffer (cl-incf drover-remote--reopens))))
            (drover-remote--event peer 'mirror "opening anew the mirror of %s (attempt %d)" (buffer-name buffer) attempt)
            (drover-remote--mirror-closed-why buffer (format "opening it anew, %s sharing it again" label))
            (let ((link (drover-link peer)))
              (drover-remote--request
               peer (list :op "mirror" :key (drover-remote--wire-key session) :resume :false)
               (lambda (reply error)
                 (let ((peer (drover-linked link)))
                   (cond
                    ((not (buffer-live-p buffer)))
                    ((and (null error) (stringp (plist-get reply :share)))
                     (when (eq (spyglass-mirror-state buffer) 'closed)
                       (drover-remote--attach-mirror peer (or (drover-remote--peer-session peer key) session)
                                                     reply buffer)))
                    ((null error)
                     ;; The owner answered: no terminal runs it any more.
                     (drover-remote--event peer 'mirror "the terminal of %s is gone there: %s"
                                           (buffer-name buffer) (or (plist-get reply :none) "no terminal"))
                     (drover-remote--mirror-closed-why buffer (format "the terminal on %s was closed" label)))
                    ((< attempt (length drover-remote--reopen-delays))
                     (drover-remote--event peer 'mirror "could not open anew the mirror of %s: %s"
                                           (buffer-name buffer) error)
                     (run-at-time (nth attempt drover-remote--reopen-delays) nil
                                  (lambda ()
                                    (drover-with-reporting "remote mirror"
                                      (drover-remote--reopen (drover-linked link) key buffer)))))
                    (t
                     (drover-remote--event peer 'mirror "gave up opening anew the mirror of %s: %s"
                                           (buffer-name buffer) error)
                     (drover-remote--mirror-closed-why
                      buffer (format "%s did not share its terminal again: %s" label error))))))))))))))

(defun drover-remote--reopen-mirrors (peer)
  "Open anew the mirrors of PEER that need it, from a timer.
Each is attempted afresh, whatever attempts failed before: PEER has a
new connection, or its remote layer or its record here started anew.
See `drover-remote--reopen'."
  (when (> (hash-table-count (drover-remote--peer-mirrors peer)) 0)
    (run-at-time 0.2 nil
                 (let ((link (drover-link peer)))
                   (lambda ()
                     (drover-with-reporting "remote mirror"
                       (let ((peer (drover-linked link)))
                         (when (eq peer (drover-remote--peer (drover-remote--peer-name peer)))
                           (maphash (lambda (key buffer)
                                      (when (buffer-live-p buffer)
                                        (with-current-buffer buffer (setq drover-remote--reopens 0)))
                                      (drover-remote--reopen peer key buffer))
                                    (copy-hash-table (drover-remote--peer-mirrors peer)))))))))))

(defun drover-remote--mirror-state (buffer state)
  "Follow STATE, the new state of BUFFER, if it mirrors a peer's terminal.
For `spyglass-mirror-state-functions': its history tells it.  A mirror
its owner stopped sharing, as its remote layer restarted or reloaded,
or whose connection closed for good, is opened anew (see
`drover-remote--reopen'); one whose terminal was killed there says the
terminal was closed.  Either is killed once its session is archived,
as `drover-remote--close-archived-mirror' tells.  A buffer its peer
does not hold, made by a remote layer before this one, is adopted,
unless the peer holds another mirror of the session."
  (drover-with-reporting "remote mirror"
    (when-let* (((buffer-live-p buffer))
                ((buffer-local-value 'drover-remote--mirror-kind buffer))
                ;; Closed here, as killing it closes it: nothing to follow.
                ((not (and (eq state 'closed)
                           (equal (spyglass-mirror-closed-reason buffer) "closed here"))))
                (shown (buffer-local-value 'drover-remote--shown buffer))
                (peer (drover-remote--peer (car shown)))
                ((eq (drover-remote--mirror-buffer peer (cdr shown)) buffer)))
      (pcase state
        ('live (with-current-buffer buffer
                 (setq drover-remote--reopens 0 drover-remote--killed-there nil)))
        ('closed
         (let ((reason (spyglass-mirror-closed-reason buffer)))
           (drover-remote--event peer 'mirror "the mirror of %s closed: %s" (buffer-name buffer) reason)
           (cond
            ((equal reason "killed")
             (with-current-buffer buffer (setq drover-remote--killed-there t))
             (drover-remote--close-archived-mirror peer (cdr shown) buffer)
             (drover-remote--mirror-closed-why
              buffer (format "the terminal on %s was closed" (drover-remote--label peer))))
            (t
             (drover-remote--close-archived-mirror peer (cdr shown) buffer)
             (when (buffer-live-p buffer)
               (run-at-time (car drover-remote--reopen-delays) nil
                            (let ((link (drover-link peer))
                                  (key (cdr shown)))
                              (lambda ()
                                (drover-with-reporting "remote mirror"
                                  (drover-remote--reopen (drover-linked link) key buffer))))))))))))))

(defun drover-remote--close-archived-mirror (peer key buffer)
  "Kill BUFFER, the mirror of PEER's session KEY, once its owner archived it.
As archiving a session here closes its buffer: the owner closed its
own, at once or once its turn ended, which closed the mirror, and its
record says archived, or is gone from the sessions it lists, as
archived sessions go.  The mirror closed for whatever reason but being
killed here: told \"killed\", or, its link down meanwhile, asking for a
share gone there (\"no such share\").  What was typed and not sent comes
from the owner (see `drover-remote--on-unsent').  A mirror the owner
closed otherwise, its session still listed, stays readable, saying why;
so does every mirror of a peer whose sessions are not known yet, as
after it closed for good, which empties them, until it tells them."
  (when (and (buffer-live-p buffer)
             (eq (spyglass-mirror-state buffer) 'closed)
             (not (equal (spyglass-mirror-closed-reason buffer) "closed here"))
             (eq (drover-remote--peer-state peer) 'open)
             (drover-remote--peer-epoch peer)
             (let ((record (drover-remote--peer-session peer key)))
               (or (null record) (drover-session-archived-p record))))
    (drover-remote--event peer 'mirror "closed the mirror of %s: its session is gone there" (buffer-name buffer))
    (drover-kill-buffer buffer)))

(defun drover-remote--close-archived-mirrors (peer keys)
  "Kill the mirrors of PEER's sessions KEYS whose owner archived them.
See `drover-remote--close-archived-mirror'."
  (when (> (hash-table-count (drover-remote--peer-mirrors peer)) 0)
    (dolist (key keys)
      (when-let* ((buffer (drover-remote--mirror-buffer peer key)))
        (drover-remote--close-archived-mirror peer key buffer)))))

(defun drover-remote--mirror-mode-line ()
  "Return what the mode line of a mirror of a peer's session tells of it.
For `spyglass-mirror-mode-line-function', after the mirror's mode name:
the session's status, harness, model, effort and context, as the peer
last told them."
  (when-let* ((session (drover-remote--shown-session)))
    (let ((status (drover-session-status session))
          (tokens (drover-session-context-tokens session))
          (limit (drover-session-context-limit session)))
      (drover-bound-line
       (string-join
        (delq nil
              (list (concat " " (opencode-session-status-glyph status) " "
                            (drover-face (opencode-session-status-label status)
                                         (opencode-session-status-face status)))
                    (concat (drover-harness-glyph (drover-session-harness session)) " "
                            (drover-harness-name (drover-session-harness session)))
                    (and (drover-session-model session)
                         (concat (drover-session-model session)
                                 (and (drover-session-effort session)
                                      (concat " " (drover-face (drover-session-effort session)
                                                               (if (drover-session-effort-default session)
                                                                   'opencode-setting-inherited
                                                                 'opencode-setting-chosen))))))
                    (and (natnump tokens) (natnump limit) (> limit 0)
                         (format "%d%%" (/ (* 100 tokens) limit)))))
        "  ")
       200))))

(defun drover-remote--open-conversation (conversation)
  "Show CONVERSATION, of another host, as `drover-links-parse' returns it.
For `drover-links-remote-function'."
  (let* ((host (plist-get conversation :host))
         (peer (or (drover-remote--find-peer host)
                   (user-error "No peer %s in `drover-remote-peers'" (drover-bound-line host))))
         (engine-key (cons (drover-remote--peer-name peer)
                           (cons (plist-get conversation :engine) (plist-get conversation :id))))
         (session (seq-find (lambda (session) (equal (drover-session-engine-key session) engine-key))
                            (hash-table-values (drover-remote--peer-records peer)))))
    (cond
     ((not (eq (drover-remote--peer-state peer) 'open))
      (user-error "%s is not connected: %s" (drover-remote--label peer) (drover-remote--state-line peer)))
     ((not session)
      (user-error "%s does not run that conversation now" (drover-remote--label peer)))
     (t (drover-open session)))))

;;;; OpenCode services of peers

;; A peer's OpenCode session opens here as a full opencode.el buffer,
;; talking to the peer's service through its drover: opencode.el's
;; requests to the service registered under the peer's name go to the
;; relay relay://NAME, which carries them on drover's channel to the
;; owner, which performs them against its own service, with its own
;; password, as the peer's access allows, and answers.  Its event
;; stream goes the same way, its bytes relayed as the owner's service
;; writes them.  So the password never leaves the owner, and the owner,
;; the truth of its sessions, decides what a peer may do to them.

(declare-function opencode-service-register "opencode-service" (name &rest arguments))
(declare-function opencode-service-unregister "opencode-events" (service))
(declare-function opencode-service-get "opencode-common" (name))
(declare-function opencode-svc-closed "opencode-common" (service))
(declare-function opencode-svc-name "opencode-common" (service))
(declare-function opencode-current-service "opencode-common" ())
(declare-function opencode-call-with-service "opencode-common" (service function &rest arguments))
(declare-function opencode-session-open-by-id "opencode-session" (id &rest arguments))
(declare-function opencode-events-reopen "opencode-events" ())
(declare-function opencode-service-ensure "opencode-service" (callback &optional errback))
(declare-function opencode-service-authorization "opencode-service" (connection))
(declare-function opencode-transport-register-relay "opencode-transport" (name function))
(declare-function opencode-transport-unregister-relay "opencode-transport" (name))
(declare-function opencode-transport-relay-answer "opencode-transport" (exchange status body &optional headers))
(declare-function opencode-transport-relay-chunk "opencode-transport" (exchange bytes))
(declare-function opencode-transport-relay-end "opencode-transport" (exchange))
(declare-function opencode-transport-relay-fail "opencode-transport" (exchange reason message &optional status body))
(declare-function opencode-transport-exchange-filter "opencode-transport" (exchange))
(declare-function opencode-transport-request "opencode-transport" (method url &rest arguments))
(declare-function opencode-transport-cancel "opencode-transport" (exchange))
(declare-function opencode-transport-failure-reason "opencode-transport" (failure))
(declare-function opencode-transport-failure-status "opencode-transport" (failure))
(declare-function opencode-transport-failure-body "opencode-transport" (failure))
(declare-function opencode-transport-failure-describe "opencode-transport" (failure))
(defvar opencode-session-status)
(defvar opencode-state-updated-functions)

(defcustom drover-remote-opencode-timeout 120
  "Seconds a request to a peer's OpenCode service waits for its owner's answer."
  :type 'number
  :group 'drover-remote)

(defconst drover-remote--opencode-headers '(:accept :content-type :x-opencode-directory)
  "The headers of an OpenCode request a peer relays, as keywords.
Never its credentials: the owner adds its own.")

(defconst drover-remote--oc-stream-regexp "\\`/api/event\\(?:\\?[][A-Za-z0-9._=&%-]*\\)?\\'"
  "Regexp of the paths a peer may stream: the event stream, whatever its query.
A query only chooses what the stream tells and how.")

(defvar drover-remote--oc-streams (make-hash-table :test #'equal)
  "Event streams of peers' OpenCode services relayed here, by identifier.
Each is (PEER-NAME CONNECTION EXCHANGE), links (`drover-link') to the
connection the stream was asked on and to opencode.el's exchange.")

(defvar drover-remote--oc-buffers (make-hash-table :test #'equal)
  "The OpenCode buffers of peers' sessions here, by (PEER-NAME . KEY).
KEY is the owner's.")

(defvar drover-remote--oc-relayed (make-hash-table :test #'eq :weakness 'key)
  "The event streams this host relays to peers, by connection.
Each a hash table of links (`drover-link') to the exchanges with this
host's service, by the identifier the peer gave.")

(defvar drover-remote--oc-serial 0
  "The number of the last event stream relayed here.")

(defun drover-remote--opencode-here-p ()
  "Return non-nil when this host's opencode.el reaches services through relays."
  (and (fboundp 'opencode-service-register) (fboundp 'opencode-transport-register-relay)
       (fboundp 'opencode-call-with-service)))

(defun drover-remote--serves-opencode-p ()
  "Return non-nil when this host relays its OpenCode service to its peers.
That is when opencode.el, loaded, reaches its service through sockets."
  (and (featurep 'opencode-service) (fboundp 'opencode-transport-request)
       (fboundp 'opencode-service-ensure)))

(defun drover-remote--pushes-p ()
  "Return non-nil when this host pushes to phones: endpoints set, crypto and curl."
  (and (featurep 'drover-remote-push)
       drover-remote-push-endpoints
       (drover-remote-push-available-p)))

(defun drover-remote--capabilities ()
  "Return the capabilities this host tells its peers, as a vector of strings.
\"viewer\" among them for an Emacs owning no sessions (see
`drover-remote-viewer')."
  (vconcat (seq-remove (lambda (capability)
                         (or (and (equal capability "mirror") (not (drover-remote--mirrors-p)))
                             (and (equal capability "opencode") (not (drover-remote--serves-opencode-p)))
                             (and (equal capability "push") (not (drover-remote--pushes-p)))))
                       drover-remote-capabilities)
           (and drover-remote-viewer (not (member "viewer" drover-remote-capabilities)) '("viewer"))))

;;;;; Here, viewing a peer's sessions

(defun drover-remote--oc-service (peer)
  "Return PEER's OpenCode service in opencode.el, registering it when needed.
It goes by PEER's name, its requests going through the relay of that
name, which carries them to PEER."
  (let* ((name (drover-remote--peer-name peer))
         (label (drover-remote--label peer))
         (service (opencode-service-get name)))
    (opencode-transport-register-relay name (drover-remote--oc-relay name))
    (if (and service (not (opencode-svc-closed service)))
        service
      (opencode-service-register
       name :label label
       :connect (lambda (callback errback)
                  (let ((peer (drover-remote--peer name)))
                    (if (and peer (eq (drover-remote--peer-state peer) 'open)
                             (drover-remote--offers-p peer "opencode"))
                        (funcall callback (list :url (concat "relay://" name) :id (concat "drover:" name)))
                      (funcall errback (format "%s is not connected" label)))))))))

(defun drover-remote--oc-relay (name)
  "Return the relay carrying OpenCode requests to the peer NAME."
  (lambda (exchange method path headers body)
    (drover-with-reporting "remote OpenCode"
      (drover-remote--oc-carry name exchange method path headers body))))

(defun drover-remote--oc-fail-later (exchange reason message)
  "Fail EXCHANGE for REASON with MESSAGE from a timer, after it is relayed."
  (run-at-time 0 nil (lambda ()
                       (drover-with-reporting "remote OpenCode"
                         (opencode-transport-relay-fail exchange reason message)))))

(defun drover-remote--oc-headers (headers)
  "Return the HEADERS of an OpenCode request a peer relays, as a plist."
  (let ((out nil))
    (pcase-dolist (`(,name . ,value) headers)
      (let ((key (intern (concat ":" (downcase name)))))
        (when (and (memq key drover-remote--opencode-headers) (stringp value) (< (length value) 4096))
          (setq out (plist-put out key value)))))
    out))

(defun drover-remote--oc-carry (name exchange method path headers body)
  "Carry EXCHANGE to the peer NAME's service: METHOD on PATH with HEADERS and BODY.
Return the function abandoning it, as relays do."
  (let* ((peer (drover-remote--peer name))
         (connection (and peer (drover-remote--peer-connection peer))))
    (cond
     ((not (and connection (eq (drover-remote--peer-state peer) 'open)))
      (drover-remote--oc-fail-later exchange 'refused (format "%s is not connected" name))
      nil)
     ((not (drover-remote--offers-p peer "opencode"))
      (drover-remote--oc-fail-later exchange 'refused
                                    (format "%s relays no OpenCode service" (drover-remote--label peer)))
      nil)
     ((opencode-transport-exchange-filter exchange)
      (drover-remote--oc-open-stream peer connection exchange path))
     (t
      (drover-remote--oc-send peer connection exchange method path headers body)))))

(defun drover-remote--oc-action (method path body)
  "Return what an OpenCode request does to a session that a history notes, or nil.
As (ACTION . ID): METHOD on PATH with BODY, a string or not, deletes
the session ID, archives or restores it, renames it, changes it
otherwise, or sends it a prompt or a command.  Reading, and any other
request, gives nil."
  (when (stringp path)
    (let ((session "\\`/api/session/\\([^/?]+\\)/?\\(?:\\?.*\\)?\\'"))
      (cond
       ((and (eq method 'delete) (string-match session path))
        (cons "delete" (match-string 1 path)))
       ((and (eq method 'patch) (string-match session path))
        (let* ((id (match-string 1 path))
               (data (and (stringp body)
                          (condition-case nil
                              (json-parse-string body :object-type 'alist :false-object :false)
                            (error nil))))
               (archived (and (consp data) (assq 'archived data))))
          (cons (cond ((and archived (eq (cdr archived) t)) "archive")
                      (archived "unarchive")
                      ((and (consp data) (assq 'title data)) "rename")
                      (t "change"))
                id)))
       ((and (eq method 'post)
             (string-match "\\`/api/session/\\([^/?]+\\)/\\(?:prompt\\|command\\)/?\\(?:\\?.*\\)?\\'" path))
        (cons "send" (match-string 1 path)))))))

(defun drover-remote--oc-note (peer lead noted request record &optional outcome)
  "Note in PEER's history what a request relayed to an OpenCode service does.
LEAD tells who asked, as \"asked OpenCode to\"; NOTED is of
`drover-remote--oc-action'; REQUEST is the identifier the asking host
gave the request, nil from an older drover; RECORD is the session here,
for its title, or nil.  With OUTCOME, a line, the entry tells how the
request failed instead.  A prompt sent the same session again is
counted on its entry."
  (let* ((name (drover-remote--session-name
                (cons 'opencode (cdr noted))
                (and record (drover-session-title record) (drover-session-display-title record))))
         (request (and (stringp request) (string-match-p drover-remote--id-regexp request) request))
         (tail (if request (format ", request %s" request) "")))
    (drover-remote--history-add
     peer 'opencode
     (if outcome
         (format "%s %s %s%s: %s" lead (car noted) name tail (drover-bound-line (format "%s" outcome) 100))
       (format "%s %s %s%s" lead (car noted) name tail))
     drover-remote-history-action-line
     (and (null outcome) (list lead (car noted) name)))))

(defun drover-remote--oc-send (peer connection exchange method path headers body)
  "Send PEER, on CONNECTION, EXCHANGE's request.
It is METHOD on PATH with HEADERS and BODY; its answer settles
EXCHANGE.  A request whose stream ends before its answer fails, retried
by opencode.el only when it asked for something: the owner may have
performed one that changes something."
  (let* ((label (drover-remote--label peer))
         (name (drover-remote--peer-name peer))
         (asks (memq method '(get head)))
         (text (and body (decode-coding-string body 'utf-8)))
         ;; What deletes, archives or prompts a session is noted, with a request's identifier.
         (noted (drover-remote--oc-action method path text))
         (request (and noted (drover-remote--action-id peer)))
         (record (and noted (drover-index-session (drover-remote-session-key name (cons 'opencode (cdr noted)))))))
    (drover-remote--stat peer :oc-requests)
    (when noted
      (drover-remote--oc-note peer "asked its OpenCode to" noted request record))
    (spyglass-channel-request
     connection drover-remote-channel
     (append (list :op "oc" :m (symbol-name method) :p path
                   :h (or (drover-remote--oc-headers headers) (make-hash-table))
                   :b (or text :false))
             (and request (list :rid request)))
     (lambda (reply error)
       (drover-with-reporting "remote OpenCode"
         (when-let* ((noted)
                     (peer (drover-remote--peer name))
                     (outcome (cond (error error)
                                    ((not (integerp (plist-get reply :st))) "it answered nothing")
                                    ((>= (plist-get reply :st) 300) (format "HTTP %d" (plist-get reply :st))))))
           (drover-remote--oc-note peer "its OpenCode did not" noted request record outcome))
         (cond
          ((null error)
           (let ((status (plist-get reply :st))
                 (text (plist-get reply :b)))
             (if (integerp status)
                 (opencode-transport-relay-answer exchange status (if (stringp text) text ""))
               (opencode-transport-relay-fail exchange 'protocol (format "%s answered nothing" label)))))
          ((string-match-p "ended" error)
           (opencode-transport-relay-fail exchange (if asks 'closed 'truncated)
                                          (format "the link to %s ended%s" label
                                                  (if asks "" "; it may have performed it"))))
          ((string-match-p "in time" error)
           (opencode-transport-relay-fail exchange 'timeout (format "%s did not answer in time" label)))
          (t (opencode-transport-relay-fail exchange 'refused (format "%s: %s" label error))))))
     drover-remote-opencode-timeout)
    nil))

(defun drover-remote--oc-open-stream (peer connection exchange path)
  "Ask PEER, on CONNECTION, for the event stream EXCHANGE opens at PATH.
Return the function closing it."
  (let* ((name (drover-remote--peer-name peer))
         (label (drover-remote--label peer))
         (id (format "%s-%d" (or (when-let* ((state (drover-remote--current)))
                                   (drover-remote--state-epoch state))
                                 "here")
                     (cl-incf drover-remote--oc-serial)))
         (link (drover-link connection)))
    (puthash id (list name link (drover-link exchange)) drover-remote--oc-streams)
    (drover-remote--stat peer :oc-streams)
    (spyglass-channel-request
     connection drover-remote-channel (list :op "ocs" :id id :p path)
     (lambda (reply error)
       (drover-with-reporting "remote OpenCode"
         (let ((status (plist-get reply :st)))
           (when (or error (not (eql status 200)))
             (when (gethash id drover-remote--oc-streams)
               (remhash id drover-remote--oc-streams)
               (if (integerp status)
                   (opencode-transport-relay-answer exchange status (or (plist-get reply :b) ""))
                 (opencode-transport-relay-fail exchange 'refused (format "%s: %s" label error))))))))
     drover-remote-request-timeout)
    (lambda ()
      (drover-with-reporting "remote OpenCode"
        (when (gethash id drover-remote--oc-streams)
          (remhash id drover-remote--oc-streams)
          (let ((connection (drover-linked link)))
            (when (spyglass-connection-live-p connection)
              (drover-remote--send connection (list :t "occ" :id id)))))))))

(defun drover-remote--on-oc-data (message)
  "Give the stream MESSAGE names the bytes its owner's service wrote."
  (when-let* ((id (plist-get message :id))
              (entry (and (stringp id) (gethash id drover-remote--oc-streams)))
              (text (plist-get message :d))
              ((stringp text)))
    (opencode-transport-relay-chunk (drover-linked (nth 2 entry)) (encode-coding-string text 'utf-8 t))))

(defun drover-remote--on-oc-end (message)
  "End the stream MESSAGE names, as its owner's service ended it or refused it."
  (when-let* ((id (plist-get message :id))
              (entry (and (stringp id) (gethash id drover-remote--oc-streams))))
    (remhash id drover-remote--oc-streams)
    (let ((why (plist-get message :err)))
      (if (stringp why)
          (opencode-transport-relay-fail (drover-linked (nth 2 entry)) 'closed (drover-bound-line why))
        (opencode-transport-relay-end (drover-linked (nth 2 entry)))))))

(defun drover-remote--oc-drop (connection)
  "End the streams of peers' OpenCode services asked on CONNECTION.
Its stream ended: opencode.el opens them anew, through the connection
kept."
  (let ((ended nil))
    (maphash (lambda (id entry)
               (when (eq (drover-linked (nth 1 entry)) connection)
                 (push (cons id entry) ended)))
             drover-remote--oc-streams)
    (pcase-dolist (`(,id ,_name ,_link ,exchange) ended)
      (remhash id drover-remote--oc-streams)
      (opencode-transport-relay-fail (drover-linked exchange) 'closed "the link to its host ended"))))

(defun drover-remote--oc-resume (peer)
  "Have PEER's OpenCode service, if registered here, follow PEER again at once.
PEER is connected anew: opencode.el would wait for its backoff.  A
service closed as PEER went for good, or as the remote layer stopped,
which reloading drover does, is registered again, so that the buffers
of its sessions still open follow them anew rather than refuse every
request."
  (when-let* (((drover-remote--opencode-here-p))
              (name (drover-remote--peer-name peer))
              (service (opencode-service-get name)))
    (run-at-time 0 nil (lambda ()
                         (drover-with-reporting "remote OpenCode"
                           (if (opencode-svc-closed service)
                               (drover-remote--oc-reopen name)
                             (opencode-call-with-service service #'opencode-events-reopen)))))))

(defun drover-remote--oc-reopen (name)
  "Register again the OpenCode service of the peer NAME, closed here.
Only while NAME is connected and relays its service; its buffers then
close again once their sessions are archived there."
  (when-let* ((peer (drover-remote--peer name))
              ((eq (drover-remote--peer-state peer) 'open))
              ((drover-remote--offers-p peer "opencode"))
              (service (opencode-service-get name))
              ((opencode-svc-closed service)))
    (drover-remote--oc-service peer)
    (when (seq-some (lambda (shown) (equal (car shown) name))
                    (hash-table-keys drover-remote--oc-buffers))
      (add-hook 'opencode-state-updated-functions #'drover-remote--oc-updated))
    (drover-remote--event peer 'opencode "followed its OpenCode service again")))

(defun drover-remote--oc-close (peer)
  "Close PEER's OpenCode service here, PEER gone for good.
Its buffers stay, saying so, until PEER connects again
\(see `drover-remote--oc-resume')."
  (when-let* (((drover-remote--opencode-here-p))
              (service (opencode-service-get (drover-remote--peer-name peer))))
    (opencode-service-unregister service)
    (opencode-transport-unregister-relay (drover-remote--peer-name peer))))

(defun drover-remote--oc-buffer (name key)
  "Return the live OpenCode buffer of the session KEY of the peer NAME, or nil."
  (let ((buffer (gethash (cons name key) drover-remote--oc-buffers)))
    (if (buffer-live-p buffer)
        buffer
      (remhash (cons name key) drover-remote--oc-buffers)
      nil)))

(defun drover-remote--why-no-opencode (peer)
  "Return why PEER's OpenCode sessions open as their host tells them, or nil."
  (let ((label (drover-remote--label peer)))
    (cond
     ((not (drover-remote--opencode-here-p))
      "This host's opencode.el talks to one service only: update it")
     ((not (eq (drover-remote--peer-state peer) 'open))
      (format "%s is not connected: its OpenCode session opens once it is" label))
     ((not (drover-remote--offers-p peer "opencode"))
      (format "%s relays no OpenCode service" label)))))

(defun drover-remote--oc-ensure (peer session then)
  "Call THEN with the OpenCode buffer of PEER's SESSION, opened if need be.
A buffer opened here shows in no window.
The buffer talks to PEER's service through PEER, which performs what it
asks as its access allows, and is SESSION's here (see
`drover-remote--oc-adopt').  THEN runs in the buffer, for that service,
at once when the buffer is open already, and then returns the buffer;
otherwise once the session's info arrives, a failure to open it told."
  (let* ((name (drover-remote--peer-name peer))
         (key (drover-session-id session))
         (existing (drover-remote--oc-buffer name key))
         (service (drover-remote--oc-service peer)))
    (if existing
        (progn
          ;; Its service closed here as the remote layer stopped: follow it again.
          (drover-remote--oc-reopen name)
          (opencode-call-with-service service (lambda ()
                                                (with-current-buffer existing
                                                  (funcall then existing))))
          existing)
      (let ((title (drover-bound-line (drover-session-display-title session) 60)))
        (opencode-call-with-service
         service #'opencode-session-open-by-id (cdr key)
         :no-display t
         :callback (lambda (_info)
                     (drover-with-reporting "remote OpenCode"
                       (let ((buffer (current-buffer)))
                         (drover-remote--oc-adopt name key buffer)
                         (funcall then buffer))))
         :else (lambda (error)
                 (drover-warn "%s's session %s did not open: %s" (drover-remote--label peer) title
                              (drover-bound-line (format "%s" (if (fboundp 'opencode-error-describe)
                                                                  (opencode-error-describe error)
                                                                error))))))
        nil))))

(defun drover-remote--open-opencode (peer session)
  "Open SESSION, an OpenCode session of PEER, in a full opencode.el buffer.
The buffer talks to PEER's service through PEER, which performs what
it asks as its access allows (see `drover-remote--oc-ensure').  Return
the buffer when one is open already; otherwise it shows once the
session's info arrives, in the window selected now."
  (let ((window (selected-window))
        (opening (not (drover-remote--oc-buffer (drover-remote--peer-name peer)
                                                (drover-session-id session)))))
    (when opening
      (drover-message "Opening %s's session %s..." (drover-remote--label peer)
                      (drover-bound-line (drover-session-display-title session) 60)))
    (drover-remote--oc-ensure
     peer session
     (lambda (buffer)
       (when opening
         (drover-message ""))
       (if (window-live-p window)
           (with-selected-window window (pop-to-buffer-same-window buffer))
         (pop-to-buffer-same-window buffer))))))

(declare-function opencode-error-describe "opencode-http" (error))

(defun drover-remote--oc-adopt (name key buffer)
  "Make BUFFER, opencode.el's, the buffer of the session KEY of the peer NAME.
drover's keys act there on that session through NAME, as in its mirrors."
  (with-current-buffer buffer
    (setq-local drover-remote--shown (cons name key))
    (setq-local drover-session-at-point-function #'drover-remote--shown-session)
    (add-hook 'kill-buffer-hook #'drover-remote--oc-killed nil t))
  (puthash (cons name key) buffer drover-remote--oc-buffers)
  (add-hook 'opencode-state-updated-functions #'drover-remote--oc-updated)
  (when-let* ((peer (drover-remote--peer name)))
    (drover-remote--event peer 'opencode "opened the OpenCode session %s"
                          (drover-bound-line (format "%s" (cdr key)) 40))
    (drover-backend-changed (drover-remote--peer-backend peer) key)))

(defun drover-remote--oc-killed ()
  "Forget the OpenCode buffer being killed, of a peer's session.
For `kill-buffer-hook'."
  (drover-with-reporting "remote OpenCode"
    (when-let* ((shown drover-remote--shown))
      (when (eq (gethash shown drover-remote--oc-buffers) (current-buffer))
        (remhash shown drover-remote--oc-buffers)
        (when-let* ((peer (drover-remote--peer (car shown))))
          (drover-backend-changed (drover-remote--peer-backend peer) (cdr shown)))))))

(declare-function opencode-session-archived-p "opencode-session" (&optional id))

(defun drover-remote--oc-archived (peer keys)
  "Close the OpenCode buffers of PEER's sessions KEYS its owner archived.
See `drover-remote--oc-close-archived'."
  (let ((name (drover-remote--peer-name peer)))
    (dolist (key keys)
      (when-let* ((buffer (drover-remote--oc-buffer name key)))
        (drover-remote--oc-close-archived peer key buffer)))))

(defun drover-remote--oc-close-archived (peer key buffer)
  "Close BUFFER, of PEER's OpenCode session KEY, once its owner archived it.
The owner's record says archived, or is gone, its owner's drover listing
archived sessions apart, while the service says archived too.  As
archiving an OpenCode session closes its buffer here: at once, a turn
running or not, its session living in the service, and input typed at
its prompt and not sent going to the kill ring, the user told."
  (let ((record (drover-remote--peer-session peer key)))
    (when (and (buffer-live-p buffer)
               (if record
                   (drover-session-archived-p record)
                 (with-current-buffer buffer (opencode-session-archived-p))))
      (let* ((process (get-buffer-process buffer))
             (unsent (and process (with-current-buffer buffer
                                    (buffer-substring-no-properties (process-mark process) (point-max)))))
             (title (buffer-name buffer)))
        (drover-remote--event peer 'opencode "closed the OpenCode session %s: archived there"
                              (drover-bound-line (format "%s" (cdr key)) 40))
        (when (drover-keep-unsent (list unsent))
          (drover-message "%s" (drover--archive-note 'kept title)))
        (drover-kill-buffer buffer)))))

(defun drover-remote--oc-updated (id)
  "Close the buffer of the peer's OpenCode session ID once archived there.
For `opencode-state-updated-functions', which runs for that peer's
service: the service may tell after the owner's record does."
  (drover-with-reporting "remote OpenCode"
    (when-let* (((and id (fboundp 'opencode-service-remote-p) (opencode-service-remote-p)))
                (name (opencode-svc-name (opencode-current-service)))
                (peer (drover-remote--peer name)))
      (let ((found nil))
        (maphash (lambda (shown buffer)
                   (when (and (equal (car shown) name) (equal (cdr-safe (cdr shown)) id))
                     (push (cons (cdr shown) buffer) found)))
                 drover-remote--oc-buffers)
        (pcase-dolist (`(,key . ,buffer) found)
          (drover-remote--oc-close-archived peer key buffer))))))

;;;;; There, relaying this host's service

(defun drover-remote--oc-refusal (access method path)
  "Return why a peer of ACCESS may not send METHOD on PATH, a line, or nil.
`read' reads; `act' does everything but deleting a session or a
project; `full' everything.  Paths are the service's API's."
  (cond
   ((not (and (stringp path) (< (length path) 8192)
              (string-match-p "\\`/api/[^[:space:]]*\\'" path)))
    "not a path of the OpenCode API")
   ((not (memq method '(get head post put patch delete)))
    "not a method of the OpenCode API")
   ((memq method '(get head)) nil)
   ((eq access 'read) "this host grants it read access")
   ((and (eq access 'act) (eq method 'delete)
         (string-match-p "\\`/api/\\(?:session\\|project\\)/[^/?]+/?\\(?:\\?.*\\)?\\'" path))
    "this host grants it act access, which deletes nothing")
   ((memq access '(act full)) nil)
   (t "not allowed")))

(defun drover-remote--oc-refuse (reply why)
  "Answer through REPLY that the request is refused, WHY: a 403, as services do."
  (funcall reply (list :st 403 :b (drover-json-text (list :message why :_tag "Forbidden")))))

(defun drover-remote--oc-service-then (reply function)
  "Call FUNCTION with this host's OpenCode connection, else answer REPLY a 503.
The local service, whatever the buffers here."
  (opencode-call-with-service
   nil #'opencode-service-ensure
   (lambda (connection)
     (drover-with-reporting "remote OpenCode"
       (funcall function connection)))
   (lambda (why)
     (drover-with-reporting "remote OpenCode"
       (funcall reply (list :st 503 :b (drover-json-text (list :message (drover-bound-line why)))))))))

(defun drover-remote--oc-request-headers (connection message)
  "Return the headers of the request MESSAGE asks this host's service.
CONNECTION is that service's: its credentials, and those of MESSAGE's
headers a peer may send."
  (let ((headers (list (cons "Authorization" (opencode-service-authorization connection))))
        (asked (plist-get message :h)))
    (dolist (key drover-remote--opencode-headers)
      (let ((value (and (consp asked) (plist-get asked key))))
        (when (and (stringp value) (< (length value) 4096) (not (string-match-p "[\r\n]" value)))
          (push (cons (substring (symbol-name key) 1) value) headers))))
    headers))

(defun drover-remote--on-oc (peer message reply)
  "Perform the OpenCode request MESSAGE of PEER against this host's service.
REPLY answers with its status and body; a refusal of PEER's access is
a 403."
  (let* ((method (and (stringp (plist-get message :m))
                      (car (member (intern-soft (plist-get message :m)) '(get head post put patch delete)))))
         (path (plist-get message :p))
         (body (plist-get message :b))
         (why (drover-remote--oc-refusal (drover-remote--access peer) method path)))
    (drover-remote--stat peer :oc-served)
    (cond
     ((not (drover-remote--serves-opencode-p))
      (funcall reply nil "this host relays no OpenCode service"))
     (why
      (drover-remote--event peer 'refused "OpenCode %s %s: %s" (or method "?")
                            (drover-bound-line (format "%s" path) 80) why)
      (drover-remote--oc-refuse reply why))
     ((and body (not (stringp body)) (not (eq body :false)))
      (funcall reply nil "malformed body"))
     (t
      (let* ((noted (drover-remote--oc-action method path body))
             (request (plist-get message :rid))
             ;; Named now: a session deleted has no title once its service answered.
             (record (and noted (drover-index-session (cons 'opencode (cdr noted)))))
             (name (drover-remote--peer-name peer)))
        (when noted
          (drover-remote--oc-note peer "asked OpenCode to" noted request record))
        (drover-remote--oc-service-then
         reply
         (lambda (connection)
           (opencode-transport-request
            method (concat (plist-get connection :url) path)
            :headers (drover-remote--oc-request-headers connection message)
            :body (and (stringp body) (encode-coding-string body 'utf-8))
            :timeout drover-remote-opencode-timeout
            :then (lambda (text)
                    (drover-with-reporting "remote OpenCode"
                      (funcall reply (list :st 200 :b (if (stringp text) text "")))))
            :else (lambda (failure)
                    (drover-with-reporting "remote OpenCode"
                      (when-let* ((noted)
                                  (peer (drover-remote--peer name)))
                        (drover-remote--oc-note peer "OpenCode did not" noted request record
                                                (opencode-transport-failure-describe failure)))
                      (if (eq (opencode-transport-failure-reason failure) 'http)
                          (funcall reply (list :st (opencode-transport-failure-status failure)
                                               :b (or (opencode-transport-failure-body failure) "")))
                        (funcall reply nil (drover-bound-line
                                            (opencode-transport-failure-describe failure))))))))))))))

(defconst drover-remote--oc-piece 65536
  "Bytes of an event stream at most in one message to a peer.
A large event, a long tool output, goes in pieces, so that neither end
parses one message of megabytes at once.")

(defun drover-remote--oc-cut (bytes)
  "Return how many of BYTES, UTF-8, to send now, whole characters, or 0.
All that ends with a line when it is short; otherwise a piece of
`drover-remote--oc-piece' bytes at most, never cutting a character."
  (let ((length (length bytes)))
    (if (<= length drover-remote--oc-piece)
        (let ((end (cl-position ?\n bytes :from-end t)))
          (if end (1+ end) 0))
      (let ((cut drover-remote--oc-piece))
        ;; Back over the continuation bytes of a character, 10xxxxxx.
        (while (and (> cut 0) (= (logand (aref bytes cut) #xC0) #x80))
          (setq cut (1- cut)))
        cut))))

(defun drover-remote--oc-flush (connection id pending)
  "Send CONNECTION's peer the bytes of the stream ID that PENDING holds, a cons.
In pieces of whole characters: a piece ends with a line, or is a piece
of a long one."
  (let ((cut nil))
    (while (and (car pending) (> (setq cut (drover-remote--oc-cut (car pending))) 0))
      (let ((bytes (car pending)))
        (setcar pending (substring bytes cut))
        (drover-remote--send connection (list :t "ocd" :id id
                                              :d (decode-coding-string (substring bytes 0 cut) 'utf-8)))))))

(defun drover-remote--on-oc-stream (peer connection message reply)
  "Relay to PEER, on CONNECTION, the event stream of this host's service.
MESSAGE asks for it; REPLY answers at once, the stream's bytes follow,
then its end."
  (let ((id (plist-get message :id))
        (path (plist-get message :p)))
    (cond
     ((not (drover-remote--serves-opencode-p))
      (funcall reply nil "this host relays no OpenCode service"))
     ((not (and (stringp id) (string-match-p drover-remote--id-regexp id)))
      (funcall reply nil "malformed stream"))
     ((not (and (stringp path) (string-match-p drover-remote--oc-stream-regexp path)))
      (drover-remote--oc-refuse reply "only the event stream streams"))
     (t
      (drover-remote--stat peer :oc-streams-served)
      (drover-remote--oc-service-then
       reply
       (lambda (service)
         (let* ((link (drover-link connection))
                (pending (list nil))
                (table (or (gethash connection drover-remote--oc-relayed)
                           (puthash connection (make-hash-table :test #'equal) drover-remote--oc-relayed))))
           (cl-flet ((ended (why)
                       (drover-with-reporting "remote OpenCode"
                         (let ((connection (drover-linked link)))
                           (when-let* ((table (gethash connection drover-remote--oc-relayed)))
                             (remhash id table))
                           (when (spyglass-connection-live-p connection)
                             (drover-remote--oc-flush connection id pending)
                             (drover-remote--send connection (append (list :t "oce" :id id)
                                                                     (and why (list :err why)))))))))
             (puthash id
                      (drover-link
                       (opencode-transport-request
                       'get (concat (plist-get service :url) path)
                       :headers (list (cons "Authorization" (opencode-service-authorization service))
                                      (cons "Accept" "text/event-stream"))
                       :filter (lambda (_exchange bytes)
                                 (drover-with-reporting "remote OpenCode"
                                   (let ((connection (drover-linked link)))
                                     (setcar pending (concat (car pending) bytes))
                                     (when (spyglass-connection-live-p connection)
                                       (drover-remote--oc-flush connection id pending)))))
                       :then (lambda (_) (ended nil))
                       :else (lambda (failure)
                               (ended (drover-bound-line (opencode-transport-failure-describe failure))))))
                      table)
             (funcall reply (list :st 200))))))))))

(defun drover-remote--on-oc-cancel (connection message)
  "Close the stream of this host's service MESSAGE names, CONNECTION's peer gone."
  (when-let* ((table (gethash connection drover-remote--oc-relayed))
              (id (plist-get message :id))
              (exchange (and (stringp id) (gethash id table))))
    (remhash id table)
    (opencode-transport-cancel (drover-linked exchange))))

(defun drover-remote--oc-unrelay (connection)
  "Close the streams of this host's service relayed on CONNECTION, which ended."
  (when-let* ((table (gethash connection drover-remote--oc-relayed)))
    (remhash connection drover-remote--oc-relayed)
    (maphash (lambda (_id exchange) (opencode-transport-cancel (drover-linked exchange))) table)))

;;;;; Clones of OpenCode sessions, through this host's service

(defconst drover-remote-oc-clone-timeout 300
  "Seconds this host's service may take to export or import a session to clone.")

(defun drover-remote--oc-failure-message (failure)
  "Return the message the service's body of FAILURE tells, a line, or nil."
  (when-let* ((body (opencode-transport-failure-body failure))
              ((stringp body))
              (data (ignore-errors (json-parse-string body :object-type 'plist :null-object nil
                                                      :false-object nil)))
              ((plistp data)))
    (drover-bound-line (format "%s" (or (plist-get data :message) (plist-get data :_tag) "")))))

(defun drover-remote--oc-clone-request (method path body then else)
  "Ask this host's service METHOD of PATH with BODY, JSON bytes or nil.
THEN gets the answer's body, as bytes; ELSE the failure's status, nil
when the service did not answer, and a line."
  (if (not (drover-remote--serves-opencode-p))
      (funcall else nil "this host's opencode.el reaches no service through sockets: update it")
    (opencode-call-with-service
     nil #'opencode-service-ensure
     (lambda (connection)
       (drover-with-reporting "OpenCode clone"
         (opencode-transport-request
          method (concat (plist-get connection :url) path)
          :headers (append (list (cons "Authorization" (opencode-service-authorization connection)))
                           (and body (list (cons "Content-Type" "application/json"))))
          :body body
          :timeout drover-remote-oc-clone-timeout
          :as (lambda ()
                (let ((text (buffer-substring-no-properties (point) (point-max))))
                  (if (multibyte-string-p text) (encode-coding-string text 'utf-8) text)))
          :then (lambda (bytes)
                  (drover-with-reporting "OpenCode clone"
                    (funcall then bytes)))
          :else (lambda (failure)
                  (drover-with-reporting "OpenCode clone"
                    (funcall else
                             (and (eq (opencode-transport-failure-reason failure) 'http)
                                  (opencode-transport-failure-status failure))
                             (or (drover-remote--oc-failure-message failure)
                                 (drover-bound-line (opencode-transport-failure-describe failure)))))))))
     (lambda (why)
       (drover-with-reporting "OpenCode clone"
         (funcall else nil (drover-bound-line (format "%s" why))))))))

(defun drover-remote--oc-export (id callback)
  "Call CALLBACK with what another host needs to clone OpenCode session ID.
This host's service's export of it, through the route of the fork: the
session and its settled messages, their attachments inline; not the
sessions of its subagents, nor the snapshots of the files its turns
changed.  For the engine's :export (see `drover-remote--clone-engine')."
  (drover-remote--oc-clone-request
   'get (format "/api/experimental/session/%s/export" (url-hexify-string id)) nil
   (lambda (bytes)
     (funcall callback (list :parts (list (list "export.json" :bytes bytes)))))
   (lambda (status message)
     (funcall callback
              (list :failure (if (eql status 404)
                                 (format "%s (a service of the fork exports sessions)" message)
                               message))))))

(defun drover-remote--oc-import-body (bytes directory)
  "Return the request importing the export BYTES as a session run in DIRECTORY.
The export's info and messages, as they are, and the location; parsed
and serialized again only when the export is not shaped as the fork
writes it, its info first."
  (let ((location (json-serialize `((directory . ,directory)))))
    (if (and (string-prefix-p "{\"data\":{\"info\":" bytes)
             (string-match "}}[ \t\r\n]*\\'" bytes))
        (concat "{" (substring bytes (length "{\"data\":{") (match-beginning 0))
                ",\"location\":" location "}")
      (let ((data (alist-get 'data (json-parse-string (decode-coding-string bytes 'utf-8)
                                                      :object-type 'alist
                                                      :null-object :null :false-object :false))))
        (json-serialize `((info . ,(alist-get 'info data))
                          (messages . ,(or (alist-get 'messages data) []))
                          (location (directory . ,directory))))))))

(defun drover-remote--oc-clone-directory (directory)
  "Return DIRECTORY as a service takes a location: absolute, its drive upcased."
  (let ((name (directory-file-name (expand-file-name directory))))
    (if (string-match "\\`\\([a-z]\\):" name)
        (concat (upcase (match-string 1 name)) (substring name 1))
      name)))

(defun drover-remote--oc-import (id parts _data directory then else)
  "Make OpenCode session ID, of PARTS received, a session of this host's service.
The service imports the export, run in DIRECTORY, under its identifier:
a session of that identifier here already is not replaced.  THEN gets
ID, ELSE why it could not.  For the engine's :import (see
`drover-remote--clone-engine')."
  (let ((file (cdr (assoc "export.json" parts))))
    (if (not (and file (= (length parts) 1)))
        (funcall else "no export of an OpenCode session")
      (pcase-let ((`(,body . ,error)
                   (condition-case err
                       (cons (drover-remote--oc-import-body
                              (with-temp-buffer
                                (set-buffer-multibyte nil)
                                (insert-file-contents-literally file)
                                (buffer-string))
                              (drover-remote--oc-clone-directory directory))
                             nil)
                     (error (cons nil (drover-error-message err))))))
        (if error
            (funcall else error)
          (drover-remote--oc-clone-request
           'post "/api/experimental/session/import" body
           (lambda (_bytes) (funcall then id))
           (lambda (status message)
             (funcall else (pcase status
                             (409 "this host's OpenCode service has this session already")
                             (404 (format "%s (a service of the fork imports sessions)" message))
                             (_ message))))))))))

;;;; The mode

(defun drover-remote--start (&optional restart)
  "Make the state of the remote layer and connect to the peers.
RESTART non-nil tells that the layer ran before in this Emacs: phones
are then told what changed while it was stopped (see
`drover-remote-push-start')."
  (let ((state (drover-remote--state-make :epoch (substring (spyglass-wire-random-token) 0 16))))
    (setq drover-remote--state state)
    (spyglass-register-channel drover-remote-channel #'drover-remote--handle
                               :request #'drover-remote--request-handler
                               :attach #'drover-remote--attach
                               :detach #'drover-remote--detach)
    (unless (spyglass-server)
      (spyglass-server-start)
      (setf (drover-remote--state-started-server state) t))
    ;; Terminals a remote layer before this one shared, restarting or
    ;; made anew as drover reloads, stay shared: their mirrors resume.
    (drover-remote--adopt-shares state)
    (add-hook 'drover-changed-hook #'drover-remote--owner-changed)
    (add-hook 'drover-task-changed-hook #'drover-remote--tasks-changed)
    (require 'drover-remote-push)
    (drover-remote-push-start restart)
    (add-hook 'spyglass-error-functions #'drover-remote--spyglass-error)
    (add-hook 'spyglass-share-state-functions #'drover-remote--share-event)
    (add-hook 'drover-unsent-functions #'drover-remote--unsent)
    (setq drover-handed-off-relay-function #'drover-remote--relay-handed-off)
    (add-hook 'spyglass-mirror-state-functions #'drover-remote--mirror-state)
    (setf (drover-remote--state-network state) (cons (float-time) (drover-remote--network)))
    ;; One, whatever remote layer made it before.
    (cancel-function-timers #'drover-remote--look-out)
    (run-at-time drover-remote-lookout-interval drover-remote-lookout-interval #'drover-remote--look-out)
    ;; Files peers' prompts carried, past their days, even when none comes anymore.
    (run-with-idle-timer 60 nil (lambda ()
                                  (drover-with-reporting "remote attachments"
                                    (drover-remote--sweep-attachments))))
    (add-hook 'kill-emacs-hook #'drover-remote--kill-emacs)
    (setq drover-hosts-function #'drover-remote--host-names
          drover-host-label-function #'drover-remote--host-label
          drover-host-state-function #'drover-remote--host-state
          drover-links-remote-function #'drover-remote--open-conversation
          drover-clone-function #'drover-remote--clone
          drover-prompt-remote-functions drover-remote--prompt-functions
          drover-new-session-elsewhere-function #'drover-remote-new-session)
    (drover-remote-reconfigure)
    ;; Connections made before, by a remote layer of this Emacs gone
    ;; since: their peers are told it restarted, as they still serve it
    ;; and follow its subscription to them.  Those it dialed close, as
    ;; stopping closes them, this layer dialing its own; the others are
    ;; greeted again.
    (let ((dialed (mapcar #'drover-remote--peer-dialed (drover-remote--peers))))
      (dolist (connection (spyglass-connections))
        (unless (memq connection dialed)
          (let ((live (spyglass-connection-live-p connection))
                (ours (plist-get (spyglass-connection-plist connection) :drover-dialed)))
            (when live
              (drover-remote--bye connection "restart" (format "%s restarted its remote layer" drover-host)))
            (cond (ours (spyglass-disconnect connection))
                  (live (drover-remote--hello connection t)))))))
    state))

(defun drover-remote--kill-emacs ()
  "Tell the peers this Emacs quits, so that they keep its sessions, dimmed.
For `kill-emacs-hook'.  A state another version of drover made is read
by the names of its slots (see `drover-remote--carry')."
  (drover-with-reporting "remote quit"
    (when-let* ((state (drover-remote--carry drover-remote--state)))
      (dolist (peer (hash-table-values (drover-remote--state-peers state)))
        (dolist (candidate (drover-remote--peer-candidates peer))
          (when (spyglass-connection-live-p (car candidate))
            (drover-remote--bye (car candidate) "quit" (format "%s's Emacs quits" drover-host))))))))

(defun drover-remote--stop (&optional kind)
  "Tell the peers this host stops, close what this host dialed, forget them.
KIND is the farewell, \"off\" by default, or \"restart\" when the mode
starts again at once: its peers keep this host's sessions meanwhile.  A
state another version of drover made, as drover's files loaded anew
while the mode ran leave it, is carried over first (see
`drover-remote--carry'), and stopped alike."
  (when-let* ((state (drover-remote--carry drover-remote--state)))
    ;; What the stop reads through `drover-remote--current' is the state carried.
    (setq drover-remote--state state)
    (dolist (peer (drover-remote--peers))
      (drover-remote--remove-peer state peer (format "%s %s" drover-host
                                                     (if (equal kind "restart") "restarted" "stopped"))
                                  (or kind "off")))
    (dolist (timer (list (drover-remote--state-runner state) (drover-remote--state-watch state)
                         (drover-remote--state-task-timer state)))
      (when (timerp timer)
        (cancel-timer timer)))
    ;; Restarting, the terminals stay shared for the layer to come.
    (if (equal kind "restart")
        (maphash (lambda (_id entry)
                   (when (plist-get entry :timer) (cancel-timer (plist-get entry :timer))))
                 (drover-remote--state-shares state))
      (drover-remote--unshare-all state))
    (maphash (lambda (connection _sub) (drover-remote--unsubscribe state connection))
             (copy-hash-table (drover-remote--state-subs state)))
    (when (drover-remote--state-started-server state)
      (spyglass-server-stop)))
  (dolist (connection (hash-table-keys drover-remote--oc-relayed))
    (drover-remote--oc-unrelay connection))
  (dolist (connection (hash-table-keys drover-remote--searching))
    (drover-remote--search-unserve connection))
  (dolist (id (hash-table-keys drover-remote--searches))
    (drover-remote--search-end id (list :failure "the remote layer stopped")))
  (dolist (xid (hash-table-keys drover-remote--clones))
    (drover-remote--clone-fail xid "the remote layer stopped"))
  (mapc #'drover-remote--export-drop (hash-table-keys drover-remote--exports))
  (dolist (connection (hash-table-keys drover-remote--cv-streams))
    (drover-remote--cv-drop connection))
  (dolist (connection (hash-table-keys drover-remote--readings))
    (drover-remote--readings-drop connection))
  (when (featurep 'drover-remote-schedule)
    (drover-remote-schedule-stop))
  (remove-hook 'opencode-state-updated-functions #'drover-remote--oc-updated)
  (when (fboundp 'spyglass-unregister-channel)
    (spyglass-unregister-channel drover-remote-channel))
  (remove-hook 'drover-changed-hook #'drover-remote--owner-changed)
  (remove-hook 'drover-task-changed-hook #'drover-remote--tasks-changed)
  (when (featurep 'drover-remote-push)
    (drover-remote-push-stop))
  (remove-hook 'spyglass-error-functions #'drover-remote--spyglass-error)
  (cancel-function-timers #'drover-remote--look-out)
  (remove-hook 'spyglass-share-state-functions #'drover-remote--share-event)
  (remove-hook 'drover-unsent-functions #'drover-remote--unsent)
  (when (eq drover-handed-off-relay-function #'drover-remote--relay-handed-off)
    (setq drover-handed-off-relay-function nil))
  (remove-hook 'spyglass-mirror-state-functions #'drover-remote--mirror-state)
  (remove-hook 'kill-emacs-hook #'drover-remote--kill-emacs)
  (setq drover-hosts-function nil
        drover-host-label-function nil
        drover-host-state-function nil
        drover-links-remote-function nil
        drover-clone-function nil
        drover-prompt-remote-functions nil
        drover-new-session-elsewhere-function nil
        drover-remote--state nil))

;;;###autoload
(define-minor-mode drover-remote-mode
  "Exchange sessions with the hosts of `drover-remote-peers'.
Each host tells the others the sessions its own backends follow, over
spyglass connections; lists here show those of the peers too, under a
backend per peer, their host in a column of its own, dimmed while that
host is not connected.  Recaps and previews come through the peers,
drover's actions on their sessions are performed by them as their
access allows, and opening a session mirrors its terminal, or shows
what its host tells of it.  Turned on while on, as reloading drover
does, it restarts in place: its peers are told so, and keep this host's
sessions meanwhile.  Needs spyglass, with its channels, one
dropping a stream whose write failed, as those offering
`spyglass-reconnect' do; mirrors need one sharing with some peers only."
  :global t
  :group 'drover-remote
  (if drover-remote-mode
      (condition-case err
          (progn
            (unless (require 'spyglass nil t)
              (user-error "`drover-remote-mode' needs spyglass, which is not installed"))
            (unless (featurep 'spyglass-channel)
              (user-error "`drover-remote-mode' needs a spyglass with channels"))
            ;; Drover counts on spyglass to drop a stream a write failed on.
            (unless (fboundp 'spyglass-reconnect)
              (user-error "`drover-remote-mode' needs a newer spyglass, one dropping a stream whose write failed"))
            (drover-remote--restart))
        (error (setq drover-remote-mode nil)
               (signal (car err) (cdr err))))
    (drover-remote--stop)))

;; Package reloaders read it: turned on while on, as after drover's
;; files load anew, the mode restarts in place, and its peers keep this
;; host's sessions; turned off, they would drop them.
(put 'drover-remote-mode 'restart-on-reload t)

(defun drover-remote--restart ()
  "Start the remote layer, in place when it runs: its peers keep this host's.
Running, it is stopped as a restart, its peers told so (see
`drover-remote--stop'), which a state another version of drover made
is too, and started anew, greeting them again."
  (let ((restart (and drover-remote--state t)))
    (when restart (drover-remote--stop "restart"))
    (drover-start)
    (drover-remote--start restart)))

;; Loaded anew, as reloading drover does, the peers' backends take
;; this file's properties; a state another version of drover made has
;; the layer restart instead (see `drover-remote--current').
(when (bound-and-true-p drover-remote-mode)
  (drover-with-reporting "remote reload"
    (mapc #'drover-remote--register (drover-remote--peers))))

(defun drover-remote-unload-function ()
  "Stop the remote layer before its file is unloaded."
  (when drover-remote-mode (drover-remote-mode -1))
  nil)

(provide 'drover-remote)
;;; drover-remote.el ends here
