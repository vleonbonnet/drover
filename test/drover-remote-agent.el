;;; drover-remote-agent.el --- Another Emacs for the tests of drover's remote layer  -*- lexical-binding: t; -*-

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

;; A batch Emacs the tests and the bench of the remote layer start, on
;; this host or on another through SSH: drover's core and remote layer,
;; spyglass, and a fake backend, `fake', of sessions made on command.
;; It runs `drover-remote-mode' as the host DROVER_AGENT_HOST, its
;; spyglass server registered in DROVER_AGENT_DIR/server.json, its state
;; there too, and takes commands as requests on the channel
;; "drover-test" of any connection: make, change and remove sessions,
;; break streams, stop answering a while, dial back, tell what it holds,
;; restart its remote layer, load drover's files anew as an update does.  It quits as told so, or once a file
;; DROVER_AGENT_DIR/quit appears, which it deletes, for a test whose
;; link to it is gone: on any system, it then exits as Emacs does, its
;; temporary files deleted.
;; Its backend performs actions, noting each, its confirmations held on
;; command.  With DROVER_AGENT_STRICT set, it refuses hosts it does not
;; know; DROVER_AGENT_ACCESS is the access it grants the others, `read' by
;; default; DROVER_AGENT_DIAL, a registration file, has it dial the host
;; registered there as it starts; DROVER_AGENT_CAPS has it greet as a
;; drover telling those capabilities, comma-separated: an older one, or
;; a viewer telling "viewer" among them, as a phone tells some, which it
;; is then as a viewer is, `drover-remote-viewer' set, asking its peers
;; for the others alone.  Its
;; fake sessions may run terminals on command, a process in a pty
;; (`cat'), or through pipes where there is
;; no pty, or a comint buffer, which its backend shares as front ends'
;; terminals and shells are; opening a session without one starts one,
;; as a front end resuming a conversation would, displayed as front ends
;; display them.  DROVER_AGENT_UNSHARE is `drover-remote-unshare-delay',
;; DROVER_AGENT_PERMISSIONS `drover-permissions-directory', and
;; DROVER_AGENT_OPENCODE_DB `drover-opencode-database', by default a
;; file of its directory that does not exist, never the user's.
;; DROVER_AGENT_HEARTBEAT, INTERVAL,TIMEOUT, is `drover-remote-heartbeat'.
;; With DROVER_AGENT_EVENTS set, it waits for its timers and processes
;; as Emacs's command loop does, through `read-event', which runs the
;; timers due again and again before it reads its processes; otherwise
;; through `accept-process-output', which runs them once a wait.  On
;; command, a function of its own takes longer each time it is called,
;; as reading a large file would, the calls counted.
;; On command it keeps lists of items for its sessions, as their agents
;; give them, and writes Org files of its own for their headings and
;; places, its ID locations and agenda its own; its sessions run the
;; agents a command says, some of which it lists as its bots; its cheap
;; model answers what a command says, and it tells the notices pending
;; for a session, which Claude Code's hooks take on command.  With
;; DROVER_AGENT_ORG set,
;; it loads Org and its modules before it listens: done by its first
;; command, that took Emacs 11 s with every processor busy, past the
;; heartbeat's timeout, and its peer dropped it.  With
;; DROVER_AGENT_HEADINGS set, it loads drover's tasks too, for the
;; headings of its Org files other hosts write; with DROVER_AGENT_BARE,
;; it registers no backend and owns no sessions, telling so
;; (`drover-remote-viewer'), as the Emacs of a phone holding Org files.
;; Its fake sessions fork in no window, the fork a session of their own,
;; compact, take a width, and hold prompts unsent, which "pending" sets
;; and its backend takes back.
;; With DROVER_AGENT_OPENCODE set, it runs a fake OpenCode service
;; (test/drover-fake-opencode.el), which opencode.el finds as its
;; service, and a backend `opencode' of its sessions, which drover's
;; remote layer relays to peers, whose search of what was said is a
;; stand-in of the backend's, as it answers through `opencode-search'.
;; With DROVER_AGENT_CLAUDE set, it lists the conversations Claude Code
;; recorded in the home it names, its directory's for "here", or the
;; user's for 1, read only; DROVER_AGENT_CODEX likewise for Codex.
;; Its backends start sessions for peers (:create): the fake one a
;; session of the engine `fake' with a terminal, displayed as front ends
;; display theirs, failing in a directory named \"fail\" and starting a
;; second late in one named \"slow\"; the OpenCode one a session of its
;; fake service; each engine with its agents, models and defaults.
;; It says READY on
;; standard error once it listens, kills itself past 2 GB of resident
;; memory, and after ten minutes without a command.  It loads neither
;; drover's lists nor its test helpers, so that its files are few to copy.

;;; Code:

(require 'cl-lib)
(require 'drover-core)
(require 'drover-remote)
(require 'spyglass)
(require 'comint)

(defvar drover-task-repositories)
(defvar drover-task-worktree-root)
(defvar drover-task-harness)
(defvar drover-fake-opencode--sessions)
(defvar drover-fake-opencode--order)
(defvar drover-fake-opencode--streams)
(defvar drover-fake-opencode--password)
(defvar drover-fake-opencode-directory)
(defvar opencode-service-registration-file)
(defvar opencode-command)
(defvar drover-claude-code-home)
(defvar drover-claude-code-history-days)
(defvar drover-claude-code-agents-interval)
(defvar drover-codex-home)
(defvar drover-codex-history-days)
(defvar drover-prompts-engines)
(defvar drover-opencode-database)
(defvar drover-summary-delay)
(defvar drover-summary-catch-up)
(defvar drover-summary-generate-function)
(defvar drover-changes-delay)
(defvar org-id-locations-file)
(defvar org-agenda-files)
(defvar org-todo-keywords)
(defvar drover-items-fresh-interval)
(defvar drover-remote-items-check-delay)
(defvar drover-owners-bot-agents)
(declare-function drover-summary-mode "drover-summary" (&optional arg))
(declare-function drover-items-set "drover-items" (session items))
(declare-function drover-drafts-create "drover-drafts" (session kind to text &optional files plan origin))
(declare-function drover-drafts-check-files "drover-drafts" (kind paths &optional directory host))
(declare-function drover-drafts-check-to "drover-drafts" (kind given))
(declare-function drover-drafts--key "drover-drafts" (session))
(declare-function drover-drafts-seen "drover-drafts" (key numbers))
(declare-function drover-drafts-revise "drover-drafts" (key number to text &optional files))
(declare-function drover-drafts-list-of "drover-drafts" (session))
(declare-function drover-items-list-of "drover-items" (session))
(declare-function drover-items-session-link "drover-items" (session))
(declare-function drover-claude-code-notice-file "drover-claude-code" (id))
(defvar drover-claude-code-notice-hooks)
(declare-function drover-task-note-session "drover-task" (key id))
(declare-function drover-fake-opencode-start "drover-fake-opencode" (directory))
(declare-function drover-fake-opencode-add "drover-fake-opencode" (id title))
(declare-function drover-fake-opencode-turn "drover-fake-opencode" (id text &optional inbox))
(declare-function drover-fake-opencode-requests "drover-fake-opencode" (&optional method))
(declare-function drover-fake-opencode-port "drover-fake-opencode" ())
(declare-function drover-fake-opencode-archive "drover-fake-opencode" (id))
(declare-function drover-claude-code-encode-directory "drover-claude-code" (dir))
(declare-function drover-claude-code-projects-directory "drover-claude-code" ())
(declare-function drover-claude-code-native-directory "drover-claude-code" (dir))

(defvar drover-remote-agent--sessions (make-hash-table :test #'equal)
  "The fake backend's sessions, by identifier.")

(defvar drover-remote-agent--order nil
  "The identifiers of the fake sessions, in order.")

(defvar drover-remote-agent--last-command (float-time)
  "When the last command came.")

(defvar drover-remote-agent--quit nil
  "Non-nil once told to quit.")

(defvar drover-remote-agent--archived (make-hash-table :test #'equal)
  "The fake backend's archived sessions, by identifier.")

(defvar drover-remote-agent--pushes nil
  "Pushes posted, newest first, as [URL TOKEN BODY], with DROVER_AGENT_PUSH.")

(defvar drover-remote-agent--idle 1000.0
  "How long the agent tells it has been idle, in seconds, for pushes.")

(defvar drover-remote-agent--push-status 200
  "The HTTP status the stand-in push server answers.")

(defvar drover-remote-agent--budget nil
  "What the source of the agent's budget answers, once told to own one.")

(defvar drover-remote-agent--budget-reset (+ (float-time) 86400)
  "When the period of the agent's budget ends, a day after it started.")

(defvar drover-remote-agent--budget-told nil
  "What the agent told of its budget, newest first: the notifications' bodies.")

(defvar drover-budget-sources)
(defvar drover-budget-interval)
(defvar drover-budget-fetch-function)
(defvar drover-budget-mode)
(defvar drover-notify-function)
(declare-function drover-budget-mode "drover-budget" (&optional arg))
(declare-function drover-budget--read "drover-budget" ())

(defvar drover-remote-agent--model-asked nil
  "What its cheap model's stand-in was asked, newest first: \"cheap-model\" sets it.")

(defvar drover-remote-agent--calls nil
  "The actions the fake backend performed, newest first, as [ACTION ID ARGUMENT].")

(defvar drover-remote-agent--slowed 0
  "How many times the functions \"slow\" slowed down were called.")

(defvar drover-remote-agent--terminals (make-hash-table :test #'equal)
  "The buffers of the fake sessions running terminals, by identifier.")

(defvar drover-remote-agent--handed nil
  "What \"hands-on-ret\" saw, latest first: lists (\"typed\" PEER ID) and (\"here\" ID HOW).")

(defvar drover-remote-agent--commands nil
  "The slash commands the fake backend's sessions offer, names: \"commands\" sets them.")

(defvar drover-remote-agent--replies (make-hash-table :test #'equal)
  "The last reply of sessions told one, by identifier; `none' for one that replied nothing.
A session not told replied \"Reply of ID\".")

(defvar drover-remote-agent--blockers (make-hash-table :test #'equal)
  "Why a session's buffer cannot take a prompt now, by identifier: \"blocker\" sets it.")

(defvar drover-remote-agent--failing nil
  "What the fake backend tells of a prompt instead of taking it: \"fail\" sets it.
A message, then `refused' or t when it knows that nothing went.")

(defvar drover-remote-agent--received '(nil "no answer set")
  "What the engine tells of a prompt looked for, as its :received: \"received\" sets it.")

(defvar drover-remote-agent--looked nil
  "The prompts looked for in the fake engine's conversations, latest first, as queries.")

(defvar drover-remote-agent--pending (make-hash-table :test #'equal)
  "The prompts a session holds unsent, oldest first, by identifier: \"pending\" sets them.")

(defvar drover-remote-agent--attaching nil
  "Non-nil while the fake backend takes files as attachments: \"attaching\" sets it.")

(defvar drover-remote-agent--automations nil
  "The automations the fake backend's service keeps, oldest first: \"automations\" sets them.
Plists, as a backend's :automations tells them.")

(defvar drover-remote-agent--automations-failure nil
  "Why the fake backend's service tells no automations, a line: \"automations\" sets it.")

(defvar drover-remote-agent--automations-read 0
  "How many times the automations of the fake backend's service were read.")

(defvar drover-remote-agent--automations-serial 0
  "The number of the last automation the fake backend's service created.")

(defun drover-remote-agent--automation (id)
  "Return an automation ID as the fake backend's service keeps one.
A program run every 15 minutes, created by the session s0, its text
longer than what a host tells of one among the others."
  (list :id id :name (concat "Watch " id) :status "active"
        :trigger (list :type "every" :value "15 minutes" :zone nil)
        :zone "Europe/Paris"
        :action (list :type "code"
                      :text (concat "// " id "\n" (make-string 3000 ?x) "\nreturn { state: 1 }")
                      :args "{\"n\":1}")
        :session "s0" :directory "C:/Users/agent/project/"
        :next (+ (float-time) 900) :created (- (float-time) 3600) :updated (- (float-time) 60)
        :runs 3 :last (- (float-time) 60) :outcome "fired" :output "Prompted s0" :state "{\"seen\":3}"))

(defun drover-remote-agent--automations-list (then else)
  "Tell THEN the automations of the fake service, or ELSE why not.
The fake backend's :automations."
  (cl-incf drover-remote-agent--automations-read)
  (if drover-remote-agent--automations-failure
      (funcall else drover-remote-agent--automations-failure)
    (funcall then (copy-sequence drover-remote-agent--automations))))

(defun drover-remote-agent--automation-act (id action arguments then else)
  "Have the fake service do ACTION on its automation ID with ARGUMENTS.
THEN and ELSE are as a backend's :automation-act takes them, called a
moment later, as a service answers.  A replacement at a time of 2020
is refused, as a time that passed."
  (push (vector "automation" (symbol-name action) id) drover-remote-agent--calls)
  (let* ((found (seq-find (lambda (automation) (equal (plist-get automation :id) id))
                          drover-remote-agent--automations))
         (put (lambda (new)
                (setq drover-remote-agent--automations
                      (mapcar (lambda (other) (if (eq other found) new other))
                              drover-remote-agent--automations))
                new))
         (answer
          (cond
           ((not found) (list else (concat "Automation not found: " id)))
           ((eq action 'pause) (list then (funcall put (plist-put (copy-sequence found) :status "paused"))))
           ((eq action 'resume) (list then (funcall put (plist-put (copy-sequence found) :status "active"))))
           ((eq action 'run)
            (list then (funcall put (plist-put (copy-sequence found) :runs (1+ (plist-get found :runs))))))
           ((eq action 'delete)
            (setq drover-remote-agent--automations (delq found drover-remote-agent--automations))
            (list then nil))
           ((eq action 'replace)
            (let ((trigger (plist-get arguments :trigger)))
              (if (string-prefix-p "2020" (plist-get trigger :value))
                  (list else (concat "Time is in the past: " (plist-get trigger :value)))
                (let ((new (append (list :id (format "aut_new%d" (cl-incf drover-remote-agent--automations-serial))
                                         :name (plist-get arguments :name)
                                         :trigger (list :type (symbol-name (plist-get trigger :type))
                                                        :value (plist-get trigger :value)
                                                        :zone (plist-get trigger :zone))
                                         :action (plist-put (copy-sequence (plist-get found :action))
                                                            :text (plist-get arguments :text))
                                         :expires (and (plist-get arguments :expires) (+ (float-time) 86400))
                                         :runs 0 :last nil :outcome nil :output nil :state nil)
                                   found)))
                  (setq drover-remote-agent--automations
                        (append (delq found drover-remote-agent--automations) (list new)))
                  (list then new (and (equal (plist-get arguments :name) "Noted") "its original stays"))))))
           (t (list else "no such action")))))
    (run-at-time 0.01 nil (lambda () (apply (car answer) (cdr answer))))))

(defun drover-remote-agent--call (action session text attachments)
  "Return the call of ACTION, a prompt TEXT to SESSION, noted with its ATTACHMENTS.
Each attachment is noted as the file it names; none, nothing more."
  (if attachments
      (vector action (drover-session-id session) text
              (vconcat (mapcar (lambda (attachment) (plist-get attachment :file)) attachments)))
    (vector action (drover-session-id session) text)))

(defvar drover-remote-agent--hold nil
  "Non-nil while confirmations are held; then the functions confirming, newest first.")

(defun drover-remote-agent--confirm (function)
  "Call FUNCTION, a confirmation, now or once released."
  (if drover-remote-agent--hold
      (push function (cdr drover-remote-agent--hold))
    (funcall function)))

(defun drover-remote-agent--action (action)
  "Return the fake backend's operation ACTION, a string, confirming.
It notes the call, changes the session as ACTION would, and confirms."
  (lambda (session &optional then else)
    (let ((id (drover-session-id session)))
      (push (vector action id :false) drover-remote-agent--calls)
      (drover-remote-agent--confirm
       (lambda ()
         (let ((live (gethash id drover-remote-agent--sessions))
               (archived (gethash id drover-remote-agent--archived)))
           (if (not (or live archived))
               (when else (funcall else "no such session"))
             (pcase action
               ("interrupt" (drover-remote-agent--set id (drover-remote-agent--with live :status 'idle)))
               ("mark-seen" (drover-remote-agent--set id (drover-remote-agent--with live :status 'idle)))
               ("dismiss" (drover-remote-agent--set id (drover-remote-agent--with live :status 'working :requests nil)))
               ("archive" (when live
                            (puthash id (drover-remote-agent--with live :archived (float-time))
                                     drover-remote-agent--archived)
                            (drover-remote-agent--set id nil)))
               ("unarchive" (when archived
                              (remhash id drover-remote-agent--archived)
                              (drover-remote-agent--set id (drover-remote-agent--with archived :archived nil))))
               ("delete" (remhash id drover-remote-agent--archived)
                (drover-remote-agent--set id nil)))
             (drover-changed-now)
             (when then (funcall then)))))))))

(defun drover-remote-agent--with (session &rest slots)
  "Return a copy of SESSION with SLOTS, a plist of slot names as keywords, set."
  (let ((copy (drover-copy-record session)))
    (cl-loop for (slot value) on slots by #'cddr
             do (setf (cl-struct-slot-value 'drover-session (intern (substring (symbol-name slot) 1)) copy)
                      value))
    (setf (drover-session-updated copy) (float-time))
    copy))

(defconst drover-remote-agent-question-body
  "## Context\n\nThe fix can go **left**, which is cheap, or right.\n\n| Way | Cost |\n|---|---|\n| Left | low |\n| Right | high |"
  "The Markdown body of the question a fake session asks.")

(defun drover-remote-agent--requests (session)
  "Return what the requests SESSION waits on ask, as a backend's :requests tells them.
A session asked a question (\"ask\" with :question) asks it in two
fields, each with a body, the second's cut by its owner; any other
asks a permission."
  (let ((id (drover-session-id session)))
    (pcase (plist-get (car (drover-session-requests session)) :kind)
      ('nil nil)
      ('question
       (list (list :id (concat "form-" id) :kind 'question :title "Questions"
                   :fields (list (list :key "q0" :type "string" :title "Way"
                                       :description "Which way should the fix go?"
                                       :body drover-remote-agent-question-body
                                       :options '("Left" "Right") :custom t)
                                 (list :key "q1" :type "string" :title "Notes"
                                       :description "Anything else?"
                                       :body "A long note…" :body-cut 25000 :custom t)))))
      (_ (list (list :id (concat "perm-" id) :kind 'permission
                     :title "Shell command: ls" :detail "ls -la"
                     :choices '("once" "always" "reject")))))))

(defun drover-remote-agent--say (format-string &rest args)
  "Tell the driver FORMAT-STRING with ARGS, on standard error."
  (message "DROVER-AGENT %s" (apply #'format format-string args)))

(defvar-local drover-remote-agent--submitted nil
  "What the stand-in shell of a fake session submitted, newest first.")

(defun drover-remote-agent--shell-submit ()
  "Submit the input of the stand-in shell, as agent-shell's submit does."
  (interactive)
  (goto-char (point-max))
  (let ((mark (process-mark (get-buffer-process (current-buffer)))))
    (push (buffer-substring-no-properties mark (point-max)) drover-remote-agent--submitted)
    (insert "\n")
    (set-marker mark (point-max))))

(defun drover-remote-agent--shell-interrupt ()
  "Interrupt the stand-in shell, asking first as agent-shell does."
  (interactive)
  (when (y-or-n-p "Interrupt? ")
    (push "INTERRUPTED" drover-remote-agent--submitted)))

(defvar-keymap drover-remote-agent--shell-mode-map
  :parent comint-mode-map
  "<remap> <comint-send-input>" #'drover-remote-agent--shell-submit
  "C-c C-c" #'drover-remote-agent--shell-interrupt
  "M-RET" #'drover-remote-agent--shell-submit)

(define-derived-mode drover-remote-agent--shell-mode comint-mode "Stand-in agent-shell"
  "A shell submitting as agent-shell does, through a command of its own.
`comint-send-input' alone only commits the line, as shell-maker's
`comint-input-sender' only keeps the input: nothing is submitted."
  (setq-local comint-input-sender (lambda (_process _input))))

(defun drover-remote-agent--terminal (id kind)
  "Start the terminal of fake session ID, of KIND, and return it.
KIND \"pty\" runs `cat' in a pty, sized by viewers as front ends'
terminals are; where processes run through pipes, as on Windows, `cat'
or, without it, a buffer echoing what is typed.  \"comint\" is a comint
buffer running `cat'; \"agent-shell\" one submitting and interrupting
through commands of its own, as agent-shell does."
  (let ((buffer (generate-new-buffer (format "*fake terminal %s*" id))))
    (with-current-buffer buffer
      (setq default-directory temporary-file-directory)
      (pcase kind
        ("agent-shell"
         (make-comint-in-buffer (format "fake-agent-shell-%s" id) buffer "cat")
         (drover-remote-agent--shell-mode)
         (insert "Agent> ")
         (set-marker (process-mark (get-buffer-process buffer)) (point-max))
         (let ((session-id id))
           (setq-local drover-session-at-point-function
                       (lambda () (gethash session-id drover-remote-agent--sessions)))))
        ("comint"
         (if (executable-find "cat")
             (make-comint-in-buffer (format "fake-shell-%s" id) buffer "cat")
           (comint-mode)))
        (_
         (if (executable-find "cat")
             (progn
               (make-process :name (format "fake-terminal-%s" id) :buffer buffer :command '("cat")
                             :connection-type 'pty :noquery t)
               (setq-local spyglass-refit-function #'spyglass-refit-process))
           (setq-local spyglass-input-function
                       (lambda (kind value)
                         (goto-char (point-max))
                         (insert (if (eq kind 'string) value (if (member value '("RET" "C-j")) "\n" "")))))))))
    ;; A session buffer, as front ends' terminals are: drover's prompts
    ;; scheduled for it find it.
    (with-current-buffer buffer
      (unless drover-session-at-point-function
        (let ((session-id id))
          (setq-local drover-session-at-point-function
                      (lambda () (gethash session-id drover-remote-agent--sessions))))))
    (puthash id buffer drover-remote-agent--terminals)
    (drover-backend-changed 'fake id)
    buffer))

(defun drover-remote-agent--digest (buffer)
  "Return the MD5 of BUFFER's text, encoded as UTF-8 with Unix newlines.
Not of the buffer as `secure-hash' encodes it, with its coding system,
whose newlines are CRLF on Windows."
  (with-current-buffer buffer
    (secure-hash 'md5 (encode-coding-string (buffer-substring-no-properties (point-min) (point-max))
                                            'utf-8-unix t))))

(defun drover-remote-agent--buffer (session)
  "Return the live terminal of SESSION, a fake session, or nil."
  (let ((buffer (gethash (drover-session-id session) drover-remote-agent--terminals)))
    (and (buffer-live-p buffer) buffer)))

(defun drover-remote-agent--close (session)
  "Close SESSION's terminal, its input not sent to the kill ring, as front ends do."
  (when-let* ((buffer (drover-remote-agent--buffer session)))
    (prog1 (drover-keep-unsent
            (list (when-let* ((process (get-buffer-process buffer))
                              ((with-current-buffer buffer (derived-mode-p 'comint-mode))))
                    (with-current-buffer buffer
                      (buffer-substring-no-properties (process-mark process) (point-max)))))
            buffer)
      (drover-kill-buffer buffer))))

(defun drover-remote-agent--open (session &optional _other-window)
  "Show SESSION's terminal, starting one as a front end resuming it would."
  (push (vector "open" (drover-session-id session) :false) drover-remote-agent--calls)
  (pop-to-buffer-same-window (or (drover-remote-agent--buffer session)
                                 (drover-remote-agent--terminal (drover-session-id session) "pty"))))

(defvar drover-remote-agent--created 0
  "How many sessions its backends started for peers.")

(defun drover-remote-agent--models ()
  "Return the models of the engine `fake'."
  (list (drover-model-create :provider-id "fakeco" :provider-name "FakeCo" :id "fast-1" :name "Fast 1"
                             :variants '((low :effort "low") (high :effort "high")) :default-variant 'low
                             :engines '(fake))
        (drover-model-create :provider-id "fakeco" :provider-name "FakeCo" :id "deep-2" :name "Deep 2"
                             :variants '((max :effort "max")) :default-variant 'max
                             :engines '(fake))))

(defun drover-remote-agent--note-create (directory engine options)
  "Note that a session of ENGINE was asked in DIRECTORY with start OPTIONS."
  (let ((model (plist-get options :model)))
    (push (vector "create" directory
                  (format "%s %s %s %s %s %s%s" engine (or (plist-get options :agent) "-")
                          (if (drover-model-p model) (drover-model-id model) "-")
                          (or (plist-get options :variant) "-")
                          (or (plist-get options :title) "-")
                          (if (plist-get options :hidden) "hidden" "shown")
                          (if (plist-get options :picked) " picked" "")))
          drover-remote-agent--calls)))

(defun drover-remote-agent--create (directory engine options then else)
  "Start a fake session of ENGINE in DIRECTORY with start OPTIONS, its terminal shown.
As a front end does: THEN gets its session, ELSE why not, in a
directory named \"fail\"; in one named \"slow\", a second later."
  (drover-remote-agent--note-create directory engine options)
  (let ((start (lambda ()
                 (if (string-match-p "fail" directory)
                     (funcall else "the fake front end failed")
                   (let* ((id (format "new%d" (cl-incf drover-remote-agent--created)))
                          (session (drover-remote-agent--session
                                    id 0 :status 'idle :directory directory
                                    :title (or (plist-get options :title) (format "New %s" id)))))
                     (drover-remote-agent--set id session)
                     (pop-to-buffer (drover-remote-agent--terminal id "pty"))
                     (drover-changed-now)
                     (funcall then session))))))
    (if (string-match-p "slow" directory)
        (run-at-time 1 nil start)
      (funcall start))))

(defun drover-remote-agent--register-engines ()
  "Register the engine `fake', its agents, models and defaults."
  (apply #'drover-register-engine 'fake :label "Fake"
                          ;; Its conversations linked, as engines telling where they ran are.
                          (append
                           (and (getenv "DROVER_AGENT_LINKABLE")
                                (list :directory (lambda (_id then _else) (funcall then "/work/project/"))
                                      :received (lambda (query callback)
                                                  (push query drover-remote-agent--looked)
                                                  (apply callback drover-remote-agent--received))))
                           (list
                          :defaults (lambda (_directory callback)
                                      (run-at-time 0.02 nil (lambda () (funcall callback (list :agent "build")))))
                          :resolve (lambda (defaults agent model variant)
                                     (list :agent (or agent (plist-get defaults :agent))
                                           :model (or model (car (drover-remote-agent--models)))
                                           :variant (or variant (and (not model) 'high))))
                          :agents (lambda (_directory) (list "build" "plan")))))
  (drover-register-model-source 'fake (lambda (_directory) (drover-remote-agent--models)) 0))

(defun drover-remote-agent--register ()
  "Register the fake backend, and a front end resuming its conversations."
  (drover-remote-agent--register-engines)
  (drover-register-resumer 'fake 'fake (lambda (id _directory)
                                         (drover-remote-agent--terminal id "pty"))
                           :by-id t)
  (drover-register-backend
   'fake :label "Fake"
   :buffer #'drover-remote-agent--buffer
   :close #'drover-remote-agent--close
   :runs-in-buffer t
   :open #'drover-remote-agent--open
   :sessions (lambda () (delq nil (mapcar (lambda (id) (gethash id drover-remote-agent--sessions))
                                          drover-remote-agent--order)))
   :session (lambda (id) (gethash id drover-remote-agent--sessions))
   :recap (lambda (session callback)
            (let ((reply (gethash (drover-session-id session) drover-remote-agent--replies)))
              (funcall callback (list :prompt (concat "Prompt of " (drover-session-id session))
                                      :reply (cond ((eq reply 'none) nil)
                                                   (reply)
                                                   (t (concat "Reply of " (drover-session-id session))))
                                      :changes (list (list "a.el" 3 1))))))
   :preview (lambda (session callback)
              (funcall callback (concat "# Preview of " (drover-session-id session)
                                        "\n\nSome **bold** text and `code`.\n\n"
                                        "```elisp\n(defun drover-agent-f () 1)\n```\n")))
   :interrupt (drover-remote-agent--action "interrupt") :interrupt-confirms t
   :mark-seen (drover-remote-agent--action "mark-seen") :mark-seen-confirms t
   :dismiss (drover-remote-agent--action "dismiss") :dismiss-confirms t
   :archive (drover-remote-agent--action "archive") :archive-confirms t
   :unarchive (drover-remote-agent--action "unarchive") :unarchive-confirms t
   :delete (drover-remote-agent--action "delete") :delete-confirms t
   :rename (lambda (session title)
             (push (vector "rename" (drover-session-id session) title) drover-remote-agent--calls)
             (drover-remote-agent--set (drover-session-id session)
                                       (drover-remote-agent--with session :title title))
             (drover-changed-now))
   :submit (lambda (session text then else &optional attachments)
             (push (drover-remote-agent--call "send" session text attachments) drover-remote-agent--calls)
             (if drover-remote-agent--failing
                 (apply else drover-remote-agent--failing)
               (drover-remote-agent--confirm then)))
   ;; A fork is a session of its own, given once it exists, a moment later.
   :fork-hidden (lambda (session then _else)
                  (let* ((id (drover-session-id session))
                         (fork (format "%s-fork" id)))
                    (push (vector "fork" id :false) drover-remote-agent--calls)
                    (drover-remote-agent--confirm
                     (lambda ()
                       (drover-remote-agent--set
                        fork (drover-remote-agent--with session :id fork :title (concat "Fork of " id)))
                       (drover-changed-now)
                       (funcall then (gethash fork drover-remote-agent--sessions))))))
   :compact (lambda (session)
              (push (vector "compact" (drover-session-id session) :false) drover-remote-agent--calls))
   :fit-width (lambda (session columns)
                (push (vector "fit-width" (drover-session-id session) columns) drover-remote-agent--calls))
   :pending-prompts (lambda (session) (length (gethash (drover-session-id session) drover-remote-agent--pending)))
   :edit-pending #'ignore
   :withdraw-pending (lambda (session then _else)
                       (let* ((id (drover-session-id session))
                              (texts (gethash id drover-remote-agent--pending)))
                         (push (vector "withdraw" id :false) drover-remote-agent--calls)
                         (remhash id drover-remote-agent--pending)
                         (drover-views-changed (list (cons 'fake id)))
                         (drover-changed-now)
                         (funcall then texts)))
   ;; Files of a peer's prompt as its own attachments, once told to.
   :attach-file (lambda (_session file name)
                  (and drover-remote-agent--attaching (list :file file :name name)))
   ;; A draft in its input, as a front end tells one.
   :blocker (lambda (session) (gethash (drover-session-id session) drover-remote-agent--blockers))
   ;; The automations its service runs by itself.
   :automations #'drover-remote-agent--automations-list
   :automation-act #'drover-remote-agent--automation-act
   ;; Its commands run through a request of their own, as a service's:
   ;; a prompt is text to it.  A moment later, as a service answers.
   :commands (lambda (_session callback)
               (run-at-time 0.01 nil callback drover-remote-agent--commands))
   :command (lambda (session name arguments options)
              (push (vector "command" (drover-session-id session) (concat name " " arguments))
                    drover-remote-agent--calls)
              (when-let* ((then (plist-get options :then)))
                (drover-remote-agent--confirm then)))
   ;; Options applied as a front end would, the agent changing at once.
   :apply-options (lambda (session options then &optional _else)
                    (push (vector "options" (drover-session-id session)
                                  (or (plist-get options :agent) :false)
                                  (let ((model (plist-get options :model)))
                                    (if (drover-model-p model) (drover-model-id model) :false))
                                  (let ((variant (plist-get options :variant)))
                                    (if variant (symbol-name variant) :false)))
                          drover-remote-agent--calls)
                    (when-let* ((agent (plist-get options :agent))
                                (live (gethash (drover-session-id session) drover-remote-agent--sessions)))
                      (drover-remote-agent--set (drover-session-id session)
                                                (drover-remote-agent--with live :agent agent))
                      (drover-changed-now))
                    (funcall then))
   :options (lambda (_session) nil)
   :settable (lambda (_session) '(:agent :variant))
   :engines '(fake)
   :create #'drover-remote-agent--create
   :send (lambda (session text _token &optional attachments)
           (push (drover-remote-agent--call "prompt" session text attachments) drover-remote-agent--calls))
   :requests (lambda (session callback)
               (funcall callback (drover-remote-agent--requests session)))
   :answer (lambda (session id answer then else)
             (let ((sid (drover-session-id session)))
               (if (not (member id (list (concat "perm-" sid) (concat "form-" sid))))
                   (funcall else "no such request pending")
                 (push (vector "answer" sid
                               (if (plist-member answer :answer)
                                   (mapconcat (lambda (pair) (format "%s=%s" (car pair) (cdr pair)))
                                              (plist-get answer :answer) " ")
                                 (plist-get answer :decision)))
                       drover-remote-agent--calls)
                 (drover-remote-agent--set sid (drover-remote-agent--with session :requests nil :status 'working))
                 (drover-changed-now)
                 (funcall then))))
   :history (lambda (callback)
              ;; Later, as a service answers.
              (run-at-time 0.05 nil
                           (lambda ()
                             (funcall callback (list (drover-remote-agent--session "old1" 0 :status 'idle)
                                                     (drover-remote-agent--session "old2" 0 :status 'idle))))))
   :archived (lambda (callback)
               (funcall callback (cons (drover-remote-agent--session "gone1" 0 :status 'idle
                                                                     :since 1699990000.0 :updated 1699990000.0
                                                                     :created 1699900000.0
                                                                     :archived 1700000000.0)
                                       (hash-table-values drover-remote-agent--archived))))))

(defun drover-remote-agent--session (id index &rest properties)
  "Return a fake session ID, the INDEXth, with PROPERTIES over the defaults."
  (let ((now (float-time)))
    (apply #'drover-session-create
           (append properties
                   (list :backend 'fake :id id :title (format "Session %s" id)
                         :directory "/work/project/" :project "project" :branch "main"
                         :status (nth (% index 4) '(idle working done waiting))
                         :since (- now (* 60 index)) :updated (- now (* 30 index))
                         :created (- now 86400) :agent "build" :model "Opus 5.5"
                         :effort "high" :provider-name "Anthropic"
                         :context-tokens (* 1000 index) :context-limit 200000
                         :engine 'fake :engine-id id)))))

(defun drover-remote-agent--set (id session)
  "Make SESSION the fake session ID, nil removing it, and report it."
  (if session
      (progn (unless (gethash id drover-remote-agent--sessions)
               (setq drover-remote-agent--order (append drover-remote-agent--order (list id))))
             (puthash id session drover-remote-agent--sessions))
    (remhash id drover-remote-agent--sessions)
    (setq drover-remote-agent--order (delete id drover-remote-agent--order)))
  (drover-backend-changed 'fake id))

(defvar drover-remote-agent--oc-archived (make-hash-table :test #'equal)
  "When the fake OpenCode service's sessions archived were, by identifier.")

(defun drover-remote-agent--opencode-session (id)
  "Return the record of the fake OpenCode service's session ID, or nil."
  (when-let* ((info (gethash id drover-fake-opencode--sessions)))
    (drover-session-create :backend 'opencode :id id :title (alist-get 'title info)
                           :directory (or (alist-get 'directory (alist-get 'location info))
                                          drover-fake-opencode-directory)
                           :status 'idle
                           :engine 'opencode :engine-id id :agent "build"
                           :archived (gethash id drover-remote-agent--oc-archived)
                           :updated (float-time) :created (float-time))))

(defvar drover-remote-agent--search-delay 0.01
  "Seconds the stand-in of OpenCode's search takes to answer.")

(defvar drover-remote-agent--search-failure nil
  "What the stand-in of OpenCode's search fails with, or nil when it answers.")

(defun drover-remote-agent--oc-texts (id)
  "Return the texts of the fake OpenCode session ID's messages, as (MESSAGE-ID . TEXT)."
  (delq nil (mapcar (lambda (message)
                      (when-let* ((text (or (alist-get 'text message)
                                            (alist-get 'text (seq-first (alist-get 'content message))))))
                        (cons (alist-get 'id message) text)))
                    (gethash id drover-fake-opencode--messages))))

(defun drover-remote-agent--oc-search (query scope callback)
  "Search the fake OpenCode service's messages for QUERY, for CALLBACK.
A stand-in of drover's OpenCode backend's :search, as it answers
through `opencode-search-sessions', QUERY evaluated over each session's
messages: later, a match per session naming it by its
key, the archived sessions only while SCOPE says they show; the calls
noted, and their cancellations."
  (push (vector "search" query :false) drover-remote-agent--calls)
  (let* ((expression (plist-get (drover-query-parse query) :expression))
         (positives (drover-query-positives expression))
         (timer (run-at-time
                 drover-remote-agent--search-delay nil
                 (lambda ()
                   (if drover-remote-agent--search-failure
                       (funcall callback (list :failure drover-remote-agent--search-failure))
                     (let ((matches nil))
                       (dolist (id drover-fake-opencode--order)
                         (when (and (or (plist-get scope :archived)
                                        (not (gethash id drover-remote-agent--oc-archived)))
                                    (funcall (plist-get scope :wanted) (list :key (cons 'opencode id))))
                           (let* ((texts (drover-remote-agent--oc-texts id))
                                  (holding (lambda (term)
                                             (seq-find (lambda (entry)
                                                         (drover-query-term-in term (downcase (cdr entry))))
                                                       texts))))
                             (when (and expression (drover-query-evaluate expression holding))
                               (let ((found (seq-some holding positives)))
                                 (push (list :key (cons 'opencode id) :snippet (cdr found) :position (car found))
                                       matches))))))
                       (funcall callback (nreverse matches))
                       (funcall callback 'done)))))))
    (lambda ()
      (push (vector "search-cancel" query :false) drover-remote-agent--calls)
      (cancel-timer timer))))

(defun drover-remote-agent--opencode ()
  "Start the fake OpenCode service, and the backend of its sessions."
  (require 'drover-fake-opencode)
  (require 'opencode-service)
  (setq opencode-service-registration-file
        (drover-fake-opencode-start (or (getenv "DROVER_AGENT_DIR") default-directory))
        ;; Never the user's CLI, whose version opencode.el asks as it
        ;; finds the service, waiting for it, silent meanwhile.
        opencode-command "drover-agent-no-opencode")
  (drover-register-engine 'opencode :label "OpenCode"
                          :defaults (lambda (_directory callback) (funcall callback nil))
                          :agents (lambda (_directory) (list "build")))
  ;; Its sessions' records follow a move, as drover's OpenCode backend follows its registry.
  (add-hook 'drover-fake-opencode-moved-functions (lambda (id) (drover-backend-changed 'opencode id)))
  (drover-register-backend
   'opencode :label "OpenCode"
   :sessions (lambda () (delq nil (mapcar #'drover-remote-agent--opencode-session drover-fake-opencode--order)))
   :session #'drover-remote-agent--opencode-session
   :search #'drover-remote-agent--oc-search
   ;; A session of its service, as drover's OpenCode backend starts one.
   :engines '(opencode)
   :create (lambda (directory engine options then _else)
             (drover-remote-agent--note-create directory engine options)
             (let ((id (format "ses_new%d" (cl-incf drover-remote-agent--created))))
               (drover-fake-opencode-add id (or (plist-get options :title) "New session"))
               (drover-backend-changed 'opencode id)
               (drover-changed-now)
               (run-at-time 0.05 nil (lambda () (funcall then (drover-remote-agent--opencode-session id))))))
   :send (lambda (session text _token &optional _attachments)
           (push (vector "prompt" (drover-session-id session) text) drover-remote-agent--calls)
           (drover-fake-opencode-turn (drover-session-id session) text))))

(defun drover-remote-agent--json (value)
  "Return VALUE, a plist parsed from JSON, with false as nil."
  (cl-loop for (k v) on value by #'cddr nconc (list k (if (eq v :false) nil v))))

(defvar drover-drafts-senders)

(defvar drover-remote-agent--drafts-sent nil
  "The texts of the drafts the agent's test sender sent, newest first.")

(defvar drover-remote-agent--drafts-files nil
  "The files of the drafts the agent's test sender sent, newest first.
Each a vector of [NAME CONTENT], as the sender found them.")

(defun drover-remote-agent--drafts-sender ()
  "Have the agent send its drafts, and those of its peers, through a test sender.
It keeps what it sent, the files read as it sends, and answers a link
of its own: a Slack permalink, or an email's mu4e link.  A plan it
applies a second after, or fails to when its text says so."
  (cl-flet ((sender (link)
              (lambda (draft callback)
                (push (plist-get draft :text) drover-remote-agent--drafts-sent)
                (push (vconcat (mapcar (lambda (file)
                                         (vector (plist-get file :name)
                                                 (with-temp-buffer
                                                   (insert-file-contents (plist-get file :path))
                                                   (buffer-string))))
                                       (plist-get draft :files)))
                      drover-remote-agent--drafts-files)
                (funcall callback (list :link (format link (length drover-remote-agent--drafts-sent)))))))
    (setopt drover-drafts-senders
            (list (cons 'slack (sender "https://agent.slack.com/archives/C1/p%d"))
                  (cons 'email (sender "mu4e:msgid:%d@agent.example"))
                  (cons 'terraform
                        (lambda (draft callback)
                          (push (plist-get draft :text) drover-remote-agent--drafts-sent)
                          (push [] drover-remote-agent--drafts-files)
                          (run-at-time 1 nil callback
                                       (if (string-search "stale" (plist-get draft :text))
                                           (list :failure "Error: Saved plan is stale" :spent t)
                                         (list :label "Apply complete! Resources: 1 added, 0 changed, 0 destroyed.")))))))))

;;;; Updating drover in place

(defvar drover-remote-agent--sentinels nil
  "Timers the remote layer's state held, which a layer stopping it cancels.
Put there by `drover-remote-agent--older', due in an hour.")

(defvar drover-remote-agent--updated nil
  "What the last update told, a plist, once it ended: see `drover-remote-agent--update'.")

(defun drover-remote-agent--older-record (object type slots)
  "Return OBJECT, a structure of TYPE, made anew of SLOTS, its values kept by name.
SLOTS are the names of the slots, `cl-tag-slot' first, as another
version of drover defined TYPE; a slot OBJECT lacks holds its name."
  (let ((now (mapcar #'car (cl-struct-slot-info type))))
    (apply #'record type (mapcar (lambda (slot)
                                   (if-let* ((position (seq-position now slot)))
                                       (aref object position)
                                     slot))
                                 (cdr slots)))))

(defun drover-remote-agent--older ()
  "Make the remote layer's state as a drover whose types hold a slot more made it.
Each of the remote layer's types holds a slot `older' after its first,
as that drover noted them; the state, its peers and subscriptions are
made anew so, holding their values by name, as drover's files loaded
anew find what the running version made.  Each holds a timer of its own
besides, of `drover-remote-agent--sentinels', which the layer stopping
it must cancel."
  (let* ((types '(drover-remote--state drover-remote--peer drover-remote--sub))
         (older (mapcar (lambda (type)
                          (let ((now (mapcar #'car (cl-struct-slot-info type))))
                            (cons type (append (seq-take now 2) '(older) (nthcdr 2 now)))))
                        types))
         (state drover-remote--state)
         (peers (make-hash-table :test #'equal))
         (subs (make-hash-table :test #'eq :weakness 'key))
         (sentinel (lambda ()
                     (car (push (run-at-time 3600 nil #'ignore) drover-remote-agent--sentinels)))))
    (dolist (entry older)
      (puthash (car entry) (cons (cdr entry) (list (car entry))) drover--layouts))
    (maphash (lambda (name peer)
               (setf (drover-remote--peer-flusher peer) (funcall sentinel))
               (puthash name (drover-remote-agent--older-record peer 'drover-remote--peer
                                                                (alist-get 'drover-remote--peer older))
                        peers))
             (drover-remote--state-peers state))
    (maphash (lambda (connection sub)
               (setf (drover-remote--sub-timer sub) (funcall sentinel))
               (puthash connection (drover-remote-agent--older-record sub 'drover-remote--sub
                                                                      (alist-get 'drover-remote--sub older))
                        subs))
             (drover-remote--state-subs state))
    (setf (drover-remote--state-watch state) (funcall sentinel)
          (drover-remote--state-peers state) peers
          (drover-remote--state-subs state) subs
          (drover-remote--state-stamp state) (drover-layout 'drover-remote--state 'drover-remote--peer
                                                            'drover-remote--sub 'drover-session))
    (setq drover-remote--state (drover-remote-agent--older-record state 'drover-remote--state
                                                                  (alist-get 'drover-remote--state older)))))

(defun drover-remote-agent--update (older)
  "Load drover's files anew, as a package manager updating it in Emacs does.
The active modes named after drover's features whose symbols tell
`restart-on-reload' stay on and are turned on again after, the others
are turned off before and on after; the features are forgotten, then
required again, the oldest first.  With OLDER, the remote layer's state
is as a drover of other layouts made it once those modes are off (see
`drover-remote-agent--older').  `drover-remote-agent--updated' then
tells the modes kept on, those turned off and the files loaded, or the
error the update ended with."
  (let* ((directory (file-name-directory (locate-library "drover-core")))
         ;; Compared by name: `file-equal-p' reads the directory's
         ;; attributes twice, which differ when a program uses it in between.
         (drover (seq-filter (lambda (feature)
                               (when-let* ((file (locate-library (symbol-name feature))))
                                 (and (string-prefix-p "drover" (symbol-name feature))
                                      (equal (file-name-directory file) directory))))
                             features))
         (modes (seq-filter (lambda (mode) (and (boundp mode) (symbol-value mode)))
                            (mapcar (lambda (feature) (intern (format "%s-mode" feature))) drover)))
         (kept (seq-filter (lambda (mode) (get mode 'restart-on-reload)) modes))
         (off (seq-difference modes kept)))
    (condition-case err
        (progn
          (dolist (mode off)
            (funcall mode -1))
          (when older
            (drover-remote-agent--older))
          (setq features (seq-difference features drover))
          (dolist (feature (reverse drover))
            (unless (featurep feature)
              (require feature)))
          (dolist (mode modes)
            (funcall mode 1))
          (setq drover-remote-agent--updated
                (list :kept (vconcat (mapcar #'symbol-name kept))
                      :off (vconcat (mapcar #'symbol-name off))
                      :loaded (length drover))))
      (error (setq drover-remote-agent--updated (list :error (drover-error-message err)))))))

(defun drover-remote-agent--leftovers ()
  "Tell what the remote layer may have left: its live connections, and timers.
A plist of :connections, the spyglass connections live or trying to
be, :live, those live, and :sentinels, the timers of
`drover-remote-agent--sentinels' still due."
  (list :connections (length (seq-remove (lambda (connection) (eq (spyglass-connection-state connection) 'closed))
                                         (spyglass-connections)))
        :live (seq-count #'spyglass-connection-live-p (spyglass-connections))
        :sentinels (seq-count (lambda (timer) (memq timer timer-list)) drover-remote-agent--sentinels)))

(defun drover-remote-agent--command (_connection message reply)
  "Run MESSAGE, a command, and answer through REPLY."
  (setq drover-remote-agent--last-command (float-time))
  (let ((args (drover-remote-agent--json message)))
    (pcase (plist-get args :op)
      ("sessions"
       (let ((n (plist-get args :n))
             (prefix (or (plist-get args :prefix) "s"))
             (children (or (plist-get args :children) 0)))
         (clrhash drover-remote-agent--sessions)
         (setq drover-remote-agent--order nil)
         (dotimes (i n)
           (let ((id (format "%s%d" prefix i)))
             (drover-remote-agent--set id (drover-remote-agent--session id i))
             (dotimes (j children)
               (let ((child (format "%s%d-%d" prefix i j)))
                 (drover-remote-agent--set child (drover-remote-agent--session
                                                  child j :parent id
                                                  :title (format "Subagent %s" child)))))))
         (drover-backend-changed 'fake)
         (drover-changed-now)
         (funcall reply (list :count (hash-table-count drover-remote-agent--sessions)))))
      ("change"
       (let ((count 0))
         (seq-doseq (id (plist-get args :ids))
           (when-let* ((session (gethash id drover-remote-agent--sessions)))
             (let ((copy (drover-copy-record session)))
               (when (plist-get args :title) (setf (drover-session-title copy) (plist-get args :title)))
               (when (plist-get args :directory) (setf (drover-session-directory copy) (plist-get args :directory)))
               (when (plist-get args :agent) (setf (drover-session-agent copy) (plist-get args :agent)))
               (when (plist-get args :status)
                 (setf (drover-session-status copy) (intern (plist-get args :status))))
               (setf (drover-session-updated copy) (- (float-time) (* 86400 (or (plist-get args :days-ago) 0))))
               ;; A session telling no activity, as some backends' do.
               (when (plist-get args :untimed)
                 (setf (drover-session-since copy) nil (drover-session-updated copy) nil))
               (drover-remote-agent--set id copy)
               (cl-incf count))))
         (when (plist-get args :now) (drover-changed-now))
         (funcall reply (list :changed count))))
      ("commands"
       ;; Its sessions offer the slash commands NAMES, and no other.
       (setq drover-remote-agent--commands (append (plist-get args :names) nil))
       (funcall reply (list :ok t)))
      ("pending"
       ;; Session ID holds the prompts TEXTS unsent, as a turn running
       ;; holds those sent meanwhile; without TEXTS, none.
       (let ((id (plist-get args :id)))
         (if (plist-get args :texts)
             (puthash id (append (plist-get args :texts) nil) drover-remote-agent--pending)
           (remhash id drover-remote-agent--pending))
         ;; Its record stays the same, as a front end's queue changing.
         (drover-views-changed (list (cons 'fake id)))
         (drover-changed-now)
         (funcall reply (list :ok t))))
      ("blocker"
       ;; The buffer of session ID cannot take a prompt now, WHY saying
       ;; why, as a draft in its input has it; without WHY, it can again.
       (if (plist-get args :why)
           (puthash (plist-get args :id) (plist-get args :why) drover-remote-agent--blockers)
         (remhash (plist-get args :id) drover-remote-agent--blockers))
       (funcall reply (list :ok t)))
      ("fail"
       ;; The backend fails its prompts, WHY saying why and FACT what it
       ;; knows of them; without WHY, it takes them again.
       (setq drover-remote-agent--failing
             (and (plist-get args :why)
                  (cons (plist-get args :why)
                        (pcase (plist-get args :fact) ("refused" '(refused)) ("unsent" '(t))))))
       (funcall reply (list :ok t)))
      ("received"
       ;; The engine tells FOUND of the prompts looked for from now on, or
       ;; nothing, WHY saying why; answered with those looked for so far.
       (when (or (plist-get args :found) (plist-get args :why))
         (setq drover-remote-agent--received
               (list (and (plist-get args :found) (intern (plist-get args :found)))
                     (or (plist-get args :why) (plist-get args :at)))))
       (funcall reply (list :looked (vconcat (mapcar (lambda (query)
                                                       (list :id (plist-get query :id) :text (plist-get query :text)
                                                             :run (plist-get query :run) :since (plist-get query :since)
                                                             :backend (symbol-name (plist-get query :backend))))
                                                     (reverse drover-remote-agent--looked))))))
      ("add"
       (seq-doseq (id (plist-get args :ids))
         (drover-remote-agent--set id (drover-remote-agent--session
                                       id 1 :title (or (plist-get args :title) (format "Session %s" id)))))
       (drover-changed-now)
       (funcall reply (list :ok t)))
      ("remove"
       (seq-doseq (id (plist-get args :ids))
         (drover-remote-agent--set id nil))
       (drover-changed-now)
       (funcall reply (list :ok t)))
      ("churn"
       ;; Each change taken in by the index before the next: a revision each.
       (let ((id (plist-get args :id)))
         (dotimes (i (plist-get args :count))
           (when-let* ((session (gethash id drover-remote-agent--sessions)))
             (let ((copy (drover-copy-record session)))
               (setf (drover-session-title copy) (format "Churn %d" i))
               (drover-remote-agent--set id copy)
               (drover-changed-now))))
         (funcall reply (list :rev (plist-get (drover-remote-owner-stats) :rev)))))
      ("ask"
       ;; Sessions waiting for the user: a permission each, or with
       ;; QUESTION a question (see `drover-remote-agent--requests').
       (seq-doseq (id (plist-get args :ids))
         (when-let* ((session (gethash id drover-remote-agent--sessions)))
           (drover-remote-agent--set id (drover-remote-agent--with
                                         session :status 'waiting
                                         :requests (list (if (eq (plist-get args :question) t)
                                                             (list :kind 'question :summary "Which way should the fix go?")
                                                           (list :kind 'permission :summary "ls")))))))
       (drover-changed-now)
       (funcall reply (list :ok t)))
      ("notify"
       ;; Sessions notifying the user, on its desktop and its phones.
       (drover-changed-now)
       (seq-doseq (id (plist-get args :ids))
         (when-let* ((record (drover-index-session (cons 'fake id))))
           (drover-set-notify record t)))
       (drover-changed-now)
       (funcall reply (list :ok t)))
      ("review-set"
       ;; The changes the fake engine tells of each conversation: a file
       ;; whose patch adds LINES lines, naming the conversation and the
       ;; scope, and a file deleted.
       (let ((lines (or (plist-get args :lines) 2)))
         (require 'drover-model)
         (drover-register-engine
          'fake :label "Fake"
          :changes (lambda (id scope _directory callback)
                     (funcall callback
                              (list :files (list (list :file "src/a.el" :status 'modified
                                                       :additions lines :deletions 1
                                                       :patch (concat (format "@@ -1,1 +1,%d @@ %s %s\n" lines id scope)
                                                                      "-old\n"
                                                                      (mapconcat (lambda (index) (format "+new %d\n" index))
                                                                                 (number-sequence 1 lines) "")))
                                                 (list :file "gone.el" :status 'deleted))
                                    :notes (list "A note")))))
         (funcall reply (list :ok t))))
      ("calls"
       (funcall reply (list :calls (vconcat (reverse drover-remote-agent--calls)))))
      ("slow"
       ;; The function FUNCTION of drover's FEATURE, loaded first, busy MS
       ;; milliseconds more each time it is called, its timers and
       ;; processes waiting.
       (when-let* ((feature (intern-soft (plist-get args :feature)))
                   ((string-prefix-p "drover-" (symbol-name feature))))
         (require feature))
       (let ((function (intern-soft (plist-get args :function)))
             (seconds (/ (or (plist-get args :ms) 1) 1000.0)))
         (if (not (and function (string-prefix-p "drover-" (symbol-name function)) (fboundp function)))
             (funcall reply nil "no such function")
           (advice-add function :around
                       (lambda (original &rest arguments)
                         (cl-incf drover-remote-agent--slowed)
                         (let ((end (+ (float-time) seconds)))
                           (while (< (float-time) end)))
                         (apply original arguments))
                       '((name . drover-remote-agent-slow)))
           (funcall reply (list :ok t)))))
      ("slowed"
       ;; How often the functions slowed down were called, and the
       ;; readings this host runs for its peers.
       (funcall reply (list :calls drover-remote-agent--slowed
                            :readings (if (fboundp 'drover-remote-readings-count)
                                          (drover-remote-readings-count)
                                        0))))
      ("trigger"
       ;; An event NAME, of LABEL, prompts may wait for there: taking an
       ;; argument with READ, which is its key, repeating with REPEAT,
       ;; shared with its peers with SHARED.
       (require 'drover-schedule)
       (drover-schedule-define-trigger (intern (plist-get args :name)) (plist-get args :label)
                                       :read (and (plist-get args :read) #'ignore)
                                       :repeat (plist-get args :repeat)
                                       :shared (plist-get args :shared))
       (funcall reply (list :ok t)))
      ("attaching"
       (setq drover-remote-agent--attaching (plist-get args :on))
       (funcall reply (list :ok t)))
      ("automations"
       ;; Its service keeps the automations IDS, each a program run every
       ;; 15 minutes; or tells none, FAIL saying why.  Without either,
       ;; answered those it keeps, [ID STATUS NAME] each, and how many
       ;; times they were read.
       (when (plist-member args :ids)
         (setq drover-remote-agent--automations
               (mapcar #'drover-remote-agent--automation (append (plist-get args :ids) nil))))
       (when (plist-member args :fail)
         (setq drover-remote-agent--automations-failure (plist-get args :fail)))
       (funcall reply (list :read drover-remote-agent--automations-read
                            :kept (vconcat (mapcar (lambda (automation)
                                                     (vector (plist-get automation :id)
                                                             (plist-get automation :status)
                                                             (plist-get automation :name)))
                                                   drover-remote-agent--automations)))))
      ("goals"
       ;; Its goals as it keeps them: identifier, state, who set them, the peer's task, its own.
       (require 'drover-goal)
       (funcall reply (list :goals (vconcat (mapcar (lambda (goal)
                                                      (vector (plist-get goal :id) (symbol-name (plist-get goal :state))
                                                              (or (plist-get goal :by) :false)
                                                              (or (plist-get goal :peer-task) :false)
                                                              (or (plist-get goal :task) :false)))
                                                    (drover-goal--goals))))))
      ("org"
       ;; An Org file NAME of its own directory holding TEXT, visited,
       ;; of its agenda: the headings its lists of items and their
       ;; places name, whose IDs Org finds as it scans.
       (require 'org-id)
       (let ((file (expand-file-name (plist-get args :name)
                                     (or (getenv "DROVER_AGENT_DIR") default-directory))))
         (with-temp-file file
           (insert (plist-get args :text)))
         (find-file-noselect file)
         (cl-pushnew file org-agenda-files :test #'equal)
         (org-id-update-id-locations nil t)
         (funcall reply (list :file file))))
      ("org-todo"
       ;; The heading of ID HEADING, in the Org file NAME of its own
       ;; directory, takes the state STATE, as Org's commands set one:
       ;; in its buffer, saved or not.
       (require 'org)
       (let ((file (expand-file-name (plist-get args :name)
                                     (or (getenv "DROVER_AGENT_DIR") default-directory))))
         (with-current-buffer (find-file-noselect file)
           (org-with-wide-buffer
            (goto-char (point-min))
            (re-search-forward (format "^[ \t]*:ID:[ \t]+%s[ \t]*$" (regexp-quote (plist-get args :heading))))
            (org-back-to-heading t)
            (let ((org-log-done nil) (org-log-into-drawer nil) (org-todo-log-states nil))
              (org-todo (plist-get args :state))))
           (when (plist-get args :save)
             (let ((save-silently t)) (save-buffer))))
         (funcall reply (list :ok t))))
      ("items-goes"
       ;; The item N of the list of session ID goes to GOES, as its
       ;; user says in its side list there.
       (require 'drover-items)
       (drover-items-set-goes (drover-items--key (drover-index-session (cons 'fake (plist-get args :id))))
                              (plist-get args :n) (intern (plist-get args :goes)))
       (funcall reply (list :ok t)))
      ("items-tell"
       ;; The user of session ID applied where its items go there.
       (require 'drover-items)
       (let ((record (drover-index-session (cons 'fake (plist-get args :id)))))
         (drover-items-tell record (drover-items--key record)))
       (funcall reply (list :ok t)))
      ("draft-create"
       ;; A draft of session ID, as its agent writes it: a Slack message
       ;; of TEXT to CHANNEL, or, KIND "email", an email of TEXT TO an
       ;; address, of SUBJECT, or replying to the message REPLY,
       ;; carrying FILES, paths of this host.  Its drafts are sent by
       ;; the agent's test sender, which keeps what it sent (see
       ;; "drafts-sent").
       (require 'drover-drafts)
       (drover-remote-agent--drafts-sender)
       (drover-changed-now)
       (let* ((kind (if (equal (plist-get args :kind) "email") 'email 'slack))
              (draft (drover-drafts-create (drover-index-session (cons 'fake (plist-get args :id)))
                                           kind
                                           (if (eq kind 'email)
                                               (drover-drafts-check-to 'email (list :to (plist-get args :to)
                                                                                    :subject (plist-get args :subject)
                                                                                    :reply (plist-get args :reply)))
                                             (list :channel (plist-get args :channel)))
                                           (plist-get args :text)
                                           (and (plist-get args :files)
                                                (drover-drafts-check-files kind (append (plist-get args :files) nil))))))
         (funcall reply (list :n (plist-get draft :id)))))
      ("plan-create"
       ;; A plan of Terraform of session ID, of TEXT, made in DIRECTORY
       ;; of HOST, given ARGUMENTS and a secret of pass, as the tool
       ;; drover-plan-create keeps one.  Applied by the test sender.
       (require 'drover-drafts)
       (drover-remote-agent--drafts-sender)
       (drover-changed-now)
       (let ((draft (drover-drafts-create (drover-index-session (cons 'fake (plist-get args :id)))
                                          'terraform
                                          (list :directory (plist-get args :directory) :host (plist-get args :host)
                                                :program "terraform" :arguments (append (plist-get args :arguments) nil)
                                                :environment '(("TF_DATA_DIR" . "/tmp/data"))
                                                :secrets '(("TOKEN" . "agent/token")))
                                          (plist-get args :text) nil '(:run "r1" :digest "d1"))))
         (funcall reply (list :n (plist-get draft :id)))))
      ("draft-files"
       ;; The paths of the files the draft N of session ID carries.
       (require 'drover-drafts)
       (let ((draft (seq-find (lambda (draft) (eql (plist-get draft :id) (plist-get args :n)))
                              (plist-get (drover-drafts-list-of (drover-index-session (cons 'fake (plist-get args :id))))
                                         :drafts))))
         (funcall reply (list :paths (vconcat (mapcar (lambda (file) (plist-get file :path))
                                                      (plist-get draft :files)))))))
      ("draft-revise"
       ;; The agent of session ID changes its draft N to TEXT.
       (require 'drover-drafts)
       (let ((key (drover-drafts--key (drover-index-session (cons 'fake (plist-get args :id))))))
         (drover-drafts-seen key (list (plist-get args :n)))
         (drover-drafts-revise key (plist-get args :n) nil (plist-get args :text))
         (funcall reply (list :ok t))))
      ("drafts"
       ;; The drafts of session ID as it keeps them: each as
       ;; [NUMBER STATUS TEXT BY].
       (require 'drover-drafts)
       (let ((list (drover-drafts-list-of (drover-index-session (cons 'fake (plist-get args :id))))))
         (funcall reply
                  (list :drafts (vconcat (mapcar (lambda (draft)
                                                   (vector (plist-get draft :id) (symbol-name (plist-get draft :status))
                                                           (plist-get draft :text) (symbol-name (plist-get draft :by))))
                                                 (plist-get list :drafts)))
                        :notices (vconcat (mapcar (lambda (notice) (plist-get notice :text))
                                                  (drover-notices-pending
                                                   (drover--conversation-key
                                                    (drover-index-session (cons 'fake (plist-get args :id)))))))))))
      ("drafts-sent"
       ;; The texts the agent's test sender sent, oldest first, the files
       ;; of each, and the directories of files sent for peers left.
       (require 'drover-drafts)
       (drover-remote-agent--drafts-sender)
       (let ((delivered (expand-file-name "drafts/delivered/" drover-state-directory)))
         (funcall reply (list :sent (vconcat (reverse drover-remote-agent--drafts-sent))
                              :files (vconcat (reverse drover-remote-agent--drafts-files))
                              :left (length (and (file-directory-p delivered)
                                                 (directory-files delivered nil "\\`[^.]")))))))
      ("items-set"
       ;; The list of session ID given ITEMS, as its agent gives them,
       ;; each [TITLE STATUS HEADING NUMBER], the last two when it has a
       ;; heading and updates an item.
       (require 'drover-items)
       (drover-changed-now)
       (drover-items-set
        (drover-index-session (cons 'fake (plist-get args :id)))
        (mapcar (lambda (item)
                  (append (list :title (aref item 0) :status (intern (aref item 1)))
                          (and (length> item 2) (stringp (aref item 2)) (list :heading (aref item 2)))
                          (and (length> item 3) (natnump (aref item 3)) (list :id (aref item 3)))))
                (plist-get args :items)))
       (funcall reply (list :ok t)))
      ("item-take"
       ;; Item N of the list of session ID was taken by the session the
       ;; link TO names, as a piece handed over records it.
       (require 'drover-items)
       (require 'drover-remote-handoff)
       (drover-changed-now)
       (drover-items-set
        (drover-index-session (cons 'fake (plist-get args :id)))
        (list (list :id (plist-get args :n)
                    :session (drover-remote-handoff--named (plist-get args :to) (plist-get args :title)))))
       (funcall reply (list :ok t)))
      ("items"
       ;; The list of session ID as it keeps it: each item as
       ;; [NUMBER TITLE STATUS GOES PLACE SENT].
       (require 'drover-items)
       (let* ((record (drover-index-session (cons 'fake (plist-get args :id))))
              (list (and record (drover-items-list-of record))))
         (funcall reply
                  (list :items (vconcat
                                (mapcar (lambda (item)
                                          (vector (plist-get item :id) (plist-get item :title)
                                                  (symbol-name (plist-get item :status))
                                                  (if (plist-get item :goes) (symbol-name (plist-get item :goes)) :false)
                                                  (or (plist-get (plist-get item :place) :uri) :false)
                                                  (if (plist-get item :sent)
                                                      (symbol-name (car (plist-get item :sent)))
                                                    :false)))
                                        (plist-get list :items)))))))
      ("granted"
       ;; The access the peer PEER grants this host, as it told it: its
       ;; name, or false.
       (let ((peer (drover-remote--peer (plist-get args :peer))))
         (funcall reply (list :access (if-let* ((granted (and peer (drover-remote--peer-granted peer))))
                                          (symbol-name granted)
                                        :false)))))
      ("listed"
       ;; The sessions of other hosts this host lists, HOST/BACKEND/ID each.
       (drover-changed-now)
       (funcall reply
                (list :keys (vconcat (seq-keep (lambda (session)
                                                 (when-let* ((host (drover-session-host session))
                                                             (id (drover-session-id session))
                                                             ((consp id)))
                                                   (format "%s/%s/%s" host (car id) (cdr id))))
                                               (drover-index-sessions))))))
      ("recur"
       ;; A copy of the recurring prompt JOB of this host's queue sent
       ;; now, as its run falling due sends one: answered its prompt.
       (require 'drover-schedule)
       (let ((job (drover-schedule--job (plist-get args :job))))
         (funcall reply (list :prompt (plist-get (drover-quietly (drover-schedule--send-copy job)) :prompt)))))
      ("reply"
       ;; The last reply of session ID from now on: TEXT, else LINES
       ;; lines \"Line N of the reply.\", else none.  Answered its length.
       (let ((text (or (plist-get args :text)
                       (when-let* ((lines (plist-get args :lines)))
                         (mapconcat (lambda (number) (format "Line %d of the reply." number))
                                    (number-sequence 1 lines) "\n")))))
         (puthash (plist-get args :id) (or text 'none) drover-remote-agent--replies)
         (funcall reply (list :length (length text)))))
      ("notices"
       ;; The notices pending for session ID: each as [TEXT HELD].
       (let ((record (drover-index-session (cons 'fake (plist-get args :id)))))
         (funcall reply
                  (list :notices (vconcat (mapcar (lambda (notice)
                                                    (vector (plist-get notice :text)
                                                            (if (plist-get notice :held) t :false)))
                                                  (and record
                                                       (drover-notices-pending
                                                        (drover--conversation-key record)))))))))
      ("item-sessions"
       ;; The session each item of the list of session ID records: its
       ;; link, as agents give it, false for none.
       (require 'drover-items)
       (let* ((record (drover-index-session (cons 'fake (plist-get args :id))))
              (list (and record (drover-items-list-of record))))
         (funcall reply
                  (list :sessions (vconcat (mapcar (lambda (item)
                                                     (or (and (plist-get item :session)
                                                              (drover-items-session-link (plist-get item :session)))
                                                         :false))
                                                   (plist-get list :items)))))))
      ("cheap-model"
       ;; Its cheap model answers ANSWER, later, or fails without one;
       ;; what it was asked since is told.
       (require 'drover-cheap)
       (let ((answer (plist-get args :answer))
             (asked drover-remote-agent--model-asked))
         (setq drover-remote-agent--model-asked nil)
         (fset 'drover-cheap-generate
               (lambda (prompt _system callback &rest _)
                 (push prompt drover-remote-agent--model-asked)
                 (run-at-time 0.02 nil callback
                              (if answer (list :text answer) (list :failure "no model answers")))
                 #'ignore))
         (funcall reply (list :asked (vconcat (reverse asked))))))
      ("unlinked"
       ;; Session ID tells no conversation yet, as a terminal before its
       ;; CLI records one.
       (let ((id (plist-get args :id)))
         (drover-remote-agent--set id (drover-remote-agent--with (gethash id drover-remote-agent--sessions)
                                                                 :engine-id nil)))
       (drover-changed-now)
       (funcall reply (list :ok t)))
      ("claude-notices"
       ;; Session ID shows the conversation CONVERSATION of Claude Code,
       ;; whose notices its hooks take when HOOKS: where their file is.
       (require 'drover-claude-code)
       (setq drover-claude-code-notice-hooks (and (plist-get args :hooks) t))
       (apply #'drover-register-backend 'fake :notice #'drover-claude-code-notice
              (alist-get 'fake drover--backends))
       (let ((id (plist-get args :id)))
         (drover-remote-agent--set id (drover-remote-agent--with
                                       (gethash id drover-remote-agent--sessions)
                                       :engine 'claude-code :engine-id (plist-get args :conversation))))
       (drover-changed-now)
       (funcall reply (list :file (drover-claude-code-notice-file (plist-get args :conversation)))))
      ("history-days"
       ;; Sessions idle for DAYS count as older here.
       (setq drover-history-days (plist-get args :days))
       (drover-backend-changed 'fake)
       (drover-changed-now)
       (funcall reply (list :ok t)))
      ("feature"
       ;; Whether the feature NAME is loaded here.
       (funcall reply (list :loaded (if (featurep (intern (plist-get args :name))) t :false))))
      ("bounce"
       ;; Its remote layer turned off, then on again AWAY seconds later,
       ;; as its drover updated does; meanwhile the agent of session ID
       ;; gives its list ITEMS, as for "items-set".
       (funcall reply (list :ok t))
       (let ((away (or (plist-get args :away) 0.5))
             (id (plist-get args :id))
             (items (plist-get args :items)))
         (run-at-time 0.05 nil
                      (lambda ()
                        (drover-remote-mode -1)
                        (when items
                          (require 'drover-items)
                          (drover-items-set
                           (drover-index-session (cons 'fake id))
                           (mapcar (lambda (item) (list :title (aref item 0) :status (intern (aref item 1))))
                                   items)))
                        (run-at-time away nil (lambda () (drover-remote-mode 1)))))))
      ("caps"
       ;; The capabilities it tells from now on, as an older drover updated:
       ;; its peers learn them as it greets again, restarted.
       (setq drover-remote-capabilities (append (plist-get args :caps) nil))
       (funcall reply (list :ok t)))
      ("task-session"
       ;; Session ID serves the task of the heading HEADING.
       (require 'drover-task)
       (drover-task-note-session (cons 'fake (plist-get args :id)) (plist-get args :heading))
       (funcall reply (list :ok t)))
      ("bots"
       ;; The agents of this host that are bots, NAMES.
       (require 'drover-owners)
       (setq drover-owners-bot-agents (append (plist-get args :names) nil))
       (funcall reply (list :ok t)))
      ("hands-on-ret"
       ;; Terminal ID tells, as a claude-code-ide terminal does, that RET
       ;; typed in a peer's mirror hands its session its turn; the peer
       ;; typing and the handoffs told here are kept, for "handed".
       (let ((id (plist-get args :id)))
         (setq drover-remote-agent--handed nil)
         (add-hook 'drover-handed-off-functions
                   (lambda (session _buffers how _origin)
                     (push (list "here" (drover-session-id session) (symbol-name how)) drover-remote-agent--handed)))
         (with-current-buffer (gethash id drover-remote-agent--terminals)
           (add-hook 'drover-peer-input-functions
                     (lambda (kind value)
                       (when (and (eq kind 'key) (equal value "RET"))
                         (push (list "typed" (or drover-input-peer :false) id) drover-remote-agent--handed)
                         (drover-note-handed-off (gethash id drover-remote-agent--sessions) 'prompt 'front-end)))
                     nil t))
         (funcall reply (list :ok t))))
      ("handed"
       (funcall reply (list :handed (vconcat (mapcar #'vconcat (reverse drover-remote-agent--handed))))))
      ("summaries"
       ;; Summaries written as turns end, by a stand-in model.
       (require 'drover-summary)
       (setq drover-summary-delay 0
             drover-summary-catch-up nil
             drover-summary-generate-function
             (lambda (_prompt callback)
               (funcall callback (list :text "Done: summarized on the agent\nIts recap\n---\nIts story on the agent."))))
       (drover-summary-mode 1)
       (drover-changed-now)
       (funcall reply (list :ok t)))
      ("changes"
       ;; What sessions changed, read from the fake engine as peers ask.
       (require 'drover-changes)
       (setq drover-changes-delay 0
             drover-changes-prefetch-function #'drover-changes-prefetch)
       (funcall reply (list :ok t)))
      ("search-set"
       ;; How the stand-in of OpenCode's search answers: after DELAY
       ;; seconds, failing with FAILURE when given.
       (setq drover-remote-agent--search-delay (or (plist-get args :delay) 0.01)
             drover-remote-agent--search-failure (plist-get args :failure))
       (funcall reply (list :ok t)))
      ("clone-state"
       ;; The conversations it exported for peers to clone, and the clones
       ;; it receives.
       (funcall reply (list :exports (hash-table-count drover-remote--exports)
                            :clones (hash-table-count drover-remote--clones))))
      ("file-info"
       ;; The size and MD5 of FILE, its bytes as they are, or nothing.
       (let ((file (plist-get args :file)))
         (funcall reply
                  (if (and (stringp file) (file-regular-p file))
                      (list :size (file-attribute-size (file-attributes file))
                            :md5 (with-temp-buffer
                                   (set-buffer-multibyte nil)
                                   (insert-file-contents-literally file)
                                   (secure-hash 'md5 (current-buffer))))
                    (list :size :false)))))
      ("mkdir"
       ;; A directory NAME of its own directory, made; its name.  With
       ;; FILE, a file of that name in it too, holding TEXT.
       (let ((directory (file-name-as-directory
                         (expand-file-name (plist-get args :name)
                                           (or (getenv "DROVER_AGENT_DIR") default-directory)))))
         (make-directory directory t)
         (when (plist-get args :file)
           (with-temp-file (expand-file-name (plist-get args :file) directory)
             (insert (or (plist-get args :text) ""))))
         (funcall reply (list :directory directory))))
      ("claude-file"
       ;; Where Claude Code records conversation ID run in DIRECTORY,
       ;; and how its records spell DIRECTORY.
       (let ((directory (plist-get args :directory)))
         (funcall reply (list :file (expand-file-name (concat (plist-get args :id) ".jsonl")
                                                      (expand-file-name (drover-claude-code-encode-directory directory)
                                                                        (drover-claude-code-projects-directory)))
                              :spelled (drover-claude-code-native-directory
                                        (file-truename (expand-file-name directory)))))))
      ("claude-home"
       (funcall reply (list :home (expand-file-name drover-claude-code-home)
                            :dir (expand-file-name (or (getenv "DROVER_AGENT_DIR") default-directory)))))
      ("recorded"
       ;; How many conversations engines recorded the index lists, by engine.
       (funcall reply (list :claude (seq-count (lambda (session) (eq (drover-session-backend session) 'claude-code))
                                               (drover-index-sessions))
                            :codex (seq-count (lambda (session) (eq (drover-session-backend session) 'codex))
                                              (drover-index-sessions)))))
      ("oc-add"
       ;; Sessions of the fake OpenCode service, as (ID TITLE), or
       ;; (ID TITLE DIRECTORY) for one running there.
       (seq-doseq (pair (plist-get args :sessions))
         (drover-fake-opencode-add (aref pair 0) (aref pair 1) (and (length> pair 2) (aref pair 2)))
         (drover-backend-changed 'opencode (aref pair 0)))
       (drover-changed-now)
       (funcall reply (list :ok t)))
      ("oc-turn"
       ;; A turn run by another client of the service, DELAY seconds
       ;; later; with SIZE, its prompt is TEXT and SIZE characters more,
       ;; as a long tool output streams.
       (let ((id (plist-get args :id))
             (text (concat (plist-get args :text)
                           (and (plist-get args :size)
                                (concat " " (make-string (plist-get args :size) ?x) " "
                                        (plist-get args :text) "-END")))))
         (funcall reply (list :ok t))
         (run-at-time (or (plist-get args :delay) 0) nil
                      (lambda () (drover-fake-opencode-turn id text)))))
      ("oc-ask"
       ;; Session ID of the fake OpenCode service asks the form FORM.
       (drover-fake-opencode-ask (plist-get args :id) (plist-get args :form))
       (funcall reply (list :ok t)))
      ("oc-archive"
       (puthash (plist-get args :id) (float-time) drover-remote-agent--oc-archived)
       (drover-fake-opencode-archive (plist-get args :id))
       (drover-backend-changed 'opencode (plist-get args :id))
       (drover-changed-now)
       (funcall reply (list :ok t)))
      ("oc-requests"
       ;; What reached the service, oldest first, as [METHOD PATH BODY].
       (funcall reply (list :requests (vconcat (mapcar (lambda (request)
                                                         (vector (nth 0 request) (nth 1 request)
                                                                 (or (nth 2 request) "")))
                                                       (drover-fake-opencode-requests
                                                        (plist-get args :method)))))))
      ("oc-streams"
       (funcall reply (list :streams (length (seq-filter #'process-live-p drover-fake-opencode--streams))
                            :port (drover-fake-opencode-port)
                            :password drover-fake-opencode--password)))
      ("hold"
       (setq drover-remote-agent--hold (list 'held))
       (funcall reply (list :ok t)))
      ("release"
       (let ((held (reverse (cdr drover-remote-agent--hold))))
         (setq drover-remote-agent--hold nil)
         (mapc #'funcall held)
         (funcall reply (list :released (length held)))))
      ("freeze"
       ;; Its Emacs stuck once it answered, as in a question a dialog box
       ;; asks: it reads nothing, runs no timer, its connections open to
       ;; the system, until the file THAW exists, or SECONDS passed, 60
       ;; by default.  As SIGSTOP stops it, which Windows has not.
       (let ((thaw (plist-get args :thaw))
             (seconds (or (plist-get args :seconds) 60)))
         (funcall reply (list :ok t))
         (run-at-time 0 nil
                      (lambda ()
                        (let ((quiet (make-pipe-process :name "drover-agent-frozen" :noquery t))
                              (end (+ (float-time) seconds)))
                          (unwind-protect
                              (while (and (< (float-time) end) (not (file-exists-p thaw)))
                                ;; Reading QUIET alone, which says nothing,
                                ;; running no timer.
                                (accept-process-output quiet 0.05 nil 1))
                            (delete-process quiet)))))))
      ("history"
       ;; The events of its link with PEER, oldest first, as [KIND TEXT COUNT].
       (let ((peer (drover-remote--peer (plist-get args :peer))))
         (funcall reply (list :events (vconcat (mapcar (lambda (event)
                                                         (vector (symbol-name (nth 1 event)) (nth 2 event)
                                                                 (or (nth 3 event) 1)))
                                                       (reverse (and peer (drover-remote--peer-history peer)))))))))
      ("restart"
       ;; The mode enabled again, as a restart of the remote layer.
       (funcall reply (list :ok t))
       (run-at-time 0.05 nil (lambda () (drover-remote-mode 1))))
      ("relayout"
       ;; The state made by another version of drover: made anew, its
       ;; connections kept, as reloading a newer drover does.
       (setf (drover-remote--state-stamp drover-remote--state) 'older)
       (funcall reply (list :ok t))
       (run-at-time 0.05 nil (lambda () (drover-remote--current))))
      ("update"
       ;; Drover's files loaded anew, as a package manager updates it in
       ;; a running Emacs; with OLDER, over a state of other layouts.
       (setq drover-remote-agent--updated nil)
       (funcall reply (list :ok t))
       (let ((older (eq (plist-get args :older) t)))
         (run-at-time 0.05 nil (lambda () (drover-remote-agent--update older)))))
      ("updated"
       ;; What the last update told, nil until it ended, and what the
       ;; remote layer left.
       (funcall reply (append (or drover-remote-agent--updated (list :running t))
                              (drover-remote-agent--leftovers))))
      ("titles"
       (funcall reply (list :titles (vconcat (mapcar (lambda (id)
                                                       (let ((s (gethash id drover-remote-agent--sessions)))
                                                         (vector id (drover-session-title s)
                                                                 (symbol-name (drover-session-status s)))))
                                                     drover-remote-agent--order)))))
      ("hosts"
       ;; The sessions of other hosts this Emacs lists: what it learnt.
       (funcall reply (list :remote (vconcat (mapcar (lambda (session)
                                                       (vector (drover-session-host session)
                                                               (drover-session-title session)))
                                                     (seq-filter #'drover-session-host
                                                                 (drover-index-sessions)))))))
      ("pushes"
       (funcall reply (list :pushes (vconcat (reverse drover-remote-agent--pushes)))))
      ("idle"
       (setq drover-remote-agent--idle (float (plist-get args :seconds)))
       (funcall reply (list :ok t)))
      ("fire-idle"
       (drover-remote-push-fire-idle)
       (funcall reply (list :ok t)))
      ("budget"
       ;; It owns the budget "gateway", its source answering SPEND of MAX,
       ;; 5000 by default, read now: answered what it told of it.
       (require 'drover-budget)
       (setq drover-remote-agent--budget
             (list :budget (list :spend (plist-get args :spend) :max (or (plist-get args :max) 5000)
                                 :resetAt drover-remote-agent--budget-reset :readAt (float-time))))
       (unless drover-budget-mode
         (setopt drover-budget-sources '((:name "gateway" :label "Gateway" :url "http://127.0.0.1:1/status"))
                 drover-budget-interval 3600
                 drover-notify-function (lambda (notification)
                                          (push (plist-get notification :body) drover-remote-agent--budget-told)
                                          nil))
         (setq drover-budget-fetch-function (lambda (_url callback) (funcall callback drover-remote-agent--budget)))
         (drover-budget-mode 1))
       (drover-budget--read)
       (funcall reply (list :told (vconcat (reverse drover-remote-agent--budget-told)))))
      ("host-names"
       (funcall reply (list :names (vconcat (drover-remote--host-names)))))
      ("peer-link"
       ;; How the link to a peer is kept: its heartbeats and resume window.
       (let* ((peer (drover-remote--peer (plist-get args :peer)))
              (connection (and peer (drover-remote--peer-connection peer))))
         (funcall reply (if (not connection)
                            (list :none t)
                          (list :interval (spyglass--heartbeat-interval connection)
                                :timeout (spyglass--heartbeat-timeout connection)
                                :resume (spyglass--resume-window connection)
                                :viewer (if (drover-remote--viewer-p peer) t :false)
                                :line (drover-remote--state-line peer))))))
      ("stats"
       (funcall reply (list :owner (drover-remote-owner-stats)
                            :peer (and (plist-get args :peer)
                                       (let ((stats (drover-remote-peer-stats (plist-get args :peer))))
                                         (cl-loop for (k v) on stats by #'cddr
                                                  nconc (list k (if (symbolp v) (format "%s" v) v)))))
                            :rss (or (cdr (assq 'rss (process-attributes (emacs-pid)))) 0))))
      ("dial"
       (setq drover-remote-peers
             (list (list (plist-get args :name) :dial t :local (plist-get args :local))))
       (drover-remote-reconfigure)
       (funcall reply (list :ok t)))
      ("reset"
       ;; Measures start anew.
       (when-let* ((state (drover-remote--current)))
         (maphash (lambda (_connection sub)
                    (setf (drover-remote--sub-stats sub)
                          (plist-put (plist-put (drover-remote--sub-stats sub) :slice-max 0)
                                     :slice-gc-max 0)))
                  (drover-remote--state-subs state)))
       (funcall reply (list :ok t)))
      ("dial-ssh"
       (setq drover-remote-peers
             (list (list (plist-get args :name) :dial t :ssh (plist-get args :ssh)
                         :program (plist-get args :program)
                         :args (append (plist-get args :args) nil)
                         :registration (plist-get args :registration))))
       (drover-remote-reconfigure)
       (funcall reply (list :ok t)))
      ("drop"
       ;; Streams broken, then CHANGE sessions changed while they are,
       ;; the terminals of the sessions KILL killed and the sessions
       ;; REMOVE gone, as archiving does; with AWAY, those it dialed
       ;; connect again AWAY seconds later.
       (funcall reply (list :ok t))
       (when (plist-get args :away)
         (setq spyglass-reconnect-delays (list (plist-get args :away) 0.2)
               drover-remote-backoff spyglass-reconnect-delays)
         ;; Connections it dialed have the delays drover gave them.
         (dolist (peer (drover-remote--peers))
           (when-let* ((dialed (drover-remote--peer-dialed peer)))
             (drover-remote--back-off dialed))))
       (let ((change (or (plist-get args :change) 0))
             (kill (plist-get args :kill))
             (remove (plist-get args :remove)))
         (run-at-time 0.05 nil
                      (lambda ()
                        (dolist (connection (spyglass-connections))
                          (when (spyglass-connection-live-p connection)
                            (spyglass-connection-drop-stream connection)))
                        (cl-loop for id in drover-remote-agent--order
                                 for i below change
                                 do (let ((copy (drover-copy-record (gethash id drover-remote-agent--sessions))))
                                      (setf (drover-session-title copy) (format "Outage %d" i))
                                      (drover-remote-agent--set id copy)))
                        (seq-doseq (id (or kill []))
                          (drover-kill-buffer (gethash id drover-remote-agent--terminals)))
                        (seq-doseq (id (or remove []))
                          (drover-remote-agent--set id nil))
                        (drover-changed-now)))))
      ("terminal"
       (let ((buffer (drover-remote-agent--terminal (plist-get args :id) (or (plist-get args :kind) "pty"))))
         (funcall reply (list :name (buffer-name buffer)
                              :pty (if (process-tty-name (get-buffer-process buffer)) t :false)))))
      ("emit"
       ;; Output of a terminal: TEXT, or BYTES of lines, as a program
       ;; writing fast, 10 kB at a time from timers, its buffer keeping
       ;; its last KEEP characters as a terminal's scrollback; after
       ;; DELAY seconds.
       (let ((buffer (gethash (plist-get args :id) drover-remote-agent--terminals))
             (text (plist-get args :text))
             (bytes (or (plist-get args :bytes) 0))
             (keep (plist-get args :keep))
             (line 0) (written 0))
         (funcall reply (list :ok t))
         (cl-labels ((chunk ()
                       (when (buffer-live-p buffer)
                         (with-current-buffer buffer
                           (save-excursion
                             (goto-char (point-max))
                             (dotimes (_ 200)
                               (let ((text (format "line %08d %s\n" (cl-incf line) (make-string 40 ?x))))
                                 (insert text)
                                 (setq written (+ written (length text))))))
                           (when (and keep (> (buffer-size) keep))
                             (delete-region (point-min) (- (point-max) keep))))
                         (if (< written bytes)
                             (run-at-time 0.001 nil #'chunk)
                           (with-current-buffer buffer
                             (save-excursion (goto-char (point-max)) (insert "EMITTED\n")))))))
           (run-at-time (or (plist-get args :delay) 0) nil
                        (lambda ()
                          (if text
                              (with-current-buffer buffer
                                (save-excursion (goto-char (point-max)) (insert text)))
                            (chunk)))))))
      ("terminal-state"
       (let* ((buffer (gethash (plist-get args :id) drover-remote-agent--terminals))
              (process (and (buffer-live-p buffer) (get-buffer-process buffer)))
              (tty (and process (process-tty-name process)))
              (size (and tty (with-temp-buffer
                               (call-process "sh" nil t nil "-c"
                                             (format "stty size < %s" (shell-quote-argument tty)))
                               (split-string (buffer-string))))))
         (funcall reply
                  (list :live (if (buffer-live-p buffer) t :false)
                        :process (if (process-live-p process) t :false)
                        :text (if (buffer-live-p buffer)
                                  (with-current-buffer buffer
                                    (buffer-substring-no-properties (max (point-min) (- (point-max) 2000))
                                                                    (point-max)))
                                "")
                        :submitted (if (buffer-live-p buffer)
                                       (vconcat (reverse (buffer-local-value 'drover-remote-agent--submitted buffer)))
                                     [])
                        :point (if (buffer-live-p buffer) (with-current-buffer buffer (point)) 0)
                        :digest (if (buffer-live-p buffer)
                                    (drover-remote-agent--digest buffer)
                                  :false)
                        :size (if (= (length size) 2)
                                  (vector (string-to-number (cadr size)) (string-to-number (car size)))
                                :false)))))
      ("shares"
       (funcall reply (list :shares (vconcat (mapcar (lambda (share)
                                                       (vector (spyglass-share-id share)
                                                               (length (spyglass-share-viewers share))))
                                                     (spyglass-shares))))))
      ("reload"
       ;; Spyglass and the remote layer loaded anew, as updating them in a
       ;; running Emacs does; with RELAYOUT, the layer's state made by
       ;; another version too, made anew without stopping.
       (funcall reply (list :ok t))
       (let ((relayout (plist-get args :relayout)))
         (run-at-time 0.05 nil
                      (lambda ()
                        (dolist (file '("spyglass-wire" "spyglass-conn" "spyglass-channel" "spyglass-owner"
                                        "spyglass-mirror" "spyglass-window" "spyglass" "drover-remote"))
                          (load file nil t))
                        (when relayout
                          (setf (drover-remote--state-stamp drover-remote--state) 'older)
                          (drover-remote--current))))))
      ("unshare"
       ;; The share of a terminal gone, its session running on.
       (let ((share (seq-find (lambda (share) (equal (spyglass-share-id share) (plist-get args :id)))
                              (spyglass-shares))))
         (when share (spyglass-unshare share))
         (funcall reply (list :ok (if share t :false)))))
      ("kill-terminal"
       ;; Its terminal killed there, its session still listed.
       (let ((buffer (gethash (plist-get args :id) drover-remote-agent--terminals)))
         (drover-kill-buffer buffer)
         (drover-backend-changed 'fake (plist-get args :id))
         (funcall reply (list :ok t))))
      ("windows"
       (funcall reply (list :windows (vconcat (mapcar (lambda (window) (buffer-name (window-buffer window)))
                                                      (window-list nil 'no-minibuffer))))))
      ("quit"
       ;; Quitting Emacs, its peers keep its sessions, stale; turning
       ;; the mode off first, they drop them.
       (funcall reply (list :bye t))
       (setq drover-remote-agent--quit (if (plist-get args :off) 'off t)))
      (op (funcall reply nil (format "unknown command %s" op))))))

(defun drover-remote-agent--step ()
  "Process events until the next timer is due, 10 ms at most.
A batch Emacs waiting longer does not wake for timers armed meanwhile.
With DROVER_AGENT_EVENTS, as the command loop waits for input."
  (let* ((timer (car timer-list))
         (until (and timer (timer-until timer nil)))
         (seconds (max 0.001 (min 0.01 (or until 0.01)))))
    (if (getenv "DROVER_AGENT_EVENTS")
        (read-event nil nil seconds)
      (accept-process-output nil seconds))))

(defun drover-remote-agent-main ()
  "Serve as the host DROVER_AGENT_HOST until told to quit."
  (let* ((dir (file-name-as-directory (or (getenv "DROVER_AGENT_DIR") default-directory)))
         (peers (getenv "DROVER_AGENT_PEERS")))
    (setq drover-host (or (getenv "DROVER_AGENT_HOST") "agent")
          drover-host-aliases nil
          drover-state-directory (expand-file-name "state/" dir)
          ;; The fake backend's sessions alone, not those this host's
          ;; engines recorded, unless asked for Claude Code's.
          drover-transcript-engines (append (and (getenv "DROVER_AGENT_CLAUDE") '(claude-code))
                                            (and (getenv "DROVER_AGENT_CODEX") '(codex)))
          drover-refresh-delay 0.02
          ;; It starts what its registered backends start, and nothing a
          ;; library on its load path would: opencode.el is there, and a
          ;; new OpenCode session offered would be the user's service's.
          drover-prompt-new-targets nil
          ;; Nor finds the user's service, nor runs the user's CLI, unless
          ;; told to start the fake one (see `drover-remote-agent--opencode').
          opencode-service-registration-file (expand-file-name "no-opencode-service.json" dir)
          opencode-command "drover-agent-no-opencode"
          ;; What changes with no word to it, a heading in Org, a session
          ;; serving one, is looked at often, a test waiting for it.
          drover-items-fresh-interval 0.3
          drover-remote-items-check-delay 0.2
          ;; Its headings are those of the Org files a test has it
          ;; write, never the user's ID locations nor agenda.
          org-id-locations-file (expand-file-name "id-locations" dir)
          org-agenda-files nil
          org-todo-keywords '((sequence "TODO" "WAITING" "|" "DONE" "CANCELED"))
          ;; Kills stay in its kill ring, off the system's clipboard (see
          ;; test/batch-tests.el).
          interprogram-cut-function nil
          interprogram-paste-function nil
          ;; What sessions changed is read once a test asks for it.
          drover-changes-prefetch-function nil
          spyglass-registration-file (expand-file-name "server.json" dir)
          drover-remote-standby-delay 1
          drover-remote-accept-unknown (unless (getenv "DROVER_AGENT_STRICT")
                                         (intern (or (getenv "DROVER_AGENT_ACCESS") "read")))
          drover-remote-peers (and peers (not (string-empty-p peers))
                                   (mapcar (lambda (name)
                                             (list name :access (intern (or (getenv "DROVER_AGENT_ACCESS") "read"))))
                                           (split-string peers ","))))
    ;; Hosts owning no sessions, as phones, with links of their own.
    (when-let* ((viewers (getenv "DROVER_AGENT_VIEWERS")))
      (setq drover-remote-peers
            (append drover-remote-peers
                    (mapcar (lambda (name)
                              (list name :viewer t :heartbeat '(2 . 8) :resume 30
                                    :access (intern (or (getenv "DROVER_AGENT_ACCESS") "read"))))
                            (split-string viewers "," t)))))
    ;; Pushes posted to a stand-in, recorded: what the phone would get.
    (when (getenv "DROVER_AGENT_PUSH")
      (require 'drover-remote-push)
      (setq drover-remote-push-endpoints '("https://ntfy.example/")
            drover-remote-push-delay 0
            drover-remote-push-spacing 0
            drover-remote-push-gather 0.3
            drover-remote-push-idle-function (lambda () (seconds-to-time drover-remote-agent--idle))
            drover-remote-push-send-function
            (lambda (url token body callback)
              (push (vector url (or token :false) body) drover-remote-agent--pushes)
              (funcall callback drover-remote-agent--push-status))))
    (when-let* ((caps (getenv "DROVER_AGENT_CAPS")))
      (let ((caps (split-string caps "," t)))
        ;; A role, which a viewer tells as `drover-remote-viewer' has it: in
        ;; the list, the agent would require it of every peer, and refuse them.
        (when (member "viewer" caps)
          (setopt drover-remote-viewer t))
        (setq drover-remote-capabilities (remove "viewer" caps))))
    (when-let* ((delay (getenv "DROVER_AGENT_UNSHARE")))
      (setq drover-remote-unshare-delay (string-to-number delay)))
    (when-let* ((heartbeat (getenv "DROVER_AGENT_HEARTBEAT")))
      (pcase-let ((`(,interval ,timeout) (mapcar #'string-to-number (split-string heartbeat ","))))
        (setopt drover-remote-heartbeat (cons interval timeout))))
    (when-let* ((ledger (getenv "DROVER_AGENT_PERMISSIONS")))
      (require 'drover-permissions)
      (setq drover-permissions-directory ledger))
    ;; Its OpenCode's database is the one a test made, never the user's.
    (setopt drover-opencode-database (or (getenv "DROVER_AGENT_OPENCODE_DB")
                                         (expand-file-name "no-opencode/opencode.db" dir)))
    (when-let* ((dial (getenv "DROVER_AGENT_DIAL")))
      (setq drover-remote-peers (mapcar (lambda (entry) (append entry (list :dial t :local dial)))
                                        drover-remote-peers)))
    (add-hook 'spyglass-error-functions
              (lambda (_connection message) (drover-remote-agent--say "spyglass: %s" message)))
    ;; How a repository works is read from it: no model is asked here.
    (require 'drover-repo)
    (setopt drover-repo-generate-function (lambda (_prompt _system callback)
                                            (funcall callback (list :failure "no model in tests"))))
    (if (getenv "DROVER_AGENT_BARE")
        (setq drover-remote-viewer t)
      (drover-remote-agent--register))
    (when (getenv "DROVER_AGENT_OPENCODE")
      (drover-remote-agent--opencode))
    (when (getenv "DROVER_AGENT_ORG")
      ;; Org's mode loads `org-modules', its link types, as it first starts.
      (require 'org)
      (with-temp-buffer (org-mode)))
    (when (getenv "DROVER_AGENT_HEADINGS")
      (require 'org)
      (with-temp-buffer (org-mode))
      (require 'drover-task))
    (when-let* ((checkout (getenv "DROVER_AGENT_TASKS")))
      ;; A repository whose tasks it starts and finishes for its peers,
      ;; in sessions of its fake backend.
      (require 'drover-task)
      (setq drover-task-repositories `(("test/repo" :checkout ,checkout))
            drover-task-worktree-root (expand-file-name "worktrees/" dir)
            drover-task-harness '(:backend fake :engine fake)))
    (when-let* ((claude (getenv "DROVER_AGENT_CLAUDE")))
      ;; Its conversations listed, as drover starts: every one live,
      ;; none asked of the CLI.
      (require 'drover-claude-code)
      (pcase claude
        ((or "" "1"))
        ("here"
         ;; Recorded, so that drover lists what lands there.
         (setq drover-claude-code-home (expand-file-name "claude" dir))
         (make-directory (expand-file-name "projects" drover-claude-code-home) t))
        (_ (setq drover-claude-code-home claude)))
      (setq drover-claude-code-history-days nil
            drover-claude-code-agents-interval nil))
    (when-let* ((codex (getenv "DROVER_AGENT_CODEX")))
      (require 'drover-codex)
      (setq drover-codex-home (if (equal codex "here") (expand-file-name "codex" dir) codex)
            drover-codex-history-days nil))
    ;; Its prompts are read from the homes it was given alone, never
    ;; the user's OpenCode database.
    (setq drover-prompts-engines (append (and (getenv "DROVER_AGENT_CLAUDE") '(claude-code))
                                         (and (getenv "DROVER_AGENT_CODEX") '(codex))))
    (spyglass-register-channel "drover-test" #'ignore :request #'drover-remote-agent--command)
    (drover-remote-mode 1)
    (drover-remote-agent--say "READY %s %s" drover-host spyglass-registration-file)
    (let ((checked 0)
          (quit (expand-file-name "quit" dir))
          (polled 0))
      (while (and (not drover-remote-agent--quit)
                  (< (- (float-time) drover-remote-agent--last-command) 600))
        (drover-remote-agent--step)
        (when (> (- (float-time) polled) 0.1)
          (setq polled (float-time))
          (when (file-exists-p quit)
            (delete-file quit)
            (setq drover-remote-agent--quit t)))
        (when (> (- (float-time) checked) 2)
          (setq checked (float-time))
          (let ((rss (cdr (assq 'rss (process-attributes (emacs-pid))))))
            (when (and rss (> rss (* 2 1024 1024)))
              (drover-remote-agent--say "ABORT resident memory %d kB" rss)
              (kill-emacs 3))))))
    (when (eq drover-remote-agent--quit 'off)
      (drover-remote-mode -1))
    (let ((end (+ (float-time) 0.2)))
      (while (< (float-time) end) (drover-remote-agent--step)))
    (kill-emacs 0)))

(provide 'drover-remote-agent)
;;; drover-remote-agent.el ends here
